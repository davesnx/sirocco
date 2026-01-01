let loop = Luv.Loop.default ()

type timer_entry = {
  handle : Luv.Timer.t;
  callback : JSC.Object.t;
  ctx : JSC.Context.t;
  is_interval : bool;
  pool_idx : int; (* Index in pool, -1 if not from pool *)
}

(* Timer handle pool - reuse handles instead of creating/destroying *)
module Timer_pool = struct
  let pool_size = 64
  let pool : Luv.Timer.t option array = Array.create ~len:pool_size None
  let available : int Queue.t = Queue.create ()
  let initialized = ref false

  let init_pool () =
    if not !initialized then (
      for i = 0 to pool_size - 1 do
        match Luv.Timer.init ~loop () with
        | Ok handle ->
            Array.set pool i (Some handle);
            Queue.enqueue available i
        | Error _ -> ()
      done;
      initialized := true)

  let acquire () =
    match Queue.dequeue available with
    | Some idx -> (
        match Array.get pool idx with
        | Some handle -> Some (handle, idx)
        | None -> None)
    | None -> (
        (* Pool exhausted, create new handle *)
        match Luv.Timer.init ~loop () with
        | Ok handle -> Some (handle, -1)
        | Error _ -> None)

  let release idx =
    if idx >= 0 && idx < pool_size then Queue.enqueue available idx
  (* If idx = -1, handle was created outside pool, let it be GC'd *)
end

let max_timers = 4096
let timers : timer_entry option array = Array.create ~len:max_timers None
let next_timer_id = ref 1
let init () = Timer_pool.init_pool ()
let run () = ignore (Luv.Loop.run ~loop ~mode:`DEFAULT () : bool)
let run_once () = ignore (Luv.Loop.run ~loop ~mode:`NOWAIT () : bool)

let set_timer ~ctx ~callback ~delay ~repeat =
  let timer_id = !next_timer_id in
  Int.incr next_timer_id;
  if timer_id >= max_timers then -1
  else (
    JSC.Value.protect ctx callback;
    match Timer_pool.acquire () with
    | None ->
        JSC.Value.unprotect ctx callback;
        -1
    | Some (handle, pool_idx) -> (
        let entry =
          { handle; callback; ctx; is_interval = repeat > 0; pool_idx }
        in
        Array.set timers timer_id (Some entry);
        let timer_callback _ =
          (match JSC.Object.call_as_function ctx callback [||] with
          | Ok _ -> ()
          | Error exn_value ->
              let exn = JSC.Exception.of_js_value ctx exn_value in
              Stdio.eprintf "Uncaught exception in timer callback: %s\n%!"
                (JSC.Exception.to_string exn));
          if not entry.is_interval then (
            JSC.Value.unprotect ctx callback;
            Array.set timers timer_id None;
            (* Return handle to pool instead of closing *)
            if pool_idx >= 0 then Timer_pool.release pool_idx
            else Luv.Handle.close handle (fun () -> ()))
        in
        let repeat_ms = if repeat > 0 then repeat else 0 in
        match Luv.Timer.start handle delay ~repeat:repeat_ms timer_callback with
        | Ok () -> timer_id
        | Error _ ->
            Array.set timers timer_id None;
            JSC.Value.unprotect ctx callback;
            if pool_idx >= 0 then Timer_pool.release pool_idx;
            -1))

let set_timeout ~ctx ~callback ~delay =
  set_timer ~ctx ~callback ~delay ~repeat:0

let set_interval ~ctx ~callback ~delay =
  set_timer ~ctx ~callback ~delay ~repeat:delay

let clear_timer timer_id =
  if timer_id >= 0 && timer_id < max_timers then
    match Array.get timers timer_id with
    | None -> ()
    | Some entry ->
        JSC.Value.unprotect entry.ctx entry.callback;
        let _ = Luv.Timer.stop entry.handle in
        Array.set timers timer_id None;
        (* Return handle to pool instead of closing *)
        if entry.pool_idx >= 0 then Timer_pool.release entry.pool_idx
        else Luv.Handle.close entry.handle (fun () -> ())

let has_pending_work () = Luv.Loop.alive loop
