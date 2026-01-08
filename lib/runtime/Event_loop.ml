let io_backend = lazy (Io_backend.create ())
let io_handler : (Io_backend.event array -> unit) option ref = ref None

let register_io_handler handler =
  io_handler := Some handler

let signal_handler : (unit -> unit) option ref = ref None
let signal_check : (unit -> bool) option ref = ref None

let register_signal_handler ~process ~has_pending =
  signal_handler := Some process;
  signal_check := Some has_pending

external clock_gettime_ns : unit -> Int64.t = "caml_clock_gettime_ns"

let initialized = ref false
let pending_io = ref 0

let[@zero_alloc] incr_pending_io () = Int.incr pending_io
let[@zero_alloc] decr_pending_io () = Int.decr pending_io

let init () =
  if not !initialized then begin
    initialized := true;
    let backend = Lazy.force io_backend in
    let now = clock_gettime_ns () in
    Timer_wheel.set_current_time now;
    Thread_pool.init backend
  end

let get_monotonic_time_ns () = clock_gettime_ns ()

let[@zero_alloc assume] calculate_timeout () =
  match Timer_wheel.next_deadline () with
  | None ->
      if !pending_io > 0 || Thread_pool.pending_count () > 0 then
        1000
      else
        -1
  | Some deadline ->
      let now = clock_gettime_ns () in
      let deadline_u = Int64_u.of_int64 deadline in
      let now_u = Int64_u.of_int64 now in
      let delta_ns = Int64_u.O.(-) deadline_u now_u in
      let zero = Int64_u.of_int64 0L in
      if Int64_u.compare delta_ns zero <= 0 then 0
      else begin
        let round_up = Int64_u.of_int64 999_999L in
        let one_ms = Int64_u.of_int64 1_000_000L in
        let delta_plus = Int64_u.O.(+) delta_ns round_up in
        let ms = Int64_u.to_int_trunc (Int64_u.O.(/) delta_plus one_ms) in
        Int.max 1 ms
      end

let _has_work () =
  Timer_wheel.has_pending () ||
  !pending_io > 0 ||
  Thread_pool.pending_count () > 0 ||
  Thread_pool.completion_count () > 0

let run_once () =
  let backend = Lazy.force io_backend in
  let now = clock_gettime_ns () in

  let expired_callbacks = Timer_wheel.tick ~now_ns:now in
  List.iter expired_callbacks ~f:(fun (callback_id, is_repeating) ->
    if is_repeating then
      Callback_registry.invoke callback_id
    else
      Callback_registry.invoke_and_unregister callback_id
  );

  let completions = Thread_pool.drain_completions () in
  List.iter completions ~f:(fun callback_id ->
    Int.decr pending_io;
    Callback_registry.invoke_and_unregister callback_id
  );

  (match !signal_handler with
   | Some handler -> handler ()
   | None -> ());

  let has_timers = Timer_wheel.has_pending () in
  let has_io = !pending_io > 0 || Thread_pool.pending_count () > 0 || Thread_pool.completion_count () > 0 in
  let has_signals = match !signal_check with
    | Some check -> check ()
    | None -> false
  in

  if not has_timers && not has_io && not has_signals then
    false
  else begin
    let timeout = calculate_timeout () in
    let events = Io_backend.poll backend ~timeout_ms:timeout in

    (match !io_handler with
     | Some handler -> handler events
     | None -> ());

    true
  end

let run () =
  while run_once () do () done

let set_timer ~ctx ~callback ~delay ~repeat =
  init ();
  let callback_id = Callback_registry.register ~ctx ~callback in
  if callback_id < 0 then -1
  else begin
    let now = clock_gettime_ns () in
    let delay_ns = Int64.(of_int delay * 1_000_000L) in
    let repeat_ns = Int64.(of_int repeat * 1_000_000L) in
    let deadline = Int64.(now + delay_ns) in
    let timer_id = Timer_wheel.insert ~deadline_ns:deadline ~callback_id ~repeat_ns in
    if timer_id < 0 then begin
      ignore (Callback_registry.unregister callback_id : bool);
      -1
    end else
      timer_id
  end

let set_timeout ~ctx ~callback ~delay =
  set_timer ~ctx ~callback ~delay ~repeat:0

let set_interval ~ctx ~callback ~delay =
  set_timer ~ctx ~callback ~delay ~repeat:delay

let clear_timer timer_id =
  match Timer_wheel.cancel timer_id with
  | Some callback_id -> ignore (Callback_registry.unregister callback_id : bool)
  | None -> ()

let submit_async ~ctx ~work ~on_complete =
  init ();
  let callback_id = Callback_registry.register ~ctx ~callback:on_complete in
  if callback_id < 0 then false
  else begin
    Int.incr pending_io;
    Thread_pool.submit ~work ~callback_id;
    true
  end

let has_pending_work () =
  Timer_wheel.has_pending () ||
  !pending_io > 0 ||
  Thread_pool.pending_count () > 0 ||
  Thread_pool.completion_count () > 0 ||
  Callback_registry.count () > 0
