(** Child Process API - Spawn and manage child processes

    Provides child_process.spawn() and related functionality.
*)

(* Helper to convert between fd int and Unix.file_descr *)
let fd_of_int (fd : int) : Unix.file_descr = Stdlib.Obj.magic fd
let int_of_fd (fd : Unix.file_descr) : int = Stdlib.Obj.magic fd

(* Child process state *)
module Child_state = struct
  type t = {
    pid : int;
    mutable exited : bool;
    mutable exit_code : int option; [@warning "-69"]
    mutable exit_signal : string option; [@warning "-69"]
    (* Pipes *)
    stdin_fd : int option;
    stdout_fd : int option;
    stderr_fd : int option;
    (* Read buffers for stdout/stderr *)
    stdout_buffer : bytes;
    stderr_buffer : bytes;
    (* JS callbacks *)
    mutable on_exit : (JSC.Context.t * JSC.Object.t) option;
    mutable on_close : (JSC.Context.t * JSC.Object.t) option;
    mutable on_error : (JSC.Context.t * JSC.Object.t) option;
    mutable on_stdout_data : (JSC.Context.t * JSC.Object.t) option;
    mutable on_stderr_data : (JSC.Context.t * JSC.Object.t) option;
  }

  let children : (int, t) Hashtbl.t = Hashtbl.create (module Int)

  let create ~pid ~stdin_fd ~stdout_fd ~stderr_fd =
    let state = {
      pid;
      exited = false;
      exit_code = None;
      exit_signal = None;
      stdin_fd;
      stdout_fd;
      stderr_fd;
      stdout_buffer = Bytes.create 65536;
      stderr_buffer = Bytes.create 65536;
      on_exit = None;
      on_close = None;
      on_error = None;
      on_stdout_data = None;
      on_stderr_data = None;
    } in
    Hashtbl.set children ~key:pid ~data:state;
    state

  let _find_by_pid pid = Hashtbl.find children pid

  let _find_by_fd fd =
    Hashtbl.find children (Hashtbl.fold children ~init:(-1) ~f:(fun ~key ~data acc ->
      if Option.equal Int.equal data.stdout_fd (Some fd) ||
         Option.equal Int.equal data.stderr_fd (Some fd) then key
      else acc
    ))

  let _remove pid =
    match Hashtbl.find children pid with
    | Some state ->
        (* Unprotect callbacks *)
        (match state.on_exit with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.on_close with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.on_error with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.on_stdout_data with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.on_stderr_data with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        Hashtbl.remove children pid
    | None -> ()

  let iter f = Hashtbl.iter children ~f:(fun state -> f state)
end

(* Helper to call JS callback safely *)
let call_callback ctx callback args =
  match JSC.Object.call_as_function ctx callback args with
  | Ok _ -> ()
  | Error exn_value ->
      let exn = JSC.Exception.of_js_value ctx exn_value in
      Stdio.eprintf "Uncaught exception in child_process callback: %s\n%!"
        (JSC.Exception.to_string exn)

(* Create error object *)
let make_error ctx code msg =
  let err_obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx err_obj "code" (JSC.Value.make_string ctx code);
  JSC.Object.set_property ctx err_obj "message" (JSC.Value.make_string ctx msg);
  err_obj

(* Check for exited children - called periodically *)
let check_children () =
  Child_state.iter (fun state ->
    if not state.exited then begin
      match Unix.waitpid [Unix.WNOHANG] state.pid with
      | 0, _ -> () (* Still running *)
      | _, Unix.WEXITED code ->
          state.exited <- true;
          state.exit_code <- Some code;
          (* Close pipes *)
          (match state.stdout_fd with
           | Some fd ->
               let backend = Lazy.force Event_loop.io_backend in
               Io_backend.remove backend ~fd;
               Event_loop.decr_pending_io ();
               (try Unix.close (fd_of_int fd) with _ -> ())
           | None -> ());
          (match state.stderr_fd with
           | Some fd ->
               let backend = Lazy.force Event_loop.io_backend in
               Io_backend.remove backend ~fd;
               Event_loop.decr_pending_io ();
               (try Unix.close (fd_of_int fd) with _ -> ())
           | None -> ());
          (* Emit exit event *)
          (match state.on_exit with
           | Some (ctx, cb) ->
               call_callback ctx cb [|
                 JSC.Value.make_number ctx (Float.of_int code);
                 JSC.Value.make_null ctx;
               |]
           | None -> ());
          (* Emit close event *)
          (match state.on_close with
           | Some (ctx, cb) ->
               call_callback ctx cb [|
                 JSC.Value.make_number ctx (Float.of_int code);
                 JSC.Value.make_null ctx;
               |]
           | None -> ())
      | _, Unix.WSIGNALED sig_num ->
          state.exited <- true;
          let signal_name = match sig_num with
            | n when n = Stdlib.Sys.sigint -> "SIGINT"
            | n when n = Stdlib.Sys.sigterm -> "SIGTERM"
            | n when n = Stdlib.Sys.sigkill -> "SIGKILL"
            | n when n = Stdlib.Sys.sighup -> "SIGHUP"
            | _ -> Printf.sprintf "SIG%d" sig_num
          in
          state.exit_signal <- Some signal_name;
          (* Close pipes *)
          (match state.stdout_fd with
           | Some fd ->
               let backend = Lazy.force Event_loop.io_backend in
               Io_backend.remove backend ~fd;
               Event_loop.decr_pending_io ();
               (try Unix.close (fd_of_int fd) with _ -> ())
           | None -> ());
          (match state.stderr_fd with
           | Some fd ->
               let backend = Lazy.force Event_loop.io_backend in
               Io_backend.remove backend ~fd;
               Event_loop.decr_pending_io ();
               (try Unix.close (fd_of_int fd) with _ -> ())
           | None -> ());
          (* Emit exit event *)
          (match state.on_exit with
           | Some (ctx, cb) ->
               call_callback ctx cb [|
                 JSC.Value.make_null ctx;
                 JSC.Value.make_string ctx signal_name;
               |]
           | None -> ());
          (* Emit close event *)
          (match state.on_close with
           | Some (ctx, cb) ->
               call_callback ctx cb [|
                 JSC.Value.make_null ctx;
                 JSC.Value.make_string ctx signal_name;
               |]
           | None -> ())
      | _, Unix.WSTOPPED _ -> () (* Stopped, not exited *)
      | exception Unix.Unix_error _ -> ()
    end
  )

(* Process I/O events for child process pipes *)
let process_io_events events =
  Array.iter events ~f:(fun event ->
    let fd = event.Io_backend.fd in
    (* Find which child owns this fd *)
    Child_state.iter (fun state ->
      let is_stdout = Option.equal Int.equal state.stdout_fd (Some fd) in
      let is_stderr = Option.equal Int.equal state.stderr_fd (Some fd) in
      if is_stdout || is_stderr then begin
        if event.readable then begin
          let buffer = if is_stdout then state.stdout_buffer else state.stderr_buffer in
          let callback = if is_stdout then state.on_stdout_data else state.on_stderr_data in
          try
            let n = Unix.read (fd_of_int fd) buffer 0 (Bytes.length buffer) in
            if n > 0 then begin
              match callback with
              | Some (ctx, cb) ->
                  let data = Bytes.To_string.sub buffer ~pos:0 ~len:n in
                  call_callback ctx cb [| JSC.Value.make_string ctx data |]
              | None -> ()
            end
          with
          | Unix.Unix_error (Unix.EAGAIN, _, _)
          | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
          | Unix.Unix_error _ -> ()
        end;
        if event.error then begin
          (* Pipe closed or error *)
          let backend = Lazy.force Event_loop.io_backend in
          Io_backend.remove backend ~fd;
          Event_loop.decr_pending_io ();
          (try Unix.close (fd_of_int fd) with _ -> ())
        end
      end
    )
  );
  (* Also check for exited children *)
  check_children ()

(* Create the child process JS object *)
let make_child_object ctx state =
  let obj = JSC.Object.make ctx in

  (* child.pid *)
  JSC.Object.set_property ctx obj "pid"
    (JSC.Value.make_number ctx (Float.of_int state.Child_state.pid));

  (* child.killed *)
  JSC.Object.set_property ctx obj "killed" (JSC.Value.make_bool ctx false);

  (* child.on(event, callback) *)
  let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
    (fun ctx args ->
      if Array.length args >= 2 then begin
        let event = JSC.Value.to_string ctx args.(0) in
        let callback = args.(1) in
        JSC.Value.protect ctx callback;
        match event with
        | "exit" -> state.on_exit <- Some (ctx, callback)
        | "close" -> state.on_close <- Some (ctx, callback)
        | "error" -> state.on_error <- Some (ctx, callback)
        | _ -> JSC.Value.unprotect ctx callback
      end;
      obj)
  in

  (* child.kill([signal]) *)
  let kill_fn = JSC.Object.make_function_with_callback ctx (Some "kill")
    (fun ctx args ->
      let signal =
        if Array.length args >= 1 && JSC.Value.is_string ctx args.(0) then
          match JSC.Value.to_string ctx args.(0) with
          | "SIGTERM" -> Stdlib.Sys.sigterm
          | "SIGKILL" -> Stdlib.Sys.sigkill
          | "SIGINT" -> Stdlib.Sys.sigint
          | "SIGHUP" -> Stdlib.Sys.sighup
          | "SIGUSR1" -> Stdlib.Sys.sigusr1
          | "SIGUSR2" -> Stdlib.Sys.sigusr2
          | _ -> Stdlib.Sys.sigterm
        else if Array.length args >= 1 && JSC.Value.is_number ctx args.(0) then
          Int.of_float (JSC.Value.to_number ctx args.(0))
        else Stdlib.Sys.sigterm
      in
      (try
        Unix.kill state.pid signal;
        JSC.Object.set_property ctx obj "killed" (JSC.Value.make_bool ctx true)
      with Unix.Unix_error _ -> ());
      JSC.Value.make_bool ctx true)
  in

  (* child.stdin - writable stream *)
  let stdin_obj = JSC.Object.make ctx in
  (match state.stdin_fd with
   | Some stdin_fd ->
       let write_fn = JSC.Object.make_function_with_callback ctx (Some "write")
         (fun ctx args ->
           if Array.length args >= 1 then begin
             let data = JSC.Value.to_string ctx args.(0) in
             let bytes = Bytes.of_string data in
             try
               let _ = Unix.write (fd_of_int stdin_fd) bytes 0 (Bytes.length bytes) in
               ()
             with Unix.Unix_error _ -> ()
           end;
           JSC.Value.make_bool ctx true)
       in
       let end_fn = JSC.Object.make_function_with_callback ctx (Some "end")
         (fun _ctx _args ->
           (try Unix.close (fd_of_int stdin_fd) with _ -> ());
           JSC.Value.make_undefined ctx)
       in
       JSC.Object.set_property ctx stdin_obj "write" write_fn;
       JSC.Object.set_property ctx stdin_obj "end" end_fn
   | None -> ());
  JSC.Object.set_property ctx obj "stdin" stdin_obj;

  (* child.stdout - readable stream *)
  let stdout_obj = JSC.Object.make ctx in
  (match state.stdout_fd with
   | Some _ ->
       let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
         (fun ctx args ->
           if Array.length args >= 2 then begin
             let event = JSC.Value.to_string ctx args.(0) in
             let callback = args.(1) in
             if String.equal event "data" then begin
               JSC.Value.protect ctx callback;
               state.on_stdout_data <- Some (ctx, callback)
             end
           end;
           stdout_obj)
       in
       JSC.Object.set_property ctx stdout_obj "on" on_fn
   | None -> ());
  JSC.Object.set_property ctx obj "stdout" stdout_obj;

  (* child.stderr - readable stream *)
  let stderr_obj = JSC.Object.make ctx in
  (match state.stderr_fd with
   | Some _ ->
       let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
         (fun ctx args ->
           if Array.length args >= 2 then begin
             let event = JSC.Value.to_string ctx args.(0) in
             let callback = args.(1) in
             if String.equal event "data" then begin
               JSC.Value.protect ctx callback;
               state.on_stderr_data <- Some (ctx, callback)
             end
           end;
           stderr_obj)
       in
       JSC.Object.set_property ctx stderr_obj "on" on_fn
   | None -> ());
  JSC.Object.set_property ctx obj "stderr" stderr_obj;

  JSC.Object.set_property ctx obj "on" on_fn;
  JSC.Object.set_property ctx obj "kill" kill_fn;

  obj

(* child_process.spawn(command, [args], [options]) *)
let spawn ctx args =
  Event_loop.init ();

  if Array.length args < 1 then
    JSC.Value.make_undefined ctx
  else begin
    let command = JSC.Value.to_string ctx args.(0) in

    (* Parse args array if provided *)
    let cmd_args =
      if Array.length args >= 2 && JSC.Object.is_array ctx args.(1) then begin
        let arr = args.(1) in
        let len = Int.of_float (JSC.Value.to_number ctx
          (JSC.Object.get_property ctx arr "length")) in
        Array.init len ~f:(fun i ->
          JSC.Value.to_string ctx (JSC.Object.get_property_at_index ctx arr i)
        )
      end else [||]
    in

    (* Parse options if provided *)
    let _options =
      if Array.length args >= 3 && JSC.Value.is_object ctx args.(2) then
        Some args.(2)
      else if Array.length args >= 2 && JSC.Value.is_object ctx args.(1) &&
              not (JSC.Object.is_array ctx args.(1)) then
        Some args.(1)
      else None
    in

    (* Create pipes for stdin, stdout, stderr *)
    let stdin_read, stdin_write = Unix.pipe () in
    let stdout_read, stdout_write = Unix.pipe () in
    let stderr_read, stderr_write = Unix.pipe () in

    (* Set non-blocking on our ends *)
    Unix.set_nonblock stdout_read;
    Unix.set_nonblock stderr_read;

    (* Fork the child process *)
    match Unix.fork () with
    | 0 ->
        (* Child process *)
        (* Set up stdin *)
        Unix.dup2 stdin_read Unix.stdin;
        Unix.close stdin_read;
        Unix.close stdin_write;

        (* Set up stdout *)
        Unix.dup2 stdout_write Unix.stdout;
        Unix.close stdout_read;
        Unix.close stdout_write;

        (* Set up stderr *)
        Unix.dup2 stderr_write Unix.stderr;
        Unix.close stderr_read;
        Unix.close stderr_write;

        (* Execute the command *)
        let full_args = Array.concat [[| command |]; cmd_args] in
        (try
          Unix.execvp command full_args
        with Unix.Unix_error (err, _, _) ->
          Stdio.eprintf "exec error: %s\n%!" (Unix.error_message err);
          Stdlib.exit 127)

    | pid ->
        (* Parent process *)
        (* Close child's ends of the pipes *)
        Unix.close stdin_read;
        Unix.close stdout_write;
        Unix.close stderr_write;

        let stdin_fd = int_of_fd stdin_write in
        let stdout_fd = int_of_fd stdout_read in
        let stderr_fd = int_of_fd stderr_read in

        (* Create child state *)
        let state = Child_state.create
          ~pid
          ~stdin_fd:(Some stdin_fd)
          ~stdout_fd:(Some stdout_fd)
          ~stderr_fd:(Some stderr_fd)
        in

        (* Register stdout/stderr with I/O backend *)
        let backend = Lazy.force Event_loop.io_backend in
        Io_backend.add backend ~fd:stdout_fd Io_backend.Read;
        Io_backend.add backend ~fd:stderr_fd Io_backend.Read;
        Event_loop.incr_pending_io ();
        Event_loop.incr_pending_io ();

        (* Create and return the child object *)
        make_child_object ctx state
  end

(* child_process.exec(command, [options], callback) - run command in shell *)
let exec ctx args =
  Event_loop.init ();

  if Array.length args < 1 then
    JSC.Value.make_undefined ctx
  else begin
    let command = JSC.Value.to_string ctx args.(0) in

    (* Find callback (last function argument) *)
    let callback =
      if Array.length args >= 2 && JSC.Object.is_function ctx args.(Array.length args - 1) then
        Some args.(Array.length args - 1)
      else None
    in

    (* Protect callback if provided *)
    (match callback with
     | Some cb -> JSC.Value.protect ctx cb
     | None -> ());

    (* Create pipes before submitting to thread pool *)
    let stdout_read, stdout_write = Unix.pipe () in
    let stderr_read, stderr_write = Unix.pipe () in
    let stdin_read, stdin_write = Unix.pipe () in

    (* Results from thread pool work *)
    let stdout_output = ref "" in
    let stderr_output = ref "" in
    let exit_code = ref 0 in
    let exec_error = ref None in

    let work () =
      try
        (* Create the child process *)
        let pid = Unix.create_process "/bin/sh"
          [| "/bin/sh"; "-c"; command |]
          stdin_read stdout_write stderr_write
        in

        (* Close child's ends in parent *)
        Unix.close stdin_read;
        Unix.close stdout_write;
        Unix.close stderr_write;

        (* Close stdin *)
        Unix.close stdin_write;

        (* Read all stdout *)
        let buf = Bytes.create 4096 in
        let rec read_all fd acc =
          let n = Unix.read fd buf 0 (Bytes.length buf) in
          if n > 0 then
            read_all fd (acc ^ Bytes.To_string.sub buf ~pos:0 ~len:n)
          else acc
        in
        stdout_output := read_all stdout_read "";
        stderr_output := read_all stderr_read "";

        Unix.close stdout_read;
        Unix.close stderr_read;

        (* Wait for child *)
        (match Unix.waitpid [] pid with
         | _, Unix.WEXITED code -> exit_code := code
         | _, Unix.WSIGNALED _ -> exit_code := 128
         | _, Unix.WSTOPPED _ -> exit_code := 128)
      with
      | Unix.Unix_error (err, _, _) ->
          exec_error := Some (Unix.error_message err);
          (* Clean up pipes on error *)
          (try Unix.close stdin_read with _ -> ());
          (try Unix.close stdin_write with _ -> ());
          (try Unix.close stdout_read with _ -> ());
          (try Unix.close stdout_write with _ -> ());
          (try Unix.close stderr_read with _ -> ());
          (try Unix.close stderr_write with _ -> ())
      | exn ->
          exec_error := Some (Exn.to_string exn)
    in

    let on_complete =
      JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
        (match callback with
         | Some cb ->
             JSC.Value.unprotect ctx cb;
             let err =
               match !exec_error with
               | Some msg -> make_error ctx "ECHILD" msg
               | None ->
                   if !exit_code <> 0 then
                     make_error ctx "ECHILD"
                       (Printf.sprintf "Command failed with exit code %d" !exit_code)
                   else
                     JSC.Value.make_null ctx
             in
             call_callback ctx cb [|
               err;
               JSC.Value.make_string ctx !stdout_output;
               JSC.Value.make_string ctx !stderr_output;
             |]
         | None -> ());
        JSC.Value.make_undefined ctx)
    in

    ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool);
    JSC.Value.make_undefined ctx
  end

(* Register the child_process module *)
let register ctx =
  let global = JSC.Context.global_object ctx in
  let child_process = JSC.Object.make ctx in

  let make_fn name callback =
    JSC.Object.make_function_with_callback ctx (Some name) callback
  in

  JSC.Object.set_property ctx child_process "spawn" (make_fn "spawn" spawn);
  JSC.Object.set_property ctx child_process "exec" (make_fn "exec" exec);

  JSC.Object.set_property ctx global "child_process" child_process

