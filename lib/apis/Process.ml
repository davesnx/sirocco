(** Process API - process object and signal handling *)

let script_args : string array ref = ref [||]
let set_args args = script_args := args

(* Signal handling *)
module Signals = struct
  (* Map of signal name to list of callbacks *)
  type signal_handler = {
    ctx : JSC.Context.t;
    callback : JSC.Object.t;
  }

  let handlers : (string, signal_handler list) Hashtbl.t =
    Hashtbl.create (module String)

  (* Pending signals to process *)
  let pending_signals : string Queue.t = Queue.create ()
  let signal_mutex = Stdlib.Mutex.create ()

  let signal_name_of_int = function
    | n when n = Stdlib.Sys.sigint -> "SIGINT"
    | n when n = Stdlib.Sys.sigterm -> "SIGTERM"
    | n when n = Stdlib.Sys.sighup -> "SIGHUP"
    | n when n = Stdlib.Sys.sigusr1 -> "SIGUSR1"
    | n when n = Stdlib.Sys.sigusr2 -> "SIGUSR2"
    | n when n = Stdlib.Sys.sigpipe -> "SIGPIPE"
    | n when n = Stdlib.Sys.sigalrm -> "SIGALRM"
    | n when n = Stdlib.Sys.sigchld -> "SIGCHLD"
    | _ -> "UNKNOWN"

  let int_of_signal_name = function
    | "SIGINT" -> Some Stdlib.Sys.sigint
    | "SIGTERM" -> Some Stdlib.Sys.sigterm
    | "SIGHUP" -> Some Stdlib.Sys.sighup
    | "SIGUSR1" -> Some Stdlib.Sys.sigusr1
    | "SIGUSR2" -> Some Stdlib.Sys.sigusr2
    | "SIGPIPE" -> Some Stdlib.Sys.sigpipe
    | "SIGALRM" -> Some Stdlib.Sys.sigalrm
    | "SIGCHLD" -> Some Stdlib.Sys.sigchld
    | _ -> None

  (* Signal handler that queues the signal *)
  let signal_handler signum =
    let name = signal_name_of_int signum in
    Stdlib.Mutex.lock signal_mutex;
    Queue.enqueue pending_signals name;
    Stdlib.Mutex.unlock signal_mutex;
    (* Wake up the event loop *)
    (try
      let backend = Lazy.force Event_loop.io_backend in
      Io_backend.wakeup backend
    with _ -> ())

  let add_handler signal_name ctx callback =
    JSC.Value.protect ctx callback;
    let handler = { ctx; callback } in
    let current =
      match Hashtbl.find handlers signal_name with
      | Some l -> l
      | None -> []
    in
    Hashtbl.set handlers ~key:signal_name ~data:(current @ [handler]);

    (* Install OS signal handler if this is the first handler for this signal *)
    if List.length current = 0 then
      match int_of_signal_name signal_name with
      | Some signum ->
          Stdlib.Sys.set_signal signum (Stdlib.Sys.Signal_handle signal_handler)
      | None -> ()

  let remove_handler signal_name ctx callback =
    match Hashtbl.find handlers signal_name with
    | Some current ->
        let filtered = List.filter current ~f:(fun h ->
          if Nativeint.equal h.callback callback && phys_equal h.ctx ctx then begin
            JSC.Value.unprotect ctx callback;
            false
          end else true
        ) in
        if List.is_empty filtered then begin
          Hashtbl.remove handlers signal_name;
          (* Restore default signal handler *)
          match int_of_signal_name signal_name with
          | Some signum ->
              Stdlib.Sys.set_signal signum Stdlib.Sys.Signal_default
          | None -> ()
        end else
          Hashtbl.set handlers ~key:signal_name ~data:filtered
    | None -> ()

  (* Process pending signals - called from event loop *)
  let process_pending () =
    Stdlib.Mutex.lock signal_mutex;
    let signals = Queue.to_list pending_signals in
    Queue.clear pending_signals;
    Stdlib.Mutex.unlock signal_mutex;

    List.iter signals ~f:(fun signal_name ->
      match Hashtbl.find handlers signal_name with
      | Some handlers_list ->
          List.iter handlers_list ~f:(fun h ->
            match JSC.Object.call_as_function h.ctx h.callback [||] with
            | Ok _ -> ()
            | Error exn_value ->
                let exn = JSC.Exception.of_js_value h.ctx exn_value in
                Stdio.eprintf "Uncaught exception in signal handler: %s\n%!"
                  (JSC.Exception.to_string exn)
          )
      | None -> ()
    )

  let has_pending () =
    Stdlib.Mutex.lock signal_mutex;
    let has = not (Queue.is_empty pending_signals) in
    Stdlib.Mutex.unlock signal_mutex;
    has
end

(* Register signal processing with event loop *)
let signal_processing_registered = ref false

let ensure_signal_processing () =
  if not !signal_processing_registered then begin
    signal_processing_registered := true;
    Event_loop.register_signal_handler
      ~process:Signals.process_pending
      ~has_pending:Signals.has_pending
  end

let exit_callback ctx args =
  let code =
    if Array.length args >= 1 then
      Int.of_float (JSC.Value.to_number ctx args.(0))
    else 0
  in
  Stdlib.exit code

let cwd_callback ctx _args =
  let cwd = Stdlib.Sys.getcwd () in
  JSC.Value.make_string ctx cwd

let create_argv ctx =
  let args = Array.map !script_args ~f:(fun s -> JSC.Value.make_string ctx s) in
  JSC.Object.make_array ctx args

let create_env ctx =
  let env_obj = JSC.Object.make ctx in
  let env = Unix.environment () in
  Array.iter env ~f:(fun entry ->
      match String.lsplit2 entry ~on:'=' with
      | Some (key, value) ->
          JSC.Object.set_property ctx env_obj key
            (JSC.Value.make_string ctx value)
      | None -> ());
  env_obj

(* Store the process object so we can add methods to it *)
let process_obj : JSC.Object.t option ref = ref None

let register ctx =
  let global = JSC.Context.global_object ctx in
  let process = JSC.Object.make ctx in
  process_obj := Some process;

  let argv = create_argv ctx in
  JSC.Object.set_property ctx process "argv" argv;
  let env = create_env ctx in
  JSC.Object.set_property ctx process "env" env;

  let exit_fn =
    JSC.Object.make_function_with_callback ctx (Some "exit") exit_callback
  in
  JSC.Object.set_property ctx process "exit" exit_fn;

  let cwd_fn =
    JSC.Object.make_function_with_callback ctx (Some "cwd") cwd_callback
  in
  JSC.Object.set_property ctx process "cwd" cwd_fn;

  (* process.on(event, callback) *)
  let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
    (fun ctx args ->
      if Array.length args >= 2 then begin
        let event = JSC.Value.to_string ctx args.(0) in
        let callback = args.(1) in
        ensure_signal_processing ();
        Signals.add_handler event ctx callback
      end;
      process)
  in
  JSC.Object.set_property ctx process "on" on_fn;

  (* process.off(event, callback) / process.removeListener *)
  let off_fn = JSC.Object.make_function_with_callback ctx (Some "off")
    (fun ctx args ->
      if Array.length args >= 2 then begin
        let event = JSC.Value.to_string ctx args.(0) in
        let callback = args.(1) in
        Signals.remove_handler event ctx callback
      end;
      process)
  in
  JSC.Object.set_property ctx process "off" off_fn;
  JSC.Object.set_property ctx process "removeListener" off_fn;

  (* process.pid *)
  JSC.Object.set_property ctx process "pid"
    (JSC.Value.make_number ctx (Float.of_int (Unix.getpid ())));

  (* process.ppid *)
  JSC.Object.set_property ctx process "ppid"
    (JSC.Value.make_number ctx (Float.of_int (Unix.getppid ())));

  let platform =
    match Stdlib.Sys.os_type with
    | "Unix" ->
        if Stdlib.Sys.file_exists "/System/Library" then "darwin" else "linux"
    | "Win32" | "Cygwin" -> "win32"
    | _ -> "unknown"
  in
  JSC.Object.set_property ctx process "platform"
    (JSC.Value.make_string ctx platform);
  JSC.Object.set_property ctx process "version"
    (JSC.Value.make_string ctx "v0.1.0");

  (* process.kill(pid, [signal]) *)
  let kill_fn = JSC.Object.make_function_with_callback ctx (Some "kill")
    (fun ctx args ->
      if Array.length args >= 1 then begin
        let pid = Int.of_float (JSC.Value.to_number ctx args.(0)) in
        let signal =
          if Array.length args >= 2 then
            let sig_arg = args.(1) in
            if JSC.Value.is_string ctx sig_arg then
              match Signals.int_of_signal_name (JSC.Value.to_string ctx sig_arg) with
              | Some s -> s
              | None -> Stdlib.Sys.sigterm
            else if JSC.Value.is_number ctx sig_arg then
              Int.of_float (JSC.Value.to_number ctx sig_arg)
            else Stdlib.Sys.sigterm
          else Stdlib.Sys.sigterm
        in
        (try Unix.kill pid signal with _ -> ())
      end;
      JSC.Value.make_undefined ctx)
  in
  JSC.Object.set_property ctx process "kill" kill_fn;

  JSC.Object.set_property ctx global "process" process

(* Export signal processing function for event loop integration *)
let process_signals = Signals.process_pending
let has_pending_signals = Signals.has_pending
