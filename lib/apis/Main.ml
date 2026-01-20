(* Unified I/O event dispatcher - routes events to the appropriate module *)
let unified_io_handler events =
  (* Each module's process_io_events ignores fds it doesn't own *)
  Net.process_io_events events;
  Http.process_io_events events;
  Child_process.process_io_events events;
  Fs.process_watcher_io_events events

(* Register the unified I/O handler with the event loop *)
let io_handler_registered = ref false

let ensure_io_handler () =
  if not !io_handler_registered then begin
    io_handler_registered := true;
    Event_loop.register_io_handler unified_io_handler
  end

let register_all ctx =
  Console.register ctx;
  Process.register ctx;
  Timers.register ctx;
  Performance.register ctx;
  Fs.register ctx;
  Path.register ctx;
  Url.register ctx;
  Events.register ctx;
  Encoding.register ctx;
  Buffer.register ctx;
  Net.register ctx;
  Dns.register ctx;
  Http.register ctx;
  Child_process.register ctx;
  (* Register the unified I/O handler *)
  ensure_io_handler ()
