val register : JSC.Context.t -> unit
(** Register file system functions on the global object *)

val process_watcher_io_events : Io_backend.event array -> unit
(** Process I/O events for file watchers. Called by the unified I/O dispatcher. *)
