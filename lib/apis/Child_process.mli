(** Child Process API - Spawn and manage child processes *)

val register : JSC.Context.t -> unit
(** Register the child_process module on the global object. *)

val process_io_events : Io_backend.event array -> unit
(** Process I/O events for child process pipes. Called by the unified I/O dispatcher. *)


