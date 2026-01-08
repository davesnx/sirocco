(** Net API - TCP/UDP socket support using native event loop *)

val register : JSC.Context.t -> unit
(** Register the net module on the global object. *)

val process_io_events : Io_backend.event array -> unit
(** Process I/O events for net sockets. Called by the unified I/O dispatcher. *)

