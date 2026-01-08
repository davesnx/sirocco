(** HTTP Server API - Using httpun for HTTP/1.1 parsing/serialization *)

val register : JSC.Context.t -> unit
(** Register the http module on the global object. *)

val process_io_events : Io_backend.event array -> unit
(** Process I/O events for HTTP connections. Called by the unified I/O dispatcher. *)

