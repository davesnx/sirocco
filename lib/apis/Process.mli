val set_args : string array -> unit
(** Set the script arguments (called by the runtime before registering) *)

val register : JSC.Context.t -> unit
(** Register process object on the global object *)

val process_signals : unit -> unit
(** Process any pending signals. Call from event loop. *)

val has_pending_signals : unit -> bool
(** Check if there are pending signals to process. *)
