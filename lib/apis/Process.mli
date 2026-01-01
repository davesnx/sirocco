val set_args : string array -> unit
(** Set the script arguments (called by the runtime before registering) *)

val register : JSC.Context.t -> unit
(** Register process object on the global object *)
