(** Event loop integration with libuv *)

val init : unit -> unit
(** Initialize the event loop - call once at startup *)

val run : unit -> unit
(** Run the event loop until there are no more pending operations *)

val run_once : unit -> unit
(** Run one iteration of the event loop (non-blocking) *)

val set_timeout : ctx:JSC.Context.t -> callback:JSC.Object.t -> delay:int -> int
(** Set a one-shot timeout. Returns timer_id or -1 on error *)

val set_interval :
  ctx:JSC.Context.t -> callback:JSC.Object.t -> delay:int -> int
(** Set a repeating interval. Returns timer_id or -1 on error *)

val clear_timer : int -> unit
(** Clear a timer (works for both timeout and interval) *)

val has_pending_work : unit -> bool
(** Check if the event loop has pending work *)
