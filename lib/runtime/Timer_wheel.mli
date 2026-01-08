(** Hierarchical Timer Wheel - O(1) timer operations

    Uses a two-level timing wheel for efficient timer management:
    - Wheel 1: 256 slots at 1ms resolution (covers 256ms)
    - Wheel 2: 64 slots at 256ms resolution (covers ~16s)
    - Overflow list for timers > 16s

    OxCaml features:
    - Internal use of unboxed int64# for timestamps (mixed blocks)
    - [@zero_alloc] on hot path functions
*)

val insert : deadline_ns:Int64.t -> callback_id:int -> repeat_ns:Int64.t -> int
(** [insert ~deadline_ns ~callback_id ~repeat_ns] schedules a timer.
    Returns timer_id (>= 0) on success, -1 on failure.
    If [repeat_ns > 0], the timer will repeat with that interval. *)

val cancel : int -> int option
(** [cancel timer_id] cancels a timer. Returns the callback_id if the timer
    was active, None if already cancelled or invalid. *)

val tick : now_ns:Int64.t -> (int * bool) list
(** [tick ~now_ns] advances the timer wheel to the given time.
    Returns list of (callback_id, is_repeating) for expired timers. *)

val next_deadline : unit -> Int64.t option
(** Returns the deadline of the earliest pending timer, if any. *)

val[@zero_alloc] has_pending : unit -> bool
(** Returns true if there are any active timers. *)

val set_current_time : Int64.t -> unit
(** Initialize the current time reference. Call once at startup. *)

val[@zero_alloc] get_callback_id : int -> int
(** [get_callback_id timer_id] returns the callback_id for a timer,
    or -1 if the timer is invalid/cancelled. *)
