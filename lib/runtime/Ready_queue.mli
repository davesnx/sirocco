(* Ready Queue - Ring buffer for pending callbacks *)

val[@zero_alloc] is_empty : unit -> bool
(** Returns true if the queue is empty. *)

val[@zero_alloc] is_full : unit -> bool
(** Returns true if the queue is full. *)

val[@zero_alloc] length : unit -> int
(** Returns the number of items in the queue. *)

val[@zero_alloc] push : int -> bool
(** [push callback_id] adds a callback to the queue.
    Returns true on success, false if queue is full. *)

val[@zero_alloc] pop_idx : unit -> int
(** [pop_idx ()] removes and returns the next callback_id, or -1 if empty. *)

val[@zero_alloc] clear : unit -> unit
(** Removes all items from the queue. *)
