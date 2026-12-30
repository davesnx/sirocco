(** Insertion-ordered property map — ES2024 property enumeration order.

    Maintains O(1) lookup via hashtable and O(n) ordered iteration via a
    doubly-linked list that preserves insertion order.

    Property keys are [Property.key] values. Integer indices are stored
    separately (in the object's element storage), so this map only handles
    string and symbol keys. *)

type 'a t

val create : unit -> 'a t
(** Create an empty property map. *)

val get : 'a t -> Property.key -> 'a option
(** [get t key] returns the value for [key], or [None]. *)

val set : 'a t -> Property.key -> 'a -> unit
(** [set t key value] inserts or updates. If the key already exists, its value
    is updated in place (preserving insertion order position). *)

val has : 'a t -> Property.key -> bool

val delete : 'a t -> Property.key -> bool
(** [delete t key] removes the entry. Returns [true] if it existed. *)

val length : 'a t -> int
(** Number of entries. *)

val keys : 'a t -> Property.key list
(** All keys in insertion order. *)

val values : 'a t -> 'a list
(** All values in insertion order. *)

val iter : (Property.key -> 'a -> unit) -> 'a t -> unit
(** Iterate entries in insertion order. *)

val fold : (Property.key -> 'a -> 'b -> 'b) -> 'a t -> 'b -> 'b
(** Fold over entries in insertion order. *)
