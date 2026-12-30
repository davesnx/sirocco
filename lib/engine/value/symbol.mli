(** JavaScript Symbol primitive — ES2024 6.1.5 *)

type t = private { id : int; description : string option }

val create : string option -> t
(** [create description] creates a new unique symbol. *)

val equal : t -> t -> bool
(** Identity comparison (by unique ID). *)

val hash : t -> int
val pp : Format.formatter -> t -> unit

(** {2 Well-known symbols — ES2024 6.1.5.1} *)

val has_instance : t
val is_concat_spreadable : t
val iterator : t
val async_iterator : t
val match_ : t
val match_all : t
val replace : t
val search : t
val species : t
val split : t
val to_primitive : t
val to_string_tag : t
val unscopables : t

(** {2 Symbol.for / Symbol.keyFor global registry} *)

val for_ : string -> t
(** [for_ key] returns the symbol for [key] from the global registry, creating
    one if it doesn't exist. *)

val key_for : t -> string option
(** [key_for sym] returns the key if [sym] was created via [for_]. *)
