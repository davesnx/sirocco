(** Source location types. *)

type position = { line : int;  (** 1-indexed *) column : int  (** 0-indexed *) }
type t = { start : position; end_ : position }

val none : t
val pp : Format.formatter -> t -> unit
val of_flow_loc : Loc.t -> t
