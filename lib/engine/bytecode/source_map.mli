open Engine_ast

(** Source map: bytecode offset -> source location mapping.

    Maps bytecode offsets to source positions for error reporting and debugging.
    Uses delta-encoding for compact storage: each entry records the bytecode
    offset and corresponding source position as deltas from the previous entry. *)

(** {1 Source Map} *)

type source_map
type t = source_map

val empty : t

val find : t -> int -> Location.t option
(** [find t bytecode_offset] returns the source location for the given bytecode
    offset, or [None] if no mapping exists. Finds the entry with the largest
    offset <= the given offset. *)

(** {1 Builder} *)

module Builder : sig
  type t

  val create : unit -> t

  val add : t -> bytecode_offset:int -> loc:Location.t -> unit
  (** Record a mapping from a bytecode offset to a source location. Entries
      should be added in increasing bytecode offset order. *)

  val build : t -> source_map
end
