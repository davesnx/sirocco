(** Exception handler table for a bytecode function.

    Each handler describes a try-catch region in the bytecode: a range of
    bytecode offsets [start, end) and the offset of the catch handler. An
    optional error register receives the caught exception value.

    At runtime, when an exception is thrown, the VM searches the handler table
    for the innermost handler whose range contains the current PC. *)

(** {1 Handler Entry} *)

type handler = {
  start_offset : int;  (** Inclusive start of protected bytecode range. *)
  end_offset : int;  (** Exclusive end of protected bytecode range. *)
  handler_offset : int;  (** Bytecode offset of the catch/finally handler. *)
  error_register : Instruction.register option;
      (** Register to store the caught exception, or [None] for finally. *)
}

(** {1 Handler Table} *)

type table
type t = table

val empty : t
val handlers : t -> handler list

val find_handler : t -> int -> handler option
(** [find_handler t pc] returns the innermost handler whose range contains [pc],
    or [None] if no handler covers that offset. *)

(** {1 Builder} *)

module Builder : sig
  type t

  val create : unit -> t

  val add :
    t ->
    start_offset:int ->
    end_offset:int ->
    handler_offset:int ->
    error_register:Instruction.register option ->
    unit
  (** Add a handler entry. Handlers should be added in nesting order (innermost
      last). *)

  val build : t -> table
end
