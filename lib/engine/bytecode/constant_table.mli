(** Constant pool for a bytecode function.

    Stores constants referenced by bytecode instructions: numbers, strings,
    bytecode offsets (for forward jump targets), scope descriptors, regex
    patterns, and nested function references. Constants are indexed by
    {!Instruction.constant_index}.

    The builder deduplicates entries where possible (strings, numbers, offsets)
    and supports a reservation system for forward jumps: a constant table slot
    can be reserved before its value is known, then committed later. *)

(** {1 Constant Entries} *)

type entry =
  | CNumber of float
  | CString of string
  | CBytecodeOffset of int
      (** Absolute bytecode offset used for forward jump targets. Stored as a
          constant when the inline signed offset doesn't fit in the instruction
          width. *)
  | CScopeNames of string array
      (** Binding names for a VM scope node, used by PushLexicalScope /
          PushFunctionScope. *)
  | CRegex of { pattern : string; flags : string }
  | CFunction of int
      (** Index into the compiled program's function table. The actual bytecode
          function is resolved later during linking. *)

(** {1 Constant Table} *)

type table
(** An immutable, built constant table. *)

type t = table

val empty : t
val get : t -> Instruction.constant_index -> entry
val length : t -> int

(** {1 Builder} *)

module Builder : sig
  type t

  val create : unit -> t

  val add_number : t -> float -> Instruction.constant_index
  (** Add a float constant. Deduplicates by raw bit representation (so +0.0 and
      -0.0 are distinct). *)

  val add_string : t -> string -> Instruction.constant_index
  (** Add a string constant. Deduplicates by string equality. *)

  val add_bytecode_offset : t -> int -> Instruction.constant_index
  (** Add a bytecode offset constant. Deduplicates by value. *)

  val add_scope_names : t -> string array -> Instruction.constant_index
  (** Add scope binding names. Not deduplicated. *)

  val add_regex :
    t -> pattern:string -> flags:string -> Instruction.constant_index
  (** Add a regex pattern. Not deduplicated. *)

  val add_function : t -> int -> Instruction.constant_index
  (** Add a function index. Not deduplicated. *)

  val reserve : t -> Instruction.constant_index
  (** Reserve a constant table slot for a forward jump. Returns the index. The
      slot is initially empty and must be committed via
      {!commit_bytecode_offset} before {!build} is called. *)

  val commit_bytecode_offset : t -> Instruction.constant_index -> int -> unit
  (** [commit_bytecode_offset t index offset] fills a reserved slot with a
      bytecode offset.
      @raise Failure if the slot was not reserved. *)

  val commit_function : t -> Instruction.constant_index -> int -> unit
  (** [commit_function t index func_idx] fills a reserved slot with a function
      index.
      @raise Failure if the slot was not reserved. *)

  val build : t -> table
  (** Finalize the constant table. All reserved slots must have been committed.
      @raise Failure if uncommitted reservations remain. *)
end
