open Engine_ast

(** Bytecode writer: instruction emission with label/jump management.

    The writer is the low-level bytecode emission buffer used by the generator.
    It handles:
    - Opcode and operand encoding with automatic width selection
    - Label-based jump targets (forward and backward jumps)
    - Source map recording
    - Variable-width instruction encoding (Narrow/Wide/ExtraWide prefixes)

    {b Width encoding}: Each instruction is initially attempted at Narrow width
    (1-byte operands). If any operand doesn't fit, the instruction is widened to
    Wide (2-byte) or ExtraWide (4-byte), with a prefix opcode inserted before
    the instruction. Forward jumps that exceed inline signed offset range use a
    constant table entry instead (the "Constant" jump variant). *)

(** {1 Labels} *)

type label
(** An abstract jump target. Can be bound (target is known) or unbound (forward
    jump, patched later). *)

(** {1 Blocks} *)

type block_id = int
(** Unique identifier for a labeled block (for break/continue targets). *)

(** {1 Writer} *)

type t

val create : Constant_table.Builder.t -> Source_map.Builder.t -> t
(** Create a writer backed by the given constant table and source map builders. *)

val current_offset : t -> int
(** Current bytecode offset (number of bytes written so far). *)

(** {2 Source Map} *)

val record_source_position : t -> Location.t -> unit
(** Record a source position for the current bytecode offset. *)

(** {2 Label Management} *)

val new_label : t -> label
(** Create a new unbound label. *)

val bind_label : t -> label -> unit
(** Bind a label to the current bytecode offset. All pending forward jumps to
    this label are patched. Must be called exactly once per label.
    @raise Failure if the label is already bound. *)

val label_offset : label -> int option
(** Returns the bound bytecode offset of a label, or [None] if unbound. *)

val new_block : t -> block_id
(** Allocate a new block ID. *)

val bind_block : t -> block_id -> unit
(** Bind a block to the current bytecode offset. *)

val block_offset : t -> block_id -> int option
(** Get the bytecode offset of a bound block, or [None] if unbound. *)

(** {2 Instruction Emission} *)

val emit_op : t -> Instruction.opcode -> unit
(** Emit a zero-operand instruction. *)

val emit_op_reg : t -> Instruction.opcode -> Instruction.register -> unit
(** Emit an instruction with one register operand. *)

val emit_op_reg_reg :
  t ->
  Instruction.opcode ->
  Instruction.register ->
  Instruction.register ->
  unit
(** Emit an instruction with two register operands. *)

val emit_op_reg_reg_reg :
  t ->
  Instruction.opcode ->
  Instruction.register ->
  Instruction.register ->
  Instruction.register ->
  unit
(** Emit an instruction with three register operands. *)

val emit_op_reg_imm :
  t -> Instruction.opcode -> Instruction.register -> int -> unit
(** Emit an instruction with a register and a signed immediate operand. *)

val emit_op_reg_const :
  t ->
  Instruction.opcode ->
  Instruction.register ->
  Instruction.constant_index ->
  unit
(** Emit an instruction with a register and a constant index operand. *)

val emit_op_const :
  t -> Instruction.opcode -> Instruction.constant_index -> unit
(** Emit an instruction with one constant index operand. *)

val emit_op_reg_uint :
  t -> Instruction.opcode -> Instruction.register -> int -> unit
(** Emit an instruction with a register and unsigned int operand. *)

val emit_op_reg_uint_uint :
  t -> Instruction.opcode -> Instruction.register -> int -> int -> unit
(** Emit an instruction with a register and two unsigned int operands. *)

val emit_raw : t -> Instruction.opcode -> int array -> unit
(** Emit an instruction with arbitrary operand values (as int array). The writer
    determines the minimum width needed for all operands. *)

(** {2 Jump Emission} *)

val emit_jump : t -> label -> unit
(** Emit an unconditional jump to a label. Uses [Jump] if the label is already
    bound and the offset fits inline, or [JumpConstant] for forward jumps. *)

val emit_jump_true : t -> Instruction.register -> label -> unit
(** Emit [JumpTrue] / [JumpTrueConstant] to a label. *)

val emit_jump_false : t -> Instruction.register -> label -> unit
(** Emit [JumpFalse] / [JumpFalseConstant] to a label. *)

val emit_jump_to_boolean_true : t -> Instruction.register -> label -> unit
(** Emit [JumpToBooleanTrue] / [JumpToBooleanTrueConstant] to a label. *)

val emit_jump_to_boolean_false : t -> Instruction.register -> label -> unit
(** Emit [JumpToBooleanFalse] / [JumpToBooleanFalseConstant] to a label. *)

val emit_jump_not_undefined : t -> Instruction.register -> label -> unit
(** Emit [JumpNotUndefined] / [JumpNotUndefinedConstant] to a label. *)

val emit_jump_nullish : t -> Instruction.register -> label -> unit
(** Emit [JumpNullish] / [JumpNullishConstant] to a label. *)

val emit_jump_not_nullish : t -> Instruction.register -> label -> unit
(** Emit [JumpNotNullish] / [JumpNotNullishConstant] to a label. *)

(** {2 Finalization} *)

val finish : t -> bytes
(** Finalize the bytecode stream and return the encoded bytes. *)
