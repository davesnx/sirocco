(** Bytecode writer: instruction emission with label/jump management.

    See {!Writer} for documentation. *)

[@@@ocaml.warning "-33"]

open Engine_ast

(* {1 Width Helpers} *)

(** Minimum width needed for a signed value *)
let min_width_signed v =
  if v >= -128 && v <= 127 then Instruction.Narrow
  else if v >= -32768 && v <= 32767 then Instruction.Wide
  else Instruction.ExtraWide

(** Minimum width needed for an unsigned value *)
let min_width_unsigned v =
  if v >= 0 && v <= 255 then Instruction.Narrow
  else if v >= 0 && v <= 65535 then Instruction.Wide
  else Instruction.ExtraWide

(** Maximum of two widths *)
let max_width a b =
  match (a, b) with
  | Instruction.ExtraWide, _ | _, Instruction.ExtraWide -> Instruction.ExtraWide
  | Instruction.Wide, _ | _, Instruction.Wide -> Instruction.Wide
  | Instruction.Narrow, Instruction.Narrow -> Instruction.Narrow

(** Minimum width for an operand value given its kind *)
let min_width_for_operand kind value =
  match kind with
  | Instruction.ORegister | Instruction.OSInt -> min_width_signed value
  | Instruction.OUInt | Instruction.OConstantIndex -> min_width_unsigned value

(* {1 Binary Encoding} *)

(** Write a signed value into a buffer at the given width *)
let write_operand buf width value =
  match width with
  | Instruction.Narrow -> Buffer.add_char buf (Char.chr (value land 0xFF))
  | Instruction.Wide ->
      Buffer.add_char buf (Char.chr (value land 0xFF));
      Buffer.add_char buf (Char.chr ((value lsr 8) land 0xFF))
  | Instruction.ExtraWide ->
      Buffer.add_char buf (Char.chr (value land 0xFF));
      Buffer.add_char buf (Char.chr ((value lsr 8) land 0xFF));
      Buffer.add_char buf (Char.chr ((value lsr 16) land 0xFF));
      Buffer.add_char buf (Char.chr ((value lsr 24) land 0xFF))

(* {1 Labels} *)

type forward_jump = {
  patch_offset : int;
      (** Byte offset in the buffer where the jump offset or constant index
          needs to be patched. *)
  instruction_offset : int;
      (** Byte offset of the jump instruction itself (for computing relative
          offsets). *)
  width : Instruction.width;  (** Width of the operand to patch. *)
  constant_slot : Instruction.constant_index option;
      (** If using a JumpConstant variant, the reserved constant table slot. *)
}

type label = {
  mutable bound_offset : int option;
  mutable forward_jumps : forward_jump list;
}

(* {1 Blocks} *)

type block_id = int

(* {1 Writer} *)

type t = {
  buf : Buffer.t;
  constant_table : Constant_table.Builder.t;
  source_map : Source_map.Builder.t;
  mutable next_block_id : int;
  block_offsets : (block_id, int) Hashtbl.t;
}

let create constant_table source_map =
  {
    buf = Buffer.create 1024;
    constant_table;
    source_map;
    next_block_id = 0;
    block_offsets = Hashtbl.create 16;
  }

let current_offset t = Buffer.length t.buf

(* {2 Source Map} *)

let record_source_position t loc =
  Source_map.Builder.add t.source_map ~bytecode_offset:(current_offset t) ~loc

(* {2 Label Management} *)

let new_label _t = { bound_offset = None; forward_jumps = [] }

let bind_label t label =
  (match label.bound_offset with
  | Some _ -> failwith "Writer.bind_label: label already bound"
  | None -> ());
  let target = current_offset t in
  label.bound_offset <- Some target;
  (* Patch all pending forward jumps *)
  List.iter
    (fun fj ->
      match fj.constant_slot with
      | Some slot ->
          (* JumpConstant variant: commit the absolute offset to constant table *)
          Constant_table.Builder.commit_bytecode_offset t.constant_table slot
            target
      | None ->
          (* Inline jump: patch relative offset *)
          let relative = target - fj.instruction_offset in
          let bytes = Bytes.create (Instruction.width_bytes fj.width) in
          (match fj.width with
          | Instruction.Narrow ->
              Bytes.set bytes 0 (Char.chr (relative land 0xFF))
          | Instruction.Wide ->
              Bytes.set bytes 0 (Char.chr (relative land 0xFF));
              Bytes.set bytes 1 (Char.chr ((relative lsr 8) land 0xFF))
          | Instruction.ExtraWide ->
              Bytes.set bytes 0 (Char.chr (relative land 0xFF));
              Bytes.set bytes 1 (Char.chr ((relative lsr 8) land 0xFF));
              Bytes.set bytes 2 (Char.chr ((relative lsr 16) land 0xFF));
              Bytes.set bytes 3 (Char.chr ((relative lsr 24) land 0xFF)));
          (* Patch the buffer in place *)
          let buf_bytes = Buffer.contents t.buf |> Bytes.of_string in
          Bytes.blit bytes 0 buf_bytes fj.patch_offset
            (Instruction.width_bytes fj.width);
          (* We need to replace the buffer contents *)
          Buffer.clear t.buf;
          Buffer.add_bytes t.buf buf_bytes)
    label.forward_jumps;
  label.forward_jumps <- []

let label_offset label = label.bound_offset

let new_block t =
  let id = t.next_block_id in
  t.next_block_id <- id + 1;
  id

let bind_block t id = Hashtbl.replace t.block_offsets id (current_offset t)
let block_offset t id = Hashtbl.find_opt t.block_offsets id

(* {2 Instruction Emission} *)

(** Emit a raw instruction with the given opcode and operand values. Determines
    the minimum width automatically. *)
let emit_instruction t opcode operand_values =
  let operand_specs = Instruction.operands opcode in
  let n = Array.length operand_specs in
  assert (Array.length operand_values = n);
  (* Determine minimum width needed *)
  let width =
    let w = ref Instruction.Narrow in
    for i = 0 to n - 1 do
      w :=
        max_width !w
          (min_width_for_operand operand_specs.(i) operand_values.(i))
    done;
    !w
  in
  (* Write width prefix if needed *)
  (match width with
  | Instruction.Narrow -> ()
  | Instruction.Wide ->
      Buffer.add_char t.buf
        (Char.chr (Instruction.opcode_to_int Instruction.WidePrefix))
  | Instruction.ExtraWide ->
      Buffer.add_char t.buf
        (Char.chr (Instruction.opcode_to_int Instruction.ExtraWidePrefix)));
  (* Write opcode *)
  Buffer.add_char t.buf (Char.chr (Instruction.opcode_to_int opcode));
  (* Write operands *)
  for i = 0 to n - 1 do
    write_operand t.buf width operand_values.(i)
  done

let emit_op t opcode = emit_instruction t opcode [||]
let emit_op_reg t opcode r0 = emit_instruction t opcode [| r0 |]
let emit_op_reg_reg t opcode r0 r1 = emit_instruction t opcode [| r0; r1 |]

let emit_op_reg_reg_reg t opcode r0 r1 r2 =
  emit_instruction t opcode [| r0; r1; r2 |]

let emit_op_reg_imm t opcode r0 imm = emit_instruction t opcode [| r0; imm |]
let emit_op_reg_const t opcode r0 ci = emit_instruction t opcode [| r0; ci |]
let emit_op_const t opcode ci = emit_instruction t opcode [| ci |]
let emit_op_reg_uint t opcode r0 u = emit_instruction t opcode [| r0; u |]

let emit_op_reg_uint_uint t opcode r0 u1 u2 =
  emit_instruction t opcode [| r0; u1; u2 |]

let emit_raw t opcode values = emit_instruction t opcode values

(* {2 Jump Emission} *)

(** Emit a conditional or unconditional jump. For backward jumps (label already
    bound), computes inline relative offset. For forward jumps, reserves a
    constant table slot and uses the JumpConstant variant. *)
let emit_jump_common t ~inline_opcode ~constant_opcode ~condition_reg label =
  match label.bound_offset with
  | Some target_offset -> (
      (* Backward jump: compute relative offset *)
      let insn_start = current_offset t in
      let relative = target_offset - insn_start in
      match condition_reg with
      | None -> emit_instruction t inline_opcode [| relative |]
      | Some reg -> emit_instruction t inline_opcode [| reg; relative |])
  | None ->
      (* Forward jump: reserve constant table slot *)
      let slot = Constant_table.Builder.reserve t.constant_table in
      let insn_start = current_offset t in
      (match condition_reg with
      | None -> emit_instruction t constant_opcode [| slot |]
      | Some reg -> emit_instruction t constant_opcode [| reg; slot |]);
      (* Record forward jump for patching *)
      let fj =
        {
          patch_offset = 0;
          (* Not used for constant-slot jumps *)
          instruction_offset = insn_start;
          width = Instruction.Narrow;
          (* Not used *)
          constant_slot = Some slot;
        }
      in
      label.forward_jumps <- fj :: label.forward_jumps

let emit_jump t label =
  emit_jump_common t ~inline_opcode:Instruction.Jump
    ~constant_opcode:Instruction.JumpConstant ~condition_reg:None label

let emit_jump_true t reg label =
  emit_jump_common t ~inline_opcode:Instruction.JumpTrue
    ~constant_opcode:Instruction.JumpTrueConstant ~condition_reg:(Some reg)
    label

let emit_jump_false t reg label =
  emit_jump_common t ~inline_opcode:Instruction.JumpFalse
    ~constant_opcode:Instruction.JumpFalseConstant ~condition_reg:(Some reg)
    label

let emit_jump_to_boolean_true t reg label =
  emit_jump_common t ~inline_opcode:Instruction.JumpToBooleanTrue
    ~constant_opcode:Instruction.JumpToBooleanTrueConstant
    ~condition_reg:(Some reg) label

let emit_jump_to_boolean_false t reg label =
  emit_jump_common t ~inline_opcode:Instruction.JumpToBooleanFalse
    ~constant_opcode:Instruction.JumpToBooleanFalseConstant
    ~condition_reg:(Some reg) label

let emit_jump_not_undefined t reg label =
  emit_jump_common t ~inline_opcode:Instruction.JumpNotUndefined
    ~constant_opcode:Instruction.JumpNotUndefinedConstant
    ~condition_reg:(Some reg) label

let emit_jump_nullish t reg label =
  emit_jump_common t ~inline_opcode:Instruction.JumpNullish
    ~constant_opcode:Instruction.JumpNullishConstant ~condition_reg:(Some reg)
    label

let emit_jump_not_nullish t reg label =
  emit_jump_common t ~inline_opcode:Instruction.JumpNotNullish
    ~constant_opcode:Instruction.JumpNotNullishConstant
    ~condition_reg:(Some reg) label

(* {2 Finalization} *)

let finish t = Buffer.contents t.buf |> Bytes.of_string
