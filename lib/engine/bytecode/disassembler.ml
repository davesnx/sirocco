(** Bytecode disassembler for debugging and snapshot tests.

    See {!Disassembler} for documentation. *)

(** Format a register operand for display. *)
let format_register r =
  match Instruction.decode_register r with
  | `Argument i -> Printf.sprintf "a%d" i
  | `Local i -> Printf.sprintf "r%d" i
  | `Special s ->
      if s = Instruction.this_register then "<this>"
      else if s = Instruction.scope_register then "<scope>"
      else if s = Instruction.closure_register then "<closure>"
      else Printf.sprintf "s%d" s

(** Format a constant table entry for inline display. *)
let format_constant (ct : Constant_table.t) idx =
  if idx >= Constant_table.length ct then Printf.sprintf "c[%d]" idx
  else
    match Constant_table.get ct idx with
    | Constant_table.CString s ->
        if String.length s > 30 then
          Printf.sprintf "\"%s...\"" (String.sub s 0 27)
        else Printf.sprintf "\"%s\"" s
    | Constant_table.CNumber f ->
        if Float.is_integer f && Float.is_finite f then
          Printf.sprintf "%d" (Float.to_int f)
        else Printf.sprintf "%g" f
    | Constant_table.CBytecodeOffset off -> Printf.sprintf "@%04d" off
    | Constant_table.CScopeNames names ->
        Printf.sprintf "scope[%s]" (String.concat ", " (Array.to_list names))
    | Constant_table.CRegex { pattern; flags } ->
        Printf.sprintf "/%s/%s" pattern flags
    | Constant_table.CFunction idx -> Printf.sprintf "func#%d" idx

(** Read an operand of the given width from bytecode at offset. Returns (value,
    new_offset). *)
let read_operand_unsigned (bc : bytes) offset width =
  match width with
  | Instruction.Narrow -> (Char.code (Bytes.get bc offset), offset + 1)
  | Instruction.Wide ->
      let lo = Char.code (Bytes.get bc offset) in
      let hi = Char.code (Bytes.get bc (offset + 1)) in
      (lo lor (hi lsl 8), offset + 2)
  | Instruction.ExtraWide ->
      let b0 = Char.code (Bytes.get bc offset) in
      let b1 = Char.code (Bytes.get bc (offset + 1)) in
      let b2 = Char.code (Bytes.get bc (offset + 2)) in
      let b3 = Char.code (Bytes.get bc (offset + 3)) in
      (b0 lor (b1 lsl 8) lor (b2 lsl 16) lor (b3 lsl 24), offset + 4)

let read_operand_signed bc offset width =
  let v, off = read_operand_unsigned bc offset width in
  let signed_v =
    match width with
    | Instruction.Narrow -> if v > 127 then v - 256 else v
    | Instruction.Wide -> if v > 32767 then v - 65536 else v
    | Instruction.ExtraWide ->
        (* For OCaml int, this handles 32-bit sign extension *)
        if v > 0x7FFFFFFF then v - 0x1_0000_0000 else v
  in
  (signed_v, off)

(** Format a single operand for display. *)
let format_operand kind value ct =
  match kind with
  | Instruction.ORegister -> format_register value
  | Instruction.OUInt -> Printf.sprintf "%d" value
  | Instruction.OSInt ->
      if value >= 0 then Printf.sprintf "+%d" value
      else Printf.sprintf "%d" value
  | Instruction.OConstantIndex ->
      Printf.sprintf "c[%d](%s)" value (format_constant ct value)

(** Disassemble a single instruction at the given offset. Returns
    (formatted_string, next_offset). *)
let disassemble_instruction (bc : bytes) offset (ct : Constant_table.t) =
  if offset >= Bytes.length bc then None
  else
    let byte = Char.code (Bytes.get bc offset) in
    (* Check for width prefix *)
    let width, opcode_offset =
      if byte = Instruction.opcode_to_int Instruction.WidePrefix then
        (Instruction.Wide, offset + 1)
      else if byte = Instruction.opcode_to_int Instruction.ExtraWidePrefix then
        (Instruction.ExtraWide, offset + 1)
      else (Instruction.Narrow, offset)
    in
    if opcode_offset >= Bytes.length bc then None
    else
      let opcode_byte = Char.code (Bytes.get bc opcode_offset) in
      let opcode = Instruction.int_to_opcode opcode_byte in
      let operand_specs = Instruction.operands opcode in
      let n = Array.length operand_specs in
      let operand_offset = ref (opcode_offset + 1) in
      let operand_strs = Array.make n "" in
      for i = 0 to n - 1 do
        let value, next_off =
          match operand_specs.(i) with
          | Instruction.ORegister | Instruction.OSInt ->
              read_operand_signed bc !operand_offset width
          | Instruction.OUInt | Instruction.OConstantIndex ->
              read_operand_unsigned bc !operand_offset width
        in
        operand_strs.(i) <- format_operand operand_specs.(i) value ct;
        operand_offset := next_off
      done;
      let width_prefix =
        match width with
        | Instruction.Narrow -> ""
        | Instruction.Wide -> "W."
        | Instruction.ExtraWide -> "X."
      in
      let line =
        Printf.sprintf "%04d  %s%-24s %s" offset width_prefix
          (Instruction.opcode_name opcode)
          (String.concat ", " (Array.to_list operand_strs))
      in
      Some (line, !operand_offset)

let disassemble_header (func : Bytecode_function.t) =
  let buf = Buffer.create 256 in
  let name = match func.name with Some n -> n | None -> "<anonymous>" in
  Buffer.add_string buf (Printf.sprintf "function %s:\n" name);
  Buffer.add_string buf
    (Printf.sprintf "  registers: %d, parameters: %d, length: %d\n"
       func.num_registers func.num_parameters func.function_length);
  let flags = ref [] in
  if func.is_strict then flags := "strict" :: !flags;
  if func.is_async then flags := "async" :: !flags;
  if func.is_generator then flags := "generator" :: !flags;
  if func.is_arrow then flags := "arrow" :: !flags;
  if func.is_constructor then flags := "constructor" :: !flags;
  if func.has_rest_parameter then flags := "rest" :: !flags;
  if !flags <> [] then
    Buffer.add_string buf
      (Printf.sprintf "  flags: %s\n" (String.concat ", " (List.rev !flags)));
  (* Constant table *)
  let ct_len = Constant_table.length func.constant_table in
  if ct_len > 0 then (
    Buffer.add_string buf (Printf.sprintf "  constants: %d entries\n" ct_len);
    for i = 0 to min ct_len 20 - 1 do
      Buffer.add_string buf
        (Printf.sprintf "    [%d]: %s\n" i
           (format_constant func.constant_table i))
    done;
    if ct_len > 20 then
      Buffer.add_string buf
        (Printf.sprintf "    ... and %d more\n" (ct_len - 20)));
  (* Exception handlers *)
  let handlers = Exception_handlers.handlers func.exception_handlers in
  if handlers <> [] then (
    Buffer.add_string buf
      (Printf.sprintf "  exception handlers: %d\n" (List.length handlers));
    List.iter
      (fun (h : Exception_handlers.handler) ->
        let err_str =
          match h.error_register with
          | Some r -> format_register r
          | None -> "none"
        in
        Buffer.add_string buf
          (Printf.sprintf "    [%04d, %04d) -> %04d (err: %s)\n" h.start_offset
             h.end_offset h.handler_offset err_str))
      handlers);
  Buffer.contents buf

let disassemble (func : Bytecode_function.t) =
  let buf = Buffer.create 1024 in
  Buffer.add_string buf (disassemble_header func);
  Buffer.add_string buf "  bytecode:\n";
  let bc = func.bytecode in
  let ct = func.constant_table in
  let offset = ref 0 in
  while !offset < Bytes.length bc do
    match disassemble_instruction bc !offset ct with
    | Some (line, next) ->
        Buffer.add_string buf (Printf.sprintf "    %s\n" line);
        offset := next
    | None -> offset := Bytes.length bc
  done;
  Buffer.contents buf

let disassemble_program (prog : Bytecode_function.program) =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf "=== Script ===\n";
  Buffer.add_string buf (disassemble prog.script_function);
  Array.iteri
    (fun i func ->
      Buffer.add_string buf (Printf.sprintf "\n=== Function #%d ===\n" i);
      Buffer.add_string buf (disassemble func))
    prog.functions;
  Buffer.contents buf
