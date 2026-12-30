(** Bytecode disassembler for debugging and snapshot tests.

    Decodes binary bytecode instruction streams and produces human-readable text
    output showing opcodes, operands, and constant table references. *)

val disassemble : Bytecode_function.t -> string
(** Disassemble a single bytecode function into a human-readable string. *)

val disassemble_program : Bytecode_function.program -> string
(** Disassemble an entire program (script function + all nested functions). *)
