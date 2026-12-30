open Engine_ast
open Engine_analyzer

(** Bytecode generator: compiles analyzed AST to bytecode.

    The generator walks the AST and emits bytecode instructions for each
    construct. It uses the scope analysis results to determine how variables are
    accessed (registers, globals, scope chain) and manages temporary register
    allocation, constant tables, and exception handler tables.

    Functions are compiled breadth-first: when a function expression/declaration
    is encountered, it is enqueued for later compilation rather than compiled
    inline. This avoids deep recursion and allows the parent's constant table to
    be patched with the child's function reference after compilation. *)

val compile_program :
  Js_ast.program -> Scope.analysis_result -> Bytecode_function.program
(** [compile_program ast analysis] compiles a complete JavaScript program into a
    {!Bytecode_function.program} containing the top-level script function and
    all nested functions. *)
