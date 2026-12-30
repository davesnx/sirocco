open Engine_ast

(** JavaScript scope analysis.

    Walks the AST and resolves all variable bindings, producing a scope tree
    with VM locations that the bytecode compiler can consume directly.

    This implements the full ECMAScript scope analysis including:
    - Variable hoisting (var to function scope, function declarations)
    - Lexical scoping (let, const, class)
    - Closure capture detection
    - Temporal Dead Zone (TDZ) analysis
    - Dynamic access propagation (eval, with)
    - Strict mode enforcement
    - Label validation for break/continue *)

val analyze : ?module_:bool -> Js_ast.program -> Scope.analysis_result
(** Analyze a program AST, producing a scope tree with resolved bindings. The
    returned [analysis_result] contains the scope tree and any errors found
    during analysis. If [~module_:true], uses a Module scope root instead of
    Global. *)
