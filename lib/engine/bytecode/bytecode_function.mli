(** Compiled bytecode function representation.

    A bytecode function is the static template for a JavaScript function: it
    contains the bytecode instruction stream, constant table, exception handler
    table, source map, and metadata about parameters and register count.

    At runtime, a closure pairs a bytecode function with a captured scope chain
    to create a callable object. Multiple closures can share the same bytecode
    function (e.g., a function defined inside a loop). *)

(** {1 Bytecode Function} *)

type t = {
  name : string option;
  bytecode : bytes;
      (** Encoded bytecode instruction stream. Variable-width opcodes with
          optional Wide/ExtraWide prefixes. *)
  constant_table : Constant_table.t;
  exception_handlers : Exception_handlers.t;
  source_map : Source_map.t;
  num_registers : int;
      (** Total register slots needed (locals + temporaries). *)
  num_parameters : int;
      (** Number of formal parameters (not counting rest parameter). *)
  function_length : int;
      (** The value of [.length] on the function object. Counts parameters
          before the first with a default value. *)
  is_strict : bool;
  is_constructor : bool;
  is_class_constructor : bool;
  is_base_constructor : bool;
      (** True for constructors that are NOT derived (no extends). *)
  is_async : bool;
  is_generator : bool;
  is_arrow : bool;
  has_rest_parameter : bool;
  needs_mapped_arguments : bool;
      (** True if the function is non-strict, has no rest/default/destructuring
          params, and uses `arguments`. Requires NewMappedArguments. *)
}

(** {1 Compiled Program} *)

type program = {
  script_function : t;  (** The top-level script function. *)
  functions : t array;
      (** All compiled functions, indexed by their function table index. The
          script function is NOT in this array; nested functions reference
          entries here via CFunction constant table entries. *)
}
