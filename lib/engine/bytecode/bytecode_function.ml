(** Compiled bytecode function representation.

    See {!Bytecode_function} for documentation. *)

type t = {
  name : string option;
  bytecode : bytes;
  constant_table : Constant_table.t;
  exception_handlers : Exception_handlers.t;
  source_map : Source_map.t;
  num_registers : int;
  num_parameters : int;
  function_length : int;
  is_strict : bool;
  is_constructor : bool;
  is_class_constructor : bool;
  is_base_constructor : bool;
  is_async : bool;
  is_generator : bool;
  is_arrow : bool;
  has_rest_parameter : bool;
  needs_mapped_arguments : bool;
}

type program = { script_function : t; functions : t array }
