(** Core JavaScript value type — ES2024 6.1

    This module defines the central [t] type representing any JavaScript value.
    Object representation is mutually recursive with values (objects contain
    values in properties, values can be objects), so the object record types are
    also defined here and re-exported by {!Js_object}. *)

(** {2 Value type} *)

type t =
  | Undefined
  | Null
  | Boolean of bool
  | Int of int  (** OCaml 63-bit int: covers safe integer range *)
  | Float of float  (** IEEE 754 double *)
  | String of Js_string.t
  | Symbol of Symbol.t
  | BigInt of Z.t
  | Object of obj

(** {2 Object types (mutually recursive with values)} *)

and obj = {
  mutable prototype : t;  (** [[Prototype]]: Object | Null *)
  mutable properties : property_entry Property_map.t;  (** Named properties *)
  mutable elements : element_storage;  (** Indexed properties [0..2^32-2] *)
  mutable extensible : bool;  (** [[Extensible]] *)
  mutable internal : internal_slots;  (** Object kind + internal data *)
  mutable property_version : int;
      (** Monotonic version incremented on property/prototype mutations. *)
  mutable hash_code : int;  (** Lazy identity hash; 0 = unset *)
}

and property_entry =
  | DataProperty of { mutable pe_value : t; pe_flags : Property.flags }
  | AccessorProperty of { pe_get : t; pe_set : t; pe_flags : Property.flags }

and element_storage =
  | Dense of t array  (** Compact array; holes = Undefined *)
  | Sparse of (int, t) Hashtbl.t
      (** Sparse when density drops below threshold *)

and internal_slots =
  | Ordinary
  | Function of function_data
  | BoundFunction of bound_data
  | Array of { mutable arr_length : int }
  | RegExp of regexp_data
  | Date of { mutable time_value : float }
  | Error of { err_message : Js_string.t; err_stack : string }
  | Promise of promise_data
  | Map of map_data
  | Set of set_data
  | Proxy of proxy_data
  | TypedArray of typed_array_data
  | ArrayBuffer of array_buffer_data
  | StringWrapper of Js_string.t
  | NumberWrapper of float
  | BooleanWrapper of bool
  | SymbolWrapper of Symbol.t
  | Generator of generator_data
  | AsyncGenerator of async_gen_data
  | ForInIterator of for_in_iterator_data
  | NativeObject of native_object

and function_data = {
  mutable fn_name : Js_string.t;
  mutable fn_length : int;
  fn_native : native_function option;
  mutable fn_environment : environment option;
  fn_is_constructor : bool;
  fn_is_strict : bool;
  fn_is_generator : bool;
  fn_is_async : bool;
  fn_home_object : obj option;
}

and native_function = {
  nf_callback : t -> t array -> t;
  nf_fast0 : (t -> t) option;
  nf_fast1 : (t -> t -> t) option;
  nf_name : string;
}
(** Native (OCaml-implemented) function. [this] is the receiver, [args] are the
    arguments. *)

and bound_data = { bd_target : obj; bd_this : t; bd_args : t array }

and regexp_data = {
  rx_source : string;
  rx_flags : string;
  mutable rx_compiled : Stdlib.Obj.t option;
  mutable rx_last_input : string option;
  mutable rx_last_input_cps : int array option;
  mutable rx_last_input2 : string option;
  mutable rx_last_input_cps2 : int array option;
  mutable rx_last_global_match_input : string option;
  mutable rx_last_global_match_values : t array option;
  mutable rx_last_global_match_input2 : string option;
  mutable rx_last_global_match_values2 : t array option;
  mutable rx_last_test_input : string option;
  mutable rx_last_test_result : bool option;
  mutable rx_last_test_input2 : string option;
  mutable rx_last_test_result2 : bool option;
  mutable rx_test_cache : (string * bool) list;
}

and promise_data = {
  mutable pm_state : promise_state;
  mutable pm_reactions : promise_reaction list;
}

and promise_state =
  | Promise_pending
  | Promise_fulfilled of t
  | Promise_rejected of t

and promise_reaction = {
  pr_capability : promise_capability;
  pr_type : [ `Fulfill | `Reject ];
  pr_handler : t option;
}

and promise_capability = { pc_promise : obj; pc_resolve : t; pc_reject : t }

and map_data = {
  mutable mp_entries : (t * t) list;
      (** Will be replaced with proper ordered map *)
}

and set_data = {
  mutable st_entries : t list;  (** Will be replaced with proper ordered set *)
}

and proxy_data = {
  px_target : obj option;  (** None if revoked *)
  px_handler : obj option;  (** None if revoked *)
}

and typed_array_data = {
  ta_kind : typed_array_kind;
  ta_buffer : obj;
  mutable ta_byte_offset : int;
  mutable ta_byte_length : int;
  mutable ta_array_length : int;
}

and typed_array_kind =
  | Int8Array
  | Uint8Array
  | Uint8ClampedArray
  | Int16Array
  | Uint16Array
  | Int32Array
  | Uint32Array
  | Float32Array
  | Float64Array
  | BigInt64Array
  | BigUint64Array

and array_buffer_data = {
  mutable ab_data : bytes;
  mutable ab_byte_length : int;
  mutable ab_detached : bool;
}

and generator_data = { mutable gen_state : generator_state }

and generator_state =
  | Gen_suspended_start
  | Gen_suspended_yield
  | Gen_executing
  | Gen_completed

and async_gen_data = {
  mutable agen_state : generator_state;
  mutable agen_queue : async_gen_request list;
}

and async_gen_request = { agr_completion : t }

and for_in_iterator_data = {
  mutable fi_object : obj;
  mutable fi_visited_keys : string list;
  mutable fi_remaining_keys : string list;
}

and native_object = { no_tag : string; no_data : Obj.t }

(** Lexical environment — defined here due to mutual recursion with values. *)
and environment =
  | Env_declarative of declarative_env
  | Env_object of object_env
  | Env_function of function_env
  | Env_global of global_env
  | Env_module of module_env

and declarative_env = {
  de_bindings : (string, binding) Hashtbl.t;
  de_outer : environment option;
  mutable de_slots : t array;
}

and binding = {
  mutable bd_value : t;
  mutable bd_initialized : bool;
  mutable bd_mutable : bool;
}

and function_env = {
  fe_declarative : declarative_env;
  mutable fe_this_value : t;
  mutable fe_this_status : this_status;
}

and this_status = This_lexical | This_initialized | This_uninitialized

and global_env = {
  ge_object_record : obj;
  ge_declarative_record : declarative_env;
  ge_var_names : (string, unit) Hashtbl.t;
}

and object_env = {
  oe_binding_object : obj;
  oe_is_with : bool;
  oe_outer : environment option;
}

and module_env = {
  me_declarative : declarative_env;
  me_imports : (string, import_binding) Hashtbl.t;
  mutable me_module_cells : t ref array;
      (** Shared mutable cells for live binding semantics. *)
  mutable me_import_meta : obj option;  (** Cached import.meta object. *)
  me_specifier : string;  (** Module specifier (canonical path). *)
}

and import_binding = { ib_module_env : environment; ib_name : string }

(** {2 typeof — ES2024 Table 41} *)

type typeof_result =
  | Typeof_undefined
  | Typeof_boolean
  | Typeof_number
  | Typeof_bigint
  | Typeof_string
  | Typeof_symbol
  | Typeof_function
  | Typeof_object

val typeof : t -> typeof_result
val typeof_string : t -> string

(** {2 Type predicates} *)

val is_undefined : t -> bool
val is_null : t -> bool
val is_nullish : t -> bool
val is_boolean : t -> bool
val is_number : t -> bool
val is_string : t -> bool
val is_symbol : t -> bool
val is_bigint : t -> bool
val is_object : t -> bool
val is_callable : t -> bool
val is_constructor : t -> bool

(** {2 Type conversion — ES2024 7.1} *)

val to_boolean : t -> bool
(** ToBoolean — ES2024 7.1.2 *)

val to_number : t -> float
(** ToNumber — ES2024 7.1.4. For objects, this needs ToPrimitive first (not
    implemented here — the VM must handle that). Raises [Failure] for BigInt
    (TypeError in spec). *)

val to_integer_or_infinity : t -> float
(** ToIntegerOrInfinity — ES2024 7.1.6 *)

val to_int32 : t -> int32
(** ToInt32 — ES2024 7.1.6 *)

val to_uint32 : t -> int32
(** ToUint32 — ES2024 7.1.7 *)

(** {2 Comparison — ES2024 7.2} *)

val same_value : t -> t -> bool
(** SameValue — ES2024 7.2.11. Used by Object.is(). Distinguishes +0/-0, NaN ===
    NaN. *)

val same_value_zero : t -> t -> bool
(** SameValueZero — ES2024 7.2.12. Used by Map, Set, includes(). +0 === -0, NaN
    === NaN. *)

val strict_equal : t -> t -> bool
(** IsStrictlyEqual — ES2024 7.2.16 (===). +0 === -0, NaN !== NaN. *)

(** {2 Constructors} *)

val number : float -> t
(** Smart constructor: uses [Int] when the value is a safe integer, [Float]
    otherwise. *)

val js_true : t
val js_false : t
val of_bool : bool -> t

val int : int -> t
(** Interned constructor for small integers. *)

(** {2 ToString — ES2024 7.1.12} *)

val number_to_string : float -> string
(** Format a number as a JS string per ES2024 7.1.12.1. *)

val to_string : t -> string
(** Simplified ToString for primitives. For objects, returns "[object Object]"
    (full ToPrimitive requires the VM). *)
