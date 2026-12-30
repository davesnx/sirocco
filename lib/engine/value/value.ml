(** Core JavaScript value type — ES2024 6.1

    All mutually-recursive types (value, object, environment) are defined here.
    Operation modules (Js_object, Environment) import and operate on these
    types. *)

(* ================================================================== *)
(* Type definitions                                                    *)
(* ================================================================== *)

type t =
  | Undefined
  | Null
  | Boolean of bool
  | Int of int
  | Float of float
  | String of Js_string.t
  | Symbol of Symbol.t
  | BigInt of Z.t
  | Object of obj

and obj = {
  mutable prototype : t;
  mutable properties : property_entry Property_map.t;
  mutable elements : element_storage;
  mutable extensible : bool;
  mutable internal : internal_slots;
  mutable property_version : int;
  mutable hash_code : int;
}

and property_entry =
  | DataProperty of { mutable pe_value : t; pe_flags : Property.flags }
  | AccessorProperty of {
      pe_get : t;  (** getter function or Undefined *)
      pe_set : t;  (** setter function or Undefined *)
      pe_flags : Property.flags;
          (** Only enumerable and configurable are meaningful for accessors *)
    }

and element_storage = Dense of t array | Sparse of (int, t) Hashtbl.t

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
      (** Lazily compiled regexp bytecode — opaque to break circular dep.
          Actually holds [Engine_regexp.Compiled_regexp.t] at runtime. *)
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
and map_data = { mutable mp_entries : (t * t) list }
and set_data = { mutable st_entries : t list }
and proxy_data = { px_target : obj option; px_handler : obj option }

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
      (** Indexed slot array for fast scope access by the VM. Indexed by the
          slot index from LoadFromScope/StoreToScope. *)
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
      (** Shared mutable cells for live binding semantics. Parallel to de_slots.
          LoadFromModule/StoreToModule dereference through these cells. During
          linking, import cells are aliased to the exporter's cells so mutations
          are visible across modules. *)
  mutable me_import_meta : obj option;
      (** Cached import.meta object, created on first access. *)
  me_specifier : string;
      (** Module specifier (canonical path) for import.meta.url etc. *)
}

and import_binding = { ib_module_env : environment; ib_name : string }

(* ================================================================== *)
(* typeof — ES2024 Table 41                                           *)
(* ================================================================== *)

type typeof_result =
  | Typeof_undefined
  | Typeof_boolean
  | Typeof_number
  | Typeof_bigint
  | Typeof_string
  | Typeof_symbol
  | Typeof_function
  | Typeof_object

let typeof = function
  | Undefined -> Typeof_undefined
  | Null -> Typeof_object (* typeof null === "object" — historical *)
  | Boolean _ -> Typeof_boolean
  | Int _ | Float _ -> Typeof_number
  | BigInt _ -> Typeof_bigint
  | String _ -> Typeof_string
  | Symbol _ -> Typeof_symbol
  | Object obj -> (
      match obj.internal with
      | Function _ | BoundFunction _ -> Typeof_function
      | _ -> Typeof_object)

let typeof_string v =
  match typeof v with
  | Typeof_undefined -> "undefined"
  | Typeof_boolean -> "boolean"
  | Typeof_number -> "number"
  | Typeof_bigint -> "bigint"
  | Typeof_string -> "string"
  | Typeof_symbol -> "symbol"
  | Typeof_function -> "function"
  | Typeof_object -> "object"

(* ================================================================== *)
(* Type predicates                                                     *)
(* ================================================================== *)

let is_undefined = function Undefined -> true | _ -> false
let is_null = function Null -> true | _ -> false
let is_nullish = function Undefined | Null -> true | _ -> false
let is_boolean = function Boolean _ -> true | _ -> false
let is_number = function Int _ | Float _ -> true | _ -> false
let is_string = function String _ -> true | _ -> false
let is_symbol = function Symbol _ -> true | _ -> false
let is_bigint = function BigInt _ -> true | _ -> false
let is_object = function Object _ -> true | _ -> false

let is_callable = function
  | Object { internal = Function _ | BoundFunction _; _ } -> true
  | _ -> false

let is_constructor = function
  | Object { internal = Function { fn_is_constructor = true; _ }; _ } -> true
  | Object { internal = BoundFunction { bd_target; _ }; _ } -> (
      match bd_target.internal with
      | Function { fn_is_constructor = true; _ } -> true
      | _ -> false)
  | _ -> false

(* ================================================================== *)
(* ToBoolean — ES2024 7.1.2                                          *)
(* ================================================================== *)

let to_boolean = function
  | Undefined | Null -> false
  | Boolean b -> b
  | Int i -> i <> 0
  | Float f -> not (f = 0.0 || Float.is_nan f)
  | String s -> not (Js_string.is_empty s)
  | BigInt z -> not (Z.equal z Z.zero)
  | Symbol _ | Object _ -> true

(* ================================================================== *)
(* Number helpers                                                      *)
(* ================================================================== *)

let _to_float = function
  | Int i -> Float.of_int i
  | Float f -> f
  | _ -> Float.nan

(* ================================================================== *)
(* ToNumber — ES2024 7.1.4                                           *)
(* ================================================================== *)

let to_number = function
  | Undefined -> Float.nan
  | Null -> 0.0
  | Boolean true -> 1.0
  | Boolean false -> 0.0
  | Int i -> Float.of_int i
  | Float f -> f
  | String s -> Js_string.to_number s
  | BigInt _ -> failwith "TypeError: Cannot convert a BigInt value to a number"
  | Symbol _ -> failwith "TypeError: Cannot convert a Symbol value to a number"
  | Object _ -> Float.nan (* Should go through ToPrimitive first *)

(* ================================================================== *)
(* ToIntegerOrInfinity — ES2024 7.1.6                                 *)
(* ================================================================== *)

let trunc f =
  if f >= 0.0 then Float.of_int (int_of_float f)
  else Float.neg (Float.of_int (int_of_float (Float.neg f)))

let to_integer_or_infinity v =
  let n = to_number v in
  if Float.is_nan n || n = 0.0 then 0.0
  else if Float.is_infinite n then n
  else trunc n

(* ================================================================== *)
(* ToInt32 — ES2024 7.1.6                                            *)
(* ================================================================== *)

let to_int32 v =
  let n = to_number v in
  if Float.is_nan n || Float.is_infinite n || n = 0.0 then 0l
  else
    let i = Int64.of_float (trunc n) in
    let i = Int64.rem i 4294967296L in
    (* 2^32 *)
    let i = if Int64.compare i 0L < 0 then Int64.add i 4294967296L else i in
    if Int64.compare i 2147483648L >= 0 then
      (* 2^31 *)
      Int64.to_int32 (Int64.sub i 4294967296L)
    else Int64.to_int32 i

(* ================================================================== *)
(* ToUint32 — ES2024 7.1.7                                           *)
(* ================================================================== *)

let to_uint32 v =
  let n = to_number v in
  if Float.is_nan n || Float.is_infinite n || n = 0.0 then 0l
  else
    let i = Int64.of_float (trunc n) in
    let i = Int64.rem i 4294967296L in
    let i = if Int64.compare i 0L < 0 then Int64.add i 4294967296L else i in
    Int64.to_int32 i

(* ================================================================== *)
(* SameValue — ES2024 7.2.11                                         *)
(* ================================================================== *)

let same_value a b =
  match (a, b) with
  | Undefined, Undefined -> true
  | Null, Null -> true
  | Boolean a, Boolean b -> Bool.equal a b
  | Int a, Int b -> Int.equal a b
  | Float a, Float b ->
      if Float.is_nan a && Float.is_nan b then true
      else if a = 0.0 && b = 0.0 then
        (* Distinguish +0 and -0 *)
        Float.sign_bit a = Float.sign_bit b
      else Float.equal a b
  | Int a, Float b ->
      let fa = Float.of_int a in
      if Float.is_nan b then false
      else if fa = 0.0 && b = 0.0 then Float.sign_bit fa = Float.sign_bit b
      else Float.equal fa b
  | Float a, Int b ->
      let fb = Float.of_int b in
      if Float.is_nan a then false
      else if a = 0.0 && fb = 0.0 then Float.sign_bit a = Float.sign_bit fb
      else Float.equal a fb
  | String a, String b -> Js_string.equal a b
  | Symbol a, Symbol b -> Symbol.equal a b
  | BigInt a, BigInt b -> Z.equal a b
  | Object a, Object b -> a == b (* Reference equality *)
  | _ -> false

(* ================================================================== *)
(* SameValueZero — ES2024 7.2.12                                     *)
(* ================================================================== *)

let same_value_zero a b =
  match (a, b) with
  | Undefined, Undefined -> true
  | Null, Null -> true
  | Boolean a, Boolean b -> Bool.equal a b
  | Int a, Int b -> Int.equal a b
  | Float a, Float b ->
      if Float.is_nan a && Float.is_nan b then true
      else Float.equal a b (* +0 === -0 for SameValueZero *)
  | Int a, Float b ->
      if Float.is_nan b then false else Float.equal (Float.of_int a) b
  | Float a, Int b ->
      if Float.is_nan a then false else Float.equal a (Float.of_int b)
  | String a, String b -> Js_string.equal a b
  | Symbol a, Symbol b -> Symbol.equal a b
  | BigInt a, BigInt b -> Z.equal a b
  | Object a, Object b -> a == b
  | _ -> false

(* ================================================================== *)
(* IsStrictlyEqual — ES2024 7.2.16 (===)                             *)
(* ================================================================== *)

let strict_equal a b =
  match (a, b) with
  | Undefined, Undefined -> true
  | Null, Null -> true
  | Boolean a, Boolean b -> Bool.equal a b
  | Int a, Int b -> Int.equal a b
  | Float a, Float b ->
      (* Use IEEE 754 comparison: NaN !== NaN; +0 === -0 *)
      a = b
  | Int a, Float b -> Float.of_int a = b
  | Float a, Int b -> a = Float.of_int b
  | String a, String b -> Js_string.equal a b
  | Symbol a, Symbol b -> Symbol.equal a b
  | BigInt a, BigInt b -> Z.equal a b
  | Object a, Object b -> a == b
  | _ -> false

(* ================================================================== *)
(* Constructors                                                        *)
(* ================================================================== *)

(** Smart constructor: use Int when the float is a safe integer *)
let number f =
  (* Preserve -0.0 as Float so Object.is(0, -0) can distinguish them *)
  if
    Float.is_integer f
    && Float.abs f <= 9007199254740991.0 (* 2^53 - 1 *)
    && not (Float.equal f 0.0 && Float.sign_bit f)
  then Int (Float.to_int f)
  else Float f

let js_true = Boolean true
let js_false = Boolean false
let of_bool b = if b then js_true else js_false

(* Small integer cache to reduce allocation in hot VM paths. *)
let small_int_min = -1024
let small_int_max = 4096

let small_int_cache : t array =
  Array.init
    (small_int_max - small_int_min + 1)
    (fun i -> Int (small_int_min + i))

let int i =
  if i >= small_int_min && i <= small_int_max then
    small_int_cache.(i - small_int_min)
  else Int i

(* ================================================================== *)
(* ToString — ES2024 7.1.12 (primitive-only)                          *)
(* ================================================================== *)

(** Number-to-string formatting following ES2024 7.1.12.1. *)
let number_to_string f =
  if Float.is_nan f then "NaN"
  else if Float.equal f 0.0 then "0"
  else if Float.is_infinite f then
    if Float.sign_bit f then "-Infinity" else "Infinity"
  else
    let i = Float.to_int f in
    if Float.equal (Float.of_int i) f then Int.to_string i
    else Printf.sprintf "%.17g" f

(** Simplified ToString — handles all primitive types. For objects, returns
    "[object Object]" (full ToPrimitive requires the VM). *)
let to_string = function
  | Undefined -> "undefined"
  | Null -> "null"
  | Boolean true -> "true"
  | Boolean false -> "false"
  | Int i -> Int.to_string i
  | Float f -> number_to_string f
  | String s -> Js_string.to_string s
  | Symbol _ -> failwith "TypeError: Cannot convert a Symbol value to a string"
  | BigInt z -> Z.to_string z
  | Object _ -> "[object Object]"
