(** Central intrinsics registry — ES2024 Table 6. Holds references to all
    built-in prototype and constructor objects.

    Initialization follows the brimstone pattern:
    1. Allocate stubs for Object.prototype and Function.prototype (breaks cycle)
    2. Initialize Object.prototype with methods
    3. Initialize Function.prototype with methods
    4. Create constructor/prototype pairs for remaining builtins *)

open Engine_value

type t = {
  (* Core prototypes *)
  object_prototype : Js_object.t;
  function_prototype : Js_object.t;
  array_prototype : Js_object.t;
  string_prototype : Js_object.t;
  number_prototype : Js_object.t;
  boolean_prototype : Js_object.t;
  symbol_prototype : Js_object.t;
  regexp_prototype : Js_object.t;
  (* Error prototypes *)
  error_prototype : Js_object.t;
  type_error_prototype : Js_object.t;
  reference_error_prototype : Js_object.t;
  syntax_error_prototype : Js_object.t;
  range_error_prototype : Js_object.t;
  uri_error_prototype : Js_object.t;
  eval_error_prototype : Js_object.t;
  (* Constructors *)
  object_constructor : Js_object.t;
  function_constructor : Js_object.t;
  array_constructor : Js_object.t;
  string_constructor : Js_object.t;
  number_constructor : Js_object.t;
  boolean_constructor : Js_object.t;
  regexp_constructor : Js_object.t;
  error_constructor : Js_object.t;
  type_error_constructor : Js_object.t;
  reference_error_constructor : Js_object.t;
  syntax_error_constructor : Js_object.t;
  range_error_constructor : Js_object.t;
  (* Builtin objects *)
  math_object : Js_object.t;
  json_object : Js_object.t;
  intl_object : Js_object.t;
}

(** Initialize all intrinsics. Must be called once when creating a new realm. *)
let initialize (thrower : Builtin_types.error_thrower) : t =
  (* ── Step 1: Create stub prototypes to break the cycle ── *)
  let object_prototype = Js_object.create () in
  (* Object.prototype is the root — its [[Prototype]] is null *)
  object_prototype.prototype <- Value.Null;

  let function_prototype = Js_object.create () in
  (* Function.prototype's [[Prototype]] is Object.prototype *)
  function_prototype.prototype <- Value.Object object_prototype;

  (* ── Step 2: Initialize Object.prototype methods ── *)
  Object_prototype.initialize ~thrower ~function_prototype object_prototype;

  (* ── Step 3: Initialize Function.prototype methods ── *)
  Function_prototype.initialize ~thrower ~function_prototype function_prototype;

  (* ── Step 4: Create Array.prototype stub early (needed by Object constructor) ── *)
  let array_prototype =
    Js_object.create_with_proto (Value.Object object_prototype)
  in

  (* ── Step 5: Object constructor ── *)
  let object_constructor =
    Object_constructor.create ~thrower ~object_prototype ~array_prototype
      ~function_prototype
  in
  Builtin_types.link_constructor_prototype object_constructor object_prototype;

  (* ── Step 6: Function constructor (stub for now) ── *)
  let function_constructor =
    Builtin_types.make_builtin_fn ~proto:function_prototype ~name:"Function"
      ~length:1 (fun _this _args ->
        raise
          (Js_throw.Js_throw
             (thrower.throw_type_error
                "Dynamic Function() constructor not implemented")))
  in
  Builtin_types.link_constructor_prototype function_constructor
    function_prototype;

  (* ── Step 7: Array constructor + populate prototype ── *)
  let array_constructor =
    Array_constructor.create ~thrower ~array_prototype ~function_prototype
  in
  Builtin_types.link_constructor_prototype array_constructor array_prototype;
  Array_prototype.initialize ~thrower ~function_prototype array_prototype;

  (* ── Step 7: String, Number, Boolean prototypes + constructors ── *)
  let string_prototype =
    Js_object.create_with_proto (Value.Object object_prototype)
  in
  string_prototype.internal <- StringWrapper (Js_string.of_string "");
  let string_constructor =
    String_constructor.create ~thrower ~string_prototype ~function_prototype
  in
  Builtin_types.link_constructor_prototype string_constructor string_prototype;
  String_prototype.initialize ~thrower ~function_prototype string_prototype;

  let number_prototype =
    Js_object.create_with_proto (Value.Object object_prototype)
  in
  number_prototype.internal <- NumberWrapper 0.0;
  let number_constructor =
    Number_constructor.create ~thrower ~number_prototype ~function_prototype
  in
  Builtin_types.link_constructor_prototype number_constructor number_prototype;
  Number_prototype.initialize ~thrower ~function_prototype number_prototype;

  let boolean_prototype =
    Js_object.create_with_proto (Value.Object object_prototype)
  in
  boolean_prototype.internal <- BooleanWrapper false;
  let boolean_constructor =
    Boolean_constructor.create ~thrower ~boolean_prototype ~function_prototype
  in
  Builtin_types.link_constructor_prototype boolean_constructor boolean_prototype;

  let symbol_prototype =
    Js_object.create_with_proto (Value.Object object_prototype)
  in

  (* ── Step 8: Error prototypes + constructors ── *)
  let error_prototype =
    Js_object.create_with_proto (Value.Object object_prototype)
  in
  Js_object.set_property_with_flags error_prototype "name"
    (Value.String (Js_string.of_string "Error"))
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
  Js_object.set_property_with_flags error_prototype "message"
    (Value.String (Js_string.of_string ""))
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
  Error_prototype.initialize ~thrower ~function_prototype error_prototype;

  let error_constructor =
    Error_constructor.create ~error_prototype ~function_prototype
      ~error_kind:"Error"
  in
  Builtin_types.link_constructor_prototype error_constructor error_prototype;

  (* Native error types *)
  let make_native_error kind =
    let proto = Js_object.create_with_proto (Value.Object error_prototype) in
    Js_object.set_property_with_flags proto "name"
      (Value.String (Js_string.of_string kind))
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
    Js_object.set_property_with_flags proto "message"
      (Value.String (Js_string.of_string ""))
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
    let ctor =
      Error_constructor.create ~error_prototype:proto ~function_prototype
        ~error_kind:kind
    in
    Builtin_types.link_constructor_prototype ctor proto;
    (proto, ctor)
  in
  let type_error_prototype, type_error_constructor =
    make_native_error "TypeError"
  in
  let reference_error_prototype, reference_error_constructor =
    make_native_error "ReferenceError"
  in
  let syntax_error_prototype, syntax_error_constructor =
    make_native_error "SyntaxError"
  in
  let range_error_prototype, range_error_constructor =
    make_native_error "RangeError"
  in
  let uri_error_prototype, _uri_error_constructor =
    make_native_error "URIError"
  in
  let eval_error_prototype, _eval_error_constructor =
    make_native_error "EvalError"
  in

  (* ── Step 9: RegExp constructor + prototype ── *)
  let regexp_prototype =
    Js_object.create_with_proto (Value.Object object_prototype)
  in
  let regexp_constructor =
    Regexp_constructor.create ~thrower ~regexp_prototype ~function_prototype
  in
  Builtin_types.link_constructor_prototype regexp_constructor regexp_prototype;
  Regexp_prototype.initialize ~thrower ~function_prototype ~array_prototype
    regexp_prototype;

  (* ── Step 10: Math object ── *)
  let math_object =
    Js_object.create_with_proto (Value.Object object_prototype)
  in
  Math_object.initialize ~function_prototype math_object;

  (* ── Step 10: JSON object ── *)
  let json_object =
    Js_object.create_with_proto (Value.Object object_prototype)
  in
  Json_object.initialize ~thrower ~function_prototype json_object;

  (* ── Step 11: Intl namespace object (stub) ── *)
  let intl_object =
    Engine_intl.Intl_stubs.create_intl_object ~object_prototype
      ~function_prototype
  in

  {
    object_prototype;
    function_prototype;
    array_prototype;
    string_prototype;
    number_prototype;
    boolean_prototype;
    symbol_prototype;
    regexp_prototype;
    error_prototype;
    type_error_prototype;
    reference_error_prototype;
    syntax_error_prototype;
    range_error_prototype;
    uri_error_prototype;
    eval_error_prototype;
    object_constructor;
    function_constructor;
    array_constructor;
    string_constructor;
    number_constructor;
    boolean_constructor;
    regexp_constructor;
    error_constructor;
    type_error_constructor;
    reference_error_constructor;
    syntax_error_constructor;
    range_error_constructor;
    math_object;
    json_object;
    intl_object;
  }

(** Set prototypes for objects created by the VM. *)
let set_function_prototype (intrinsics : t) (fn_obj : Js_object.t) =
  fn_obj.prototype <- Value.Object intrinsics.function_prototype

let set_array_prototype (intrinsics : t) (arr_obj : Js_object.t) =
  arr_obj.prototype <- Value.Object intrinsics.array_prototype

let set_object_prototype (intrinsics : t) (obj : Js_object.t) =
  obj.prototype <- Value.Object intrinsics.object_prototype

(** Register all constructors and builtins on the global object. *)
let register_globals (intrinsics : t) ~thrower ~function_prototype
    (global : Js_object.t) =
  (* Constructors *)
  Js_object.set_property global "Object"
    (Value.Object intrinsics.object_constructor);
  Js_object.set_property global "Function"
    (Value.Object intrinsics.function_constructor);
  Js_object.set_property global "Array"
    (Value.Object intrinsics.array_constructor);
  Js_object.set_property global "String"
    (Value.Object intrinsics.string_constructor);
  Js_object.set_property global "Number"
    (Value.Object intrinsics.number_constructor);
  Js_object.set_property global "Boolean"
    (Value.Object intrinsics.boolean_constructor);
  Js_object.set_property global "RegExp"
    (Value.Object intrinsics.regexp_constructor);
  Js_object.set_property global "Error"
    (Value.Object intrinsics.error_constructor);
  Js_object.set_property global "TypeError"
    (Value.Object intrinsics.type_error_constructor);
  Js_object.set_property global "ReferenceError"
    (Value.Object intrinsics.reference_error_constructor);
  Js_object.set_property global "SyntaxError"
    (Value.Object intrinsics.syntax_error_constructor);
  Js_object.set_property global "RangeError"
    (Value.Object intrinsics.range_error_constructor);
  (* Builtin objects *)
  Js_object.set_property global "Math" (Value.Object intrinsics.math_object);
  Js_object.set_property global "JSON" (Value.Object intrinsics.json_object);
  Js_object.set_property global "Intl" (Value.Object intrinsics.intl_object);
  (* Global functions *)
  Global_functions.register ~thrower ~function_prototype global
