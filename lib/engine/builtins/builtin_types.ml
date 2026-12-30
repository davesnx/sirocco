(** Types and helper functions shared between intrinsics and individual
    builtins. Defined separately to avoid circular dependencies. *)

open Engine_value

type error_thrower = {
  throw_type_error : string -> Value.t;
  throw_range_error : string -> Value.t;
  throw_reference_error : string -> Value.t;
}
(** Callback record so builtins can throw errors without depending on engine_vm. *)

(** Helper: create a non-enumerable data property. *)
let non_enum_data value =
  Value.DataProperty { pe_value = value; pe_flags = Property.non_enum_flags }

(** Helper: create a non-enumerable, non-writable, non-configurable property. *)
let _frozen_data value =
  Value.DataProperty
    {
      pe_value = value;
      pe_flags =
        Property.make_flags ~writable:false ~enumerable:false
          ~configurable:false;
    }

(** Create a native function object with the given prototype. *)
let make_builtin_fn ~proto ~name ~length callback =
  let fn_obj = Js_object.create_function ~name ~length callback in
  fn_obj.prototype <- Value.Object proto;
  fn_obj

(** Link constructor.prototype = proto and proto.constructor = constructor *)
let link_constructor_prototype constructor_obj proto =
  Js_object.set_property_with_flags constructor_obj "prototype"
    (Value.Object proto)
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:false);
  Js_object.set_property_with_flags proto "constructor"
    (Value.Object constructor_obj)
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)

(** Helper to add a non-enumerable method to a prototype or object. *)
let add_method ~function_prototype obj name length callback =
  let fn_obj = Js_object.create_function ~name ~length callback in
  fn_obj.prototype <- Value.Object function_prototype;
  Js_object.set_property_with_flags obj name (Value.Object fn_obj)
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
