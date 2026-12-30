(** Stub implementations for ECMA-402 Intl APIs.

    Each constructor throws a descriptive error when invoked. The Intl namespace
    object and its constructors are registered on the global object so that
    feature detection (typeof Intl !== 'undefined') works correctly.

    When a full ICU4X backend is available, these stubs should be replaced with
    real implementations. *)

open Engine_value

(** Create a stub constructor that throws on invocation. *)
let make_stub_constructor ~object_prototype ~function_prototype ~name =
  let proto = Js_object.create_with_proto (Value.Object object_prototype) in
  Js_object.set_property_with_flags proto "name"
    (Value.String (Js_string.of_string name))
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
  let ctor =
    Js_object.create_function ~name ~length:0 (fun _this _args ->
        failwith
          (Printf.sprintf
             "Intl.%s is not yet implemented. ICU4X backend required." name))
  in
  ctor.prototype <- Value.Object function_prototype;
  Js_object.set_property_with_flags ctor "prototype" (Value.Object proto)
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:false);
  Js_object.set_property_with_flags proto "constructor" (Value.Object ctor)
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
  ctor

(** Intl.supportedLocalesOf stub — returns an empty array for all constructors *)
let add_supported_locales_of ~function_prototype ctor =
  let fn =
    Js_object.create_function ~name:"supportedLocalesOf" ~length:1
      (fun _this _args -> Value.Object (Js_object.create_array [||]))
  in
  fn.prototype <- Value.Object function_prototype;
  Js_object.set_property_with_flags ctor "supportedLocalesOf" (Value.Object fn)
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)

(** Create the Intl namespace object with all stub constructors. Returns the
    Intl object ready to be registered as a global. *)
let create_intl_object ~object_prototype ~function_prototype : Js_object.t =
  let intl = Js_object.create_with_proto (Value.Object object_prototype) in

  (* @@toStringTag *)
  Js_object.set_property_with_flags intl "@@toStringTag"
    (Value.String (Js_string.of_string "Intl"))
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:true);

  (* Stub constructors *)
  let constructors =
    [
      "Collator";
      "DateTimeFormat";
      "DisplayNames";
      "ListFormat";
      "Locale";
      "NumberFormat";
      "PluralRules";
      "RelativeTimeFormat";
      "Segmenter";
    ]
  in
  List.iter constructors ~f:(fun name ->
      let ctor =
        make_stub_constructor ~object_prototype ~function_prototype ~name
      in
      add_supported_locales_of ~function_prototype ctor;
      Js_object.set_property_with_flags intl name (Value.Object ctor)
        (Property.make_flags ~writable:true ~enumerable:false ~configurable:true));

  (* Intl.getCanonicalLocales(locales) — returns the input locale(s) as-is *)
  let get_canonical_locales =
    Js_object.create_function ~name:"getCanonicalLocales" ~length:1
      (fun _this args ->
        match args with
        | [| String s |] ->
            let arr =
              Js_object.create_array
                [| Value.String (Js_string.of_string (Js_string.to_string s)) |]
            in
            Value.Object arr
        | [| Object _ as v |] ->
            let s = Value.to_string v in
            let arr =
              Js_object.create_array [| Value.String (Js_string.of_string s) |]
            in
            Value.Object arr
        | _ -> Value.Object (Js_object.create_array [||]))
  in
  get_canonical_locales.prototype <- Value.Object function_prototype;
  Js_object.set_property_with_flags intl "getCanonicalLocales"
    (Value.Object get_canonical_locales)
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);

  (* Intl.supportedValuesOf(key) — returns empty arrays for now *)
  let supported_values_of =
    Js_object.create_function ~name:"supportedValuesOf" ~length:1
      (fun _this _args -> Value.Object (Js_object.create_array [||]))
  in
  supported_values_of.prototype <- Value.Object function_prototype;
  Js_object.set_property_with_flags intl "supportedValuesOf"
    (Value.Object supported_values_of)
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);

  intl

(** Basic locale-independent string comparison for localeCompare fallback. Uses
    Unicode code point ordering since ICU4X is not available. Returns -1, 0,
    or 1. *)
let locale_compare (a : string) (b : string) : int =
  let result = String.compare a b in
  if result < 0 then -1 else if result > 0 then 1 else 0
