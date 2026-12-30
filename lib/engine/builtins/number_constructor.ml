(** Number constructor and static methods — ES2024 21.1.1 *)

open Engine_value

let create ~thrower:(_ : Builtin_types.error_thrower) ~number_prototype
    ~function_prototype =
  let ctor =
    Builtin_types.make_builtin_fn ~proto:function_prototype ~name:"Number"
      ~length:1 (fun _this args ->
        match args with
        | [||] -> Value.Int 0
        | [| v |] -> Value.number (Value.to_number v)
        | _ -> Value.number (Value.to_number args.(0)))
  in
  ignore number_prototype;
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags ctor name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* Static properties *)
  let nef =
    Property.make_flags ~writable:false ~enumerable:false ~configurable:false
  in
  Js_object.set_property_with_flags ctor "EPSILON"
    (Value.Float 2.2204460492503131e-16) nef;
  Js_object.set_property_with_flags ctor "MAX_SAFE_INTEGER"
    (Value.Float 9007199254740991.0) nef;
  Js_object.set_property_with_flags ctor "MIN_SAFE_INTEGER"
    (Value.Float (-9007199254740991.0)) nef;
  Js_object.set_property_with_flags ctor "MAX_VALUE"
    (Value.Float Float.max_finite_value) nef;
  Js_object.set_property_with_flags ctor "MIN_VALUE"
    (Value.Float Float.min_positive_normal_value) nef;
  Js_object.set_property_with_flags ctor "NaN" (Value.Float Float.nan) nef;
  Js_object.set_property_with_flags ctor "POSITIVE_INFINITY"
    (Value.Float Float.infinity) nef;
  Js_object.set_property_with_flags ctor "NEGATIVE_INFINITY"
    (Value.Float Float.neg_infinity) nef;

  (* Number.isFinite(number) — ES2024 21.1.2.1 *)
  add "isFinite" 1 (fun _this args ->
      match args with
      | [| Float f |] -> Value.Boolean (Float.is_finite f)
      | [| Int _ |] -> Value.js_true
      | _ -> Value.js_false);

  (* Number.isInteger(number) — ES2024 21.1.2.2 *)
  add "isInteger" 1 (fun _this args ->
      match args with
      | [| Int _ |] -> Value.js_true
      | [| Float f |] ->
          Value.Boolean
            (Float.is_finite f && Float.equal f (Float.round_nearest f))
      | _ -> Value.js_false);

  (* Number.isNaN(number) — ES2024 21.1.2.3 *)
  add "isNaN" 1 (fun _this args ->
      match args with
      | [| Float f |] -> Value.Boolean (Float.is_nan f)
      | _ -> Value.js_false);

  (* Number.isSafeInteger(number) — ES2024 21.1.2.4 *)
  add "isSafeInteger" 1 (fun _this args ->
      match args with
      | [| Int _ |] -> Value.js_true
      | [| Float f |] ->
          Value.Boolean
            (Float.is_finite f
            && Float.equal f (Float.round_nearest f)
            && Float.(Float.abs f <= 9007199254740991.0))
      | _ -> Value.js_false);

  (* Number.parseInt(string, radix) — ES2024 21.1.2.5 *)
  add "parseInt" 2 (fun _this args -> Global_functions.parse_int args);

  (* Number.parseFloat(string) — ES2024 21.1.2.6 *)
  add "parseFloat" 1 (fun _this args -> Global_functions.parse_float args);

  ctor
