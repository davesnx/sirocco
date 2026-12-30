(** Object.prototype methods — ES2024 20.1.3 *)

open Engine_value

let initialize ~thrower:(_ : Builtin_types.error_thrower) ~function_prototype
    (proto : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags proto name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* Object.prototype.hasOwnProperty(V) — ES2024 20.1.3.2 *)
  add "hasOwnProperty" 1 (fun this args ->
      let key =
        match args with [| k |] -> Value.to_string k | _ -> "undefined"
      in
      match this with
      | Object obj -> Value.Boolean (Js_object.has_own_property obj key)
      | _ -> Value.Boolean false);

  (* Object.prototype.isPrototypeOf(V) — ES2024 20.1.3.4 *)
  add "isPrototypeOf" 1 (fun this args ->
      let v = match args with [| v |] -> v | _ -> Value.Undefined in
      match (this, v) with
      | Object proto_obj, Object v_obj ->
          let rec walk (o : Js_object.t) =
            match o.prototype with
            | Object p -> if phys_equal p proto_obj then true else walk p
            | _ -> false
          in
          Value.Boolean (walk v_obj)
      | _ -> Value.Boolean false);

  (* Object.prototype.propertyIsEnumerable(V) — ES2024 20.1.3.5 *)
  add "propertyIsEnumerable" 1 (fun this args ->
      let key =
        match args with [| k |] -> Value.to_string k | _ -> "undefined"
      in
      match this with
      | Object obj -> (
          let pkey = Property.key_of_string key in
          match Js_object.get_own_entry obj pkey with
          | Some entry ->
              Value.Boolean
                (Property.is_enumerable (Js_object.entry_flags entry))
          | None -> Value.Boolean false)
      | _ -> Value.Boolean false);

  (* Object.prototype.toString() — ES2024 20.1.3.6 *)
  add "toString" 0 (fun this _args ->
      match this with
      | Undefined -> Value.String (Js_string.of_string "[object Undefined]")
      | Null -> Value.String (Js_string.of_string "[object Null]")
      | Object obj ->
          let tag =
            match obj.internal with
            | Array _ -> "Array"
            | Function _ | BoundFunction _ -> "Function"
            | RegExp _ -> "RegExp"
            | Date _ -> "Date"
            | Error _ -> "Error"
            | Promise _ -> "Promise"
            | Map _ -> "Map"
            | Set _ -> "Set"
            | BooleanWrapper _ -> "Boolean"
            | NumberWrapper _ -> "Number"
            | StringWrapper _ -> "String"
            | _ -> (
                (* Check for Symbol.toStringTag *)
                match
                  Js_object.get_own_value obj
                    (Property.Key_symbol Symbol.to_string_tag)
                with
                | Some (String s) -> Js_string.to_string s
                | _ -> "Object")
          in
          Value.String (Js_string.of_string ("[object " ^ tag ^ "]"))
      | Boolean _ -> Value.String (Js_string.of_string "[object Boolean]")
      | Int _ | Float _ -> Value.String (Js_string.of_string "[object Number]")
      | String _ -> Value.String (Js_string.of_string "[object String]")
      | Symbol _ -> Value.String (Js_string.of_string "[object Symbol]")
      | BigInt _ -> Value.String (Js_string.of_string "[object BigInt]"));

  (* Object.prototype.valueOf() — ES2024 20.1.3.7 *)
  add "valueOf" 0 (fun this _args ->
      match this with
      | Object _ -> this
      | _ ->
          (* ToObject would wrap the primitive *)
          this)
