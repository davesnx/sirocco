(** Object constructor and static methods — ES2024 20.1 *)

open Engine_value

let create ~(thrower : Builtin_types.error_thrower) ~object_prototype
    ~array_prototype ~function_prototype =
  let ctor =
    Builtin_types.make_builtin_fn ~proto:function_prototype ~name:"Object"
      ~length:1 (fun _this args ->
        match args with
        | [| Undefined |] | [| Null |] | [||] ->
            Value.Object
              (Js_object.create_with_proto (Value.Object object_prototype))
        | [| Object _ as v |] -> v
        | [| v |] ->
            (* ToObject for primitives *)
            let obj =
              Js_object.create_with_proto (Value.Object object_prototype)
            in
            (match v with
            | String s -> obj.internal <- StringWrapper s
            | Int i -> obj.internal <- NumberWrapper (Float.of_int i)
            | Float f -> obj.internal <- NumberWrapper f
            | Boolean b -> obj.internal <- BooleanWrapper b
            | Symbol s -> obj.internal <- SymbolWrapper s
            | _ -> ());
            Value.Object obj
        | _ ->
            Value.Object
              (Js_object.create_with_proto (Value.Object object_prototype)))
  in
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags ctor name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* Object.keys(O) — ES2024 20.1.2.16 *)
  add "keys" 1 (fun _this args ->
      let obj =
        match args with
        | [| Object o |] -> o
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "Object.keys called on non-object"))
      in
      let keys = Js_object.own_string_keys obj in
      let arr =
        Array.of_list
          (List.map keys ~f:(fun k -> Value.String (Js_string.of_string k)))
      in
      let result = Js_object.create_array arr in
      result.prototype <- Value.Object array_prototype;
      Value.Object result);

  (* Object.values(O) — ES2024 20.1.2.22 *)
  add "values" 1 (fun _this args ->
      let obj =
        match args with
        | [| Object o |] -> o
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "Object.values called on non-object"))
      in
      let keys = Js_object.own_string_keys obj in
      let arr =
        Array.of_list (List.map keys ~f:(fun k -> Js_object.get_property obj k))
      in
      let result = Js_object.create_array arr in
      result.prototype <- Value.Object array_prototype;
      Value.Object result);

  (* Object.entries(O) — ES2024 20.1.2.5 *)
  add "entries" 1 (fun _this args ->
      let obj =
        match args with
        | [| Object o |] -> o
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "Object.entries called on non-object"))
      in
      let keys = Js_object.own_string_keys obj in
      let arr =
        Array.of_list
          (List.map keys ~f:(fun k ->
               let pair =
                 Js_object.create_array
                   [|
                     Value.String (Js_string.of_string k);
                     Js_object.get_property obj k;
                   |]
               in
               Value.Object pair))
      in
      let result = Js_object.create_array arr in
      result.prototype <- Value.Object array_prototype;
      Value.Object result);

  (* Object.assign(target, ...sources) — ES2024 20.1.2.1 *)
  add "assign" 2 (fun _this args ->
      if Array.length args = 0 then
        raise
          (Js_throw.Js_throw
             (thrower.throw_type_error "Cannot convert undefined to object"));
      let target =
        match args.(0) with
        | Object o -> o
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "Cannot convert to object"))
      in
      for i = 1 to Array.length args - 1 do
        match args.(i) with
        | Object source ->
            let keys = Js_object.own_string_keys source in
            List.iter keys ~f:(fun k ->
                let v = Js_object.get_property source k in
                Js_object.set_property target k v)
        | Undefined | Null -> () (* Skip *)
        | _ -> ()
      done;
      Value.Object target);

  (* Object.create(proto [, propertiesObject]) — ES2024 20.1.2.2 *)
  add "create" 2 (fun _this args ->
      let proto =
        match args with
        | [| Object _ as p; _ |] | [| Object _ as p |] -> p
        | [| Null; _ |] | [| Null |] -> Value.Null
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error
                    "Object prototype may only be an Object or null"))
      in
      let obj = Js_object.create_with_proto proto in
      Value.Object obj);

  (* Object.freeze(O) — ES2024 20.1.2.6 *)
  add "freeze" 1 (fun _this args ->
      match args with
      | [| Object obj |] ->
          Js_object.prevent_extensions obj;
          let keys = Js_object.own_property_keys obj in
          List.iter keys ~f:(fun key ->
              match Js_object.get_own_entry obj key with
              | Some (DataProperty { pe_value; pe_flags }) ->
                  let new_flags =
                    Property.make_flags ~writable:false
                      ~enumerable:(Property.is_enumerable pe_flags)
                      ~configurable:false
                  in
                  let (_ : bool) =
                    Js_object.define_own_property obj key
                      (DataProperty { pe_value; pe_flags = new_flags })
                  in
                  ()
              | Some (AccessorProperty { pe_get; pe_set; pe_flags }) ->
                  let new_flags =
                    Property.make_flags ~writable:false
                      ~enumerable:(Property.is_enumerable pe_flags)
                      ~configurable:false
                  in
                  let (_ : bool) =
                    Js_object.define_own_property obj key
                      (AccessorProperty { pe_get; pe_set; pe_flags = new_flags })
                  in
                  ()
              | None -> ());
          Value.Object obj
      | [| v |] -> v (* Non-object: return value *)
      | _ -> Value.Undefined);

  (* Object.isFrozen(O) — ES2024 20.1.2.14 *)
  add "isFrozen" 1 (fun _this args ->
      match args with
      | [| Object obj |] -> Value.Boolean (Js_object.is_frozen obj)
      | _ -> Value.Boolean true);

  (* Object.isSealed(O) — ES2024 20.1.2.15 *)
  add "isSealed" 1 (fun _this args ->
      match args with
      | [| Object obj |] -> Value.Boolean (Js_object.is_sealed obj)
      | _ -> Value.Boolean true);

  (* Object.getPrototypeOf(O) — ES2024 20.1.2.12 *)
  add "getPrototypeOf" 1 (fun _this args ->
      match args with
      | [| Object obj |] -> obj.prototype
      | _ ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  "Object.getPrototypeOf called on non-object")));

  (* Object.setPrototypeOf(O, proto) — ES2024 20.1.2.21 *)
  add "setPrototypeOf" 2 (fun _this args ->
      match args with
      | [| Object obj; proto |] -> (
          match proto with
          | Object _ | Null ->
              Js_object.set_prototype obj proto;
              Value.Object obj
          | _ ->
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error
                      "Object prototype may only be an Object or null")))
      | _ ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  "Object.setPrototypeOf called on non-object")));

  (* Object.getOwnPropertyNames(O) — ES2024 20.1.2.9 *)
  add "getOwnPropertyNames" 1 (fun _this args ->
      let obj =
        match args with
        | [| Object o |] -> o
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "Cannot convert to object"))
      in
      let keys = Js_object.own_property_keys obj in
      let string_keys =
        List.filter_map keys ~f:(fun k ->
            match k with
            | Property.Key_string s ->
                Some (Value.String (Js_string.of_string s))
            | Property.Key_index i ->
                Some (Value.String (Js_string.of_string (Int.to_string i)))
            | Property.Key_symbol _ -> None)
      in
      let result = Js_object.create_array (Array.of_list string_keys) in
      result.prototype <- Value.Object array_prototype;
      Value.Object result);

  (* Object.defineProperty(O, P, Attributes) — ES2024 20.1.2.3 *)
  add "defineProperty" 3 (fun _this args ->
      let obj =
        match args with
        | [| Object o; _; _ |] -> o
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error
                    "Object.defineProperty called on non-object"))
      in
      let key =
        match args with
        | [| _; k; _ |] -> Property.key_of_string (Value.to_string k)
        | _ -> Property.Key_string "undefined"
      in
      let desc_obj =
        match args with
        | [| _; _; Object d |] -> d
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error
                    "Property description must be an object"))
      in
      (* Read descriptor fields *)
      let has_value = Js_object.has_own_property desc_obj "value" in
      let has_writable = Js_object.has_own_property desc_obj "writable" in
      let has_get = Js_object.has_own_property desc_obj "get" in
      let has_set = Js_object.has_own_property desc_obj "set" in
      let has_enumerable = Js_object.has_own_property desc_obj "enumerable" in
      let has_configurable =
        Js_object.has_own_property desc_obj "configurable"
      in
      let enumerable =
        if has_enumerable then
          Value.to_boolean (Js_object.get_property desc_obj "enumerable")
        else false
      in
      let configurable =
        if has_configurable then
          Value.to_boolean (Js_object.get_property desc_obj "configurable")
        else false
      in
      (if has_get || has_set then (
         (* Accessor descriptor *)
         if has_value || has_writable then
           raise
             (Js_throw.Js_throw
                (thrower.throw_type_error
                   "Invalid property descriptor: data and accessor"));
         let get_fn =
           if has_get then Js_object.get_property desc_obj "get"
           else Value.Undefined
         in
         let set_fn =
           if has_set then Js_object.get_property desc_obj "set"
           else Value.Undefined
         in
         let flags =
           Property.make_flags ~writable:false ~enumerable ~configurable
         in
         let (_ : bool) =
           Js_object.define_own_property obj key
             (AccessorProperty
                { pe_get = get_fn; pe_set = set_fn; pe_flags = flags })
         in
         ())
       else
         (* Data descriptor *)
         let value =
           if has_value then Js_object.get_property desc_obj "value"
           else Value.Undefined
         in
         let writable =
           if has_writable then
             Value.to_boolean (Js_object.get_property desc_obj "writable")
           else false
         in
         let flags = Property.make_flags ~writable ~enumerable ~configurable in
         let (_ : bool) =
           Js_object.define_own_property obj key
             (DataProperty { pe_value = value; pe_flags = flags })
         in
         ());
      Value.Object obj);

  (* Object.is(value1, value2) — ES2024 20.1.2.13 *)
  add "is" 2 (fun _this args ->
      let v1 =
        match args with [| v; _ |] -> v | [| v |] -> v | _ -> Value.Undefined
      in
      let v2 = match args with [| _; v |] -> v | _ -> Value.Undefined in
      Value.Boolean (Value.same_value v1 v2));

  (* Object.hasOwn(O, P) — ES2024 20.1.2.13.1 *)
  add "hasOwn" 2 (fun _this args ->
      match args with
      | [| Object obj; key |] ->
          let k = Value.to_string key in
          Value.Boolean (Js_object.has_own_property obj k)
      | _ -> Value.Boolean false);

  ctor
