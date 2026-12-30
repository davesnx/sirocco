(** Array constructor and static methods — ES2024 23.1.1 *)

open Engine_value

let create ~(thrower : Builtin_types.error_thrower) ~array_prototype
    ~function_prototype =
  let ctor =
    Builtin_types.make_builtin_fn ~proto:function_prototype ~name:"Array"
      ~length:1 (fun _this args ->
        match args with
        | [||] ->
            let obj = Js_object.create_array [||] in
            obj.prototype <- Value.Object array_prototype;
            Value.Object obj
        | [| Int n |] ->
            if n < 0 then
              raise
                (Js_throw.Js_throw
                   (thrower.throw_range_error "Invalid array length"));
            let obj =
              Js_object.create_array (Array.create ~len:n Value.Undefined)
            in
            obj.prototype <- Value.Object array_prototype;
            Value.Object obj
        | [| Float f |] ->
            let n = Int.of_float f in
            if (not (Float.equal (Float.of_int n) f)) || n < 0 then
              raise
                (Js_throw.Js_throw
                   (thrower.throw_range_error "Invalid array length"));
            let obj =
              Js_object.create_array (Array.create ~len:n Value.Undefined)
            in
            obj.prototype <- Value.Object array_prototype;
            Value.Object obj
        | _ ->
            let obj = Js_object.create_array (Array.copy args) in
            obj.prototype <- Value.Object array_prototype;
            Value.Object obj)
  in
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags ctor name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* Array.isArray(arg) — ES2024 23.1.2.2 *)
  add "isArray" 1 (fun _this args ->
      match args with
      | [| Object obj |] -> (
          match obj.internal with
          | Array _ -> Value.js_true
          | _ -> Value.js_false)
      | _ -> Value.js_false);

  (* Array.from(items [, mapfn [, thisArg]]) — ES2024 23.1.2.1 *)
  add "from" 1 (fun _this args ->
      let items =
        match args with
        | [| i; _; _ |] | [| i; _ |] | [| i |] -> i
        | _ -> Value.Undefined
      in
      let mapfn =
        match args with [| _; m; _ |] | [| _; m |] -> Some m | _ -> None
      in
      let this_arg =
        match args with [| _; _; t |] -> t | _ -> Value.Undefined
      in
      match items with
      | Object obj ->
          let len =
            match obj.internal with
            | Array data -> data.arr_length
            | _ ->
                let len_val = Js_object.get_property obj "length" in
                Int.max 0 (Int.of_float (Value.to_number len_val))
          in
          let result =
            Array.init len ~f:(fun i ->
                let v = Js_object.get_element obj i in
                match mapfn with
                | Some (Object fn_obj)
                  when Value.is_callable (Value.Object fn_obj) -> (
                    match fn_obj.internal with
                    | Function { fn_native = Some { nf_callback; _ }; _ } ->
                        nf_callback this_arg [| v; Value.Int i |]
                    | _ -> v)
                | _ -> v)
          in
          let arr_obj = Js_object.create_array result in
          arr_obj.prototype <- Value.Object array_prototype;
          Value.Object arr_obj
      | _ ->
          let arr_obj = Js_object.create_array [||] in
          arr_obj.prototype <- Value.Object array_prototype;
          Value.Object arr_obj);

  (* Array.of(...items) — ES2024 23.1.2.3 *)
  add "of" 0 (fun _this args ->
      let obj = Js_object.create_array (Array.copy args) in
      obj.prototype <- Value.Object array_prototype;
      Value.Object obj);

  ctor
