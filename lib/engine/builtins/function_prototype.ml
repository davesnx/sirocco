(** Function.prototype methods — ES2024 20.2.3 *)

open Engine_value

let prepend_args_opt (bound : Value.t array) (args : Value.t array) :
    Value.t array =
  let bound_len = Array.length bound in
  let args_len = Array.length args in
  if bound_len = 0 then args
  else if args_len = 0 then bound
  else
    let combined = Array.create ~len:(bound_len + args_len) Value.Undefined in
    Stdlib.Array.blit bound 0 combined 0 bound_len;
    Stdlib.Array.blit args 0 combined bound_len args_len;
    combined

let initialize ~(thrower : Builtin_types.error_thrower) ~function_prototype
    (proto : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags proto name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* Function.prototype.apply(thisArg, argArray) — ES2024 20.2.3.1 *)
  add "apply" 2 (fun this args ->
      let this_arg =
        match args with [| t; _ |] | [| t |] -> t | _ -> Value.Undefined
      in
      let arg_array =
        match args with [| _; a |] -> a | _ -> Value.Undefined
      in
      match this with
      | Object fn_obj when Value.is_callable this -> (
          let call_args =
            match arg_array with
            | Undefined | Null -> [||]
            | Object arr_obj ->
                let len = Js_object.array_length arr_obj in
                if len > 0 then
                  Array.init len ~f:(fun i -> Js_object.get_element arr_obj i)
                else
                  (* Try generic object with length property *)
                  let len_val = Js_object.get_property arr_obj "length" in
                  let len = Int.of_float (Value.to_number len_val) in
                  Array.init len ~f:(fun i -> Js_object.get_element arr_obj i)
            | _ ->
                raise
                  (Js_throw.Js_throw
                     (thrower.throw_type_error
                        "CreateListFromArrayLike called on non-object"))
          in
          match fn_obj.internal with
          | Function { fn_native = Some { nf_callback; _ }; _ } ->
              nf_callback this_arg call_args
          | BoundFunction { bd_target; bd_this; bd_args } -> (
              let full_args = prepend_args_opt bd_args call_args in
              match bd_target.internal with
              | Function { fn_native = Some { nf_callback; _ }; _ } ->
                  nf_callback bd_this full_args
              | _ ->
                  raise
                    (Js_throw.Js_throw
                       (thrower.throw_type_error "Bound target is not callable"))
              )
          | _ ->
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error "apply target is not callable")))
      | _ ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  "Function.prototype.apply called on non-function")));

  (* Function.prototype.call(thisArg, ...args) — ES2024 20.2.3.3 *)
  add "call" 1 (fun this args ->
      let this_arg =
        match args with [| t; _ |] | [| t |] -> t | _ -> Value.Undefined
      in
      let call_args =
        if Array.length args > 1 then
          Array.sub args ~pos:1 ~len:(Array.length args - 1)
        else [||]
      in
      match this with
      | Object fn_obj when Value.is_callable this -> (
          match fn_obj.internal with
          | Function { fn_native = Some { nf_callback; _ }; _ } ->
              nf_callback this_arg call_args
          | BoundFunction { bd_target; bd_this = _; bd_args } -> (
              let full_args = prepend_args_opt bd_args call_args in
              match bd_target.internal with
              | Function { fn_native = Some { nf_callback; _ }; _ } ->
                  nf_callback this_arg full_args
              | _ ->
                  raise
                    (Js_throw.Js_throw
                       (thrower.throw_type_error "Bound target is not callable"))
              )
          | _ ->
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error "call target is not callable")))
      | _ ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  "Function.prototype.call called on non-function")));

  (* Function.prototype.bind(thisArg, ...args) — ES2024 20.2.3.2 *)
  add "bind" 1 (fun this args ->
      let this_arg =
        match args with [| t; _ |] | [| t |] -> t | _ -> Value.Undefined
      in
      let bound_args =
        if Array.length args > 1 then
          Array.sub args ~pos:1 ~len:(Array.length args - 1)
        else [||]
      in
      match this with
      | Object fn_obj when Value.is_callable this ->
          let target_obj, bound_this, flattened_args =
            match fn_obj.internal with
            | BoundFunction { bd_target; bd_this; bd_args } ->
                (* Binding an already bound function ignores new thisArg and
                   prepends new arguments after existing bound args. *)
                (bd_target, bd_this, prepend_args_opt bd_args bound_args)
            | _ -> (fn_obj, this_arg, bound_args)
          in
          let bound_obj : Js_object.t =
            {
              prototype = Value.Object function_prototype;
              properties = Property_map.create ();
              elements = Dense [||];
              extensible = true;
              internal =
                BoundFunction
                  {
                    bd_target = target_obj;
                    bd_this = bound_this;
                    bd_args = flattened_args;
                  };
              property_version = 0;
              hash_code = 0;
            }
          in
          (* Set length property *)
          let target_length =
            match Js_object.get_property fn_obj "length" with
            | Int n -> Int.max 0 (n - Array.length flattened_args)
            | Float f -> Int.max 0 (Int.of_float f - Array.length flattened_args)
            | _ -> 0
          in
          Js_object.set_property_with_flags bound_obj "length"
            (Value.Int target_length)
            (Property.make_flags ~writable:false ~enumerable:false
               ~configurable:true);
          (* Set name property *)
          let target_name =
            match Js_object.get_property fn_obj "name" with
            | String s -> "bound " ^ Js_string.to_string s
            | _ -> "bound "
          in
          Js_object.set_property_with_flags bound_obj "name"
            (Value.String (Js_string.of_string target_name))
            (Property.make_flags ~writable:false ~enumerable:false
               ~configurable:true);
          Value.Object bound_obj
      | _ ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error "Bind must be called on a function")));

  (* Function.prototype.toString() — ES2024 20.2.3.5 *)
  add "toString" 0 (fun this _args ->
      match this with
      | Object obj -> (
          match obj.internal with
          | Function { fn_native = Some { nf_name; _ }; _ } ->
              Value.String
                (Js_string.of_string
                   ("function " ^ nf_name ^ "() { [native code] }"))
          | Function { fn_name; _ } ->
              Value.String
                (Js_string.of_string
                   ("function "
                   ^ Js_string.to_string fn_name
                   ^ "() { [native code] }"))
          | BoundFunction _ ->
              Value.String (Js_string.of_string "function () { [native code] }")
          | _ ->
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error
                      "Function.prototype.toString requires a function")))
      | _ ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  "Function.prototype.toString requires a function")));

  (* Function.prototype[@@hasInstance](V) — ES2024 20.2.3.6 *)
  let has_instance_fn =
    Js_object.create_function ~name:"[Symbol.hasInstance]" ~length:1
      (fun this args ->
        let v = match args with [| v |] -> v | _ -> Value.Undefined in
        match (this, v) with
        | Object fn_obj, Object v_obj when Value.is_callable this -> (
            (* OrdinaryHasInstance: walk v's prototype chain looking for F.prototype *)
            let f_proto = Js_object.get_property fn_obj "prototype" in
            match f_proto with
            | Object f_proto_obj ->
                let rec walk (o : Js_object.t) =
                  match o.prototype with
                  | Object p ->
                      if phys_equal p f_proto_obj then true else walk p
                  | _ -> false
                in
                Value.Boolean (walk v_obj)
            | _ -> Value.Boolean false)
        | _ -> Value.Boolean false)
  in
  has_instance_fn.prototype <- Value.Object function_prototype;
  Js_object.set_by_key_with_flags proto
    (Property.Key_symbol Symbol.has_instance) (Value.Object has_instance_fn)
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:true)
