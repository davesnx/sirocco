(** Error constructor — ES2024 20.5.1 *)

open Engine_value

let create ~error_prototype ~function_prototype ~error_kind =
  Builtin_types.make_builtin_fn ~proto:function_prototype ~name:error_kind
    ~length:1 (fun _this args ->
      let message =
        match args with
        | [| Undefined |] | [||] -> ""
        | [| msg |] -> Value.to_string msg
        | _ -> ""
      in
      let err_obj =
        Js_object.create_with_proto (Value.Object error_prototype)
      in
      err_obj.internal <-
        Error
          {
            err_message = Js_string.of_string message;
            err_stack = error_kind ^ ": " ^ message;
          };
      if not (String.equal message "") then
        Js_object.set_property_with_flags err_obj "message"
          (Value.String (Js_string.of_string message))
          (Property.make_flags ~writable:true ~enumerable:false
             ~configurable:true);
      Js_object.set_property_with_flags err_obj "stack"
        (Value.String (Js_string.of_string (error_kind ^ ": " ^ message)))
        (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
      Value.Object err_obj)
