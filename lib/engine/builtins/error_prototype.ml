(** Error.prototype methods — ES2024 20.5.3 *)

open Engine_value

let initialize ~thrower:(_ : Builtin_types.error_thrower) ~function_prototype
    (proto : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags proto name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* Error.prototype.toString() — ES2024 20.5.3.4 *)
  add "toString" 0 (fun this _args ->
      match this with
      | Object obj ->
          let name =
            match Js_object.get_property obj "name" with
            | Undefined -> "Error"
            | v -> Value.to_string v
          in
          let msg =
            match Js_object.get_property obj "message" with
            | Undefined -> ""
            | v -> Value.to_string v
          in
          if String.equal name "" then Value.String (Js_string.of_string msg)
          else if String.equal msg "" then
            Value.String (Js_string.of_string name)
          else Value.String (Js_string.of_string (name ^ ": " ^ msg))
      | _ -> Value.String (Js_string.of_string "Error"))
