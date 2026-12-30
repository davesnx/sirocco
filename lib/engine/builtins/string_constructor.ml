(** String constructor and static methods — ES2024 22.1.1 *)

open Engine_value

let create ~thrower:(_ : Builtin_types.error_thrower) ~string_prototype
    ~function_prototype =
  let ctor =
    Builtin_types.make_builtin_fn ~proto:function_prototype ~name:"String"
      ~length:1 (fun _this args ->
        match args with
        | [||] -> Value.String (Js_string.of_string "")
        | [| v |] -> Value.String (Js_string.of_string (Value.to_string v))
        | _ -> Value.String (Js_string.of_string (Value.to_string args.(0))))
  in
  ignore (string_prototype, ctor);
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags ctor name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* String.fromCharCode(...codeUnits) — ES2024 22.1.2.1 *)
  add "fromCharCode" 1 (fun _this args ->
      let buf = Buffer.create (Array.length args) in
      Array.iter args ~f:(fun v ->
          let code = Int.of_float (Value.to_number v) land 0xFFFF in
          let ch = Char.of_int_exn (code land 0xFF) in
          Buffer.add_char buf ch);
      Value.String (Js_string.of_string (Buffer.contents buf)));

  ctor
