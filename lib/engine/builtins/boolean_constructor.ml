(** Boolean constructor — ES2024 20.3.1 *)

open Engine_value

let create ~thrower:(_ : Builtin_types.error_thrower) ~boolean_prototype
    ~function_prototype =
  ignore boolean_prototype;
  Builtin_types.make_builtin_fn ~proto:function_prototype ~name:"Boolean" ~length:1
    (fun _this args ->
      match args with
      | [||] -> Value.js_false
      | [| v |] -> Value.of_bool (Value.to_boolean v)
      | _ -> Value.of_bool (Value.to_boolean args.(0)))
