let script_args : string array ref = ref [||]
let set_args args = script_args := args

let exit_callback ctx args =
  let code =
    if Array.length args >= 1 then
      Int.of_float (JSC.Value.to_number ctx args.(0))
    else 0
  in
  Stdlib.exit code

let cwd_callback ctx _args =
  let cwd = Stdlib.Sys.getcwd () in
  JSC.Value.make_string ctx cwd

let create_argv ctx =
  let args = Array.map !script_args ~f:(fun s -> JSC.Value.make_string ctx s) in
  JSC.Object.make_array ctx args

let create_env ctx =
  let env_obj = JSC.Object.make ctx in
  let env = Unix.environment () in
  Array.iter env ~f:(fun entry ->
      match String.lsplit2 entry ~on:'=' with
      | Some (key, value) ->
          JSC.Object.set_property ctx env_obj key
            (JSC.Value.make_string ctx value)
      | None -> ());
  env_obj

let register ctx =
  let global = JSC.Context.global_object ctx in
  let process = JSC.Object.make ctx in
  let argv = create_argv ctx in
  JSC.Object.set_property ctx process "argv" argv;
  let env = create_env ctx in
  JSC.Object.set_property ctx process "env" env;
  let exit_fn =
    JSC.Object.make_function_with_callback ctx (Some "exit") exit_callback
  in
  JSC.Object.set_property ctx process "exit" exit_fn;
  let cwd_fn =
    JSC.Object.make_function_with_callback ctx (Some "cwd") cwd_callback
  in
  JSC.Object.set_property ctx process "cwd" cwd_fn;
  let platform =
    match Stdlib.Sys.os_type with
    | "Unix" ->
        if Stdlib.Sys.file_exists "/System/Library" then "darwin" else "linux"
    | "Win32" | "Cygwin" -> "win32"
    | _ -> "unknown"
  in
  JSC.Object.set_property ctx process "platform"
    (JSC.Value.make_string ctx platform);
  JSC.Object.set_property ctx process "version"
    (JSC.Value.make_string ctx "v0.1.0");
  JSC.Object.set_property ctx global "process" process
