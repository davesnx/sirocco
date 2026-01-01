module Buffer = Stdlib.Buffer

let format_buffer = Buffer.create 256

let value_to_string ctx value =
  match JSC.Value.get_type ctx value with
  | JSC.Value.Undefined -> "undefined"
  | JSC.Value.Null -> "null"
  | JSC.Value.Boolean -> if JSC.Value.to_bool ctx value then "true" else "false"
  | JSC.Value.Number ->
      let n = JSC.Value.to_number ctx value in
      if Float.is_integer n then Printf.sprintf "%.0f" n
      else Printf.sprintf "%g" n
  | JSC.Value.String | JSC.Value.Object -> JSC.Value.to_string ctx value

let value_to_buffer ctx buf value =
  Buffer.add_string buf (value_to_string ctx value)

let format_args ctx args =
  let len = Array.length args in
  if len = 0 then ""
  else if len = 1 then value_to_string ctx (Array.unsafe_get args 0)
  else (
    Buffer.clear format_buffer;
    for i = 0 to len - 1 do
      if i > 0 then Buffer.add_char format_buffer ' ';
      value_to_buffer ctx format_buffer (Array.unsafe_get args i)
    done;
    Buffer.contents format_buffer)

let log_callback ctx args =
  let len = Array.length args in
  if len = 0 then Stdio.print_endline ""
  else if len = 1 then
    Stdio.print_endline (value_to_string ctx (Array.unsafe_get args 0))
  else (
    Buffer.clear format_buffer;
    for i = 0 to len - 1 do
      if i > 0 then Buffer.add_char format_buffer ' ';
      value_to_buffer ctx format_buffer (Array.unsafe_get args i)
    done;
    Stdio.print_endline (Buffer.contents format_buffer));
  JSC.Value.make_undefined ctx

let error_callback ctx args =
  Stdio.eprintf "%s\n%!" (format_args ctx args);
  JSC.Value.make_undefined ctx

let warn_callback ctx args =
  Stdio.eprintf "[WARN] %s\n%!" (format_args ctx args);
  JSC.Value.make_undefined ctx

let info_callback ctx args =
  Stdio.print_endline (format_args ctx args);
  JSC.Value.make_undefined ctx

let debug_callback ctx args =
  Stdio.printf "[DEBUG] %s\n%!" (format_args ctx args);
  JSC.Value.make_undefined ctx

let register ctx =
  let global = JSC.Context.global_object ctx in
  let console = JSC.Object.make ctx in
  let log_fn =
    JSC.Object.make_function_with_callback ctx (Some "log") log_callback
  in
  let error_fn =
    JSC.Object.make_function_with_callback ctx (Some "error") error_callback
  in
  let warn_fn =
    JSC.Object.make_function_with_callback ctx (Some "warn") warn_callback
  in
  let info_fn =
    JSC.Object.make_function_with_callback ctx (Some "info") info_callback
  in
  let debug_fn =
    JSC.Object.make_function_with_callback ctx (Some "debug") debug_callback
  in
  JSC.Object.set_property ctx console "log" log_fn;
  JSC.Object.set_property ctx console "error" error_fn;
  JSC.Object.set_property ctx console "warn" warn_fn;
  JSC.Object.set_property ctx console "info" info_fn;
  JSC.Object.set_property ctx console "debug" debug_fn;
  JSC.Object.set_property ctx global "console" console
