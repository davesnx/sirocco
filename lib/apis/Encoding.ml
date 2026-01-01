let string_to_utf8_bytes str =
  let len = String.length str in
  let bytes = Array.create ~len 0 in
  for i = 0 to len - 1 do
    bytes.(i) <- Char.to_int (String.get str i)
  done;
  bytes

let utf8_bytes_to_string bytes =
  let len = Array.length bytes in
  Stdlib.String.init len (fun i -> Char.of_int_exn (bytes.(i) land 0xFF))

let text_encoder_encode ctx args =
  if Array.length args < 1 then JSC.Object.make_array ctx [||]
  else
    let str = JSC.Value.to_string ctx args.(0) in
    let bytes = string_to_utf8_bytes str in
    let js_bytes =
      Array.map bytes ~f:(fun b -> JSC.Value.make_number ctx (Float.of_int b))
    in
    JSC.Object.make_array ctx js_bytes

let text_encoder_encode_into ctx args =
  if Array.length args < 2 then (
    let result = JSC.Object.make ctx in
    JSC.Object.set_property ctx result "read" (JSC.Value.make_number ctx 0.0);
    JSC.Object.set_property ctx result "written" (JSC.Value.make_number ctx 0.0);
    result)
  else
    let str = JSC.Value.to_string ctx args.(0) in
    let dest = args.(1) in
    let str_len = String.length str in
    let dest_len =
      let len_val = JSC.Object.get_property ctx dest "length" in
      if JSC.Value.is_number ctx len_val then
        Int.of_float (JSC.Value.to_number ctx len_val)
      else 0
    in
    let to_write = Int.min str_len dest_len in
    for i = 0 to to_write - 1 do
      let byte = Char.to_int (String.get str i) in
      JSC.Object.set_property_at_index ctx dest i
        (JSC.Value.make_number ctx (Float.of_int byte))
    done;
    let result = JSC.Object.make ctx in
    JSC.Object.set_property ctx result "read"
      (JSC.Value.make_number ctx (Float.of_int to_write));
    JSC.Object.set_property ctx result "written"
      (JSC.Value.make_number ctx (Float.of_int to_write));
    result

let text_encoder_constructor ctx _args =
  let obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx obj "encoding" (JSC.Value.make_string ctx "utf-8");
  let encode_fn =
    JSC.Object.make_function_with_callback ctx (Some "encode")
      text_encoder_encode
  in
  let encode_into_fn =
    JSC.Object.make_function_with_callback ctx (Some "encodeInto")
      text_encoder_encode_into
  in
  JSC.Object.set_property ctx obj "encode" encode_fn;
  JSC.Object.set_property ctx obj "encodeInto" encode_into_fn;
  obj

let text_decoder_decode ctx args =
  if Array.length args < 1 then JSC.Value.make_string ctx ""
  else
    let input = args.(0) in
    if JSC.Object.is_array ctx input then (
      let len_val = JSC.Object.get_property ctx input "length" in
      let len =
        if JSC.Value.is_number ctx len_val then
          Int.of_float (JSC.Value.to_number ctx len_val)
        else 0
      in
      let bytes = Array.create ~len 0 in
      for i = 0 to len - 1 do
        let v = JSC.Object.get_property_at_index ctx input i in
        if JSC.Value.is_number ctx v then
          bytes.(i) <- Int.of_float (JSC.Value.to_number ctx v)
      done;
      let str = utf8_bytes_to_string bytes in
      JSC.Value.make_string ctx str)
    else JSC.Value.make_string ctx ""

let text_decoder_constructor ctx args =
  let encoding =
    if Array.length args >= 1 then JSC.Value.to_string ctx args.(0) else "utf-8"
  in
  let obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx obj "encoding"
    (JSC.Value.make_string ctx encoding);
  JSC.Object.set_property ctx obj "fatal" (JSC.Value.make_bool ctx false);
  JSC.Object.set_property ctx obj "ignoreBOM" (JSC.Value.make_bool ctx false);
  let decode_fn =
    JSC.Object.make_function_with_callback ctx (Some "decode")
      text_decoder_decode
  in
  JSC.Object.set_property ctx obj "decode" decode_fn;
  obj

let register ctx =
  let global = JSC.Context.global_object ctx in
  let text_encoder_ctor =
    JSC.Object.make_function_with_callback ctx (Some "TextEncoder")
      text_encoder_constructor
  in
  let text_decoder_ctor =
    JSC.Object.make_function_with_callback ctx (Some "TextDecoder")
      text_decoder_constructor
  in
  JSC.Object.set_property ctx global "TextEncoder" text_encoder_ctor;
  JSC.Object.set_property ctx global "TextDecoder" text_decoder_ctor
