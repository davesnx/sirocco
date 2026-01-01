let buffer_marker = "__isBuffer__"

let is_buffer ctx obj =
  if JSC.Value.is_object ctx obj then
    let marker = JSC.Object.get_property ctx obj buffer_marker in
    JSC.Value.is_boolean ctx marker && JSC.Value.to_bool ctx marker
  else false

let get_buffer_data ctx obj =
  let data = JSC.Object.get_property ctx obj "__data__" in
  if JSC.Object.is_array ctx data then (
    let len_val = JSC.Object.get_property ctx data "length" in
    let len =
      if JSC.Value.is_number ctx len_val then
        Int.of_float (JSC.Value.to_number ctx len_val)
      else 0
    in
    let arr = Array.create ~len 0 in
    for i = 0 to len - 1 do
      let v = JSC.Object.get_property_at_index ctx data i in
      if JSC.Value.is_number ctx v then
        arr.(i) <- Int.of_float (JSC.Value.to_number ctx v) land 0xFF
    done;
    arr)
  else [||]

let rec make_buffer ctx bytes =
  let obj = JSC.Object.make ctx in
  let len = Array.length bytes in
  let data =
    JSC.Object.make_array ctx
      (Array.map bytes ~f:(fun b -> JSC.Value.make_number ctx (Float.of_int b)))
  in
  JSC.Object.set_property ctx obj "__data__" data;
  JSC.Object.set_property ctx obj buffer_marker (JSC.Value.make_bool ctx true);
  JSC.Object.set_property ctx obj "length"
    (JSC.Value.make_number ctx (Float.of_int len));
  for i = 0 to len - 1 do
    JSC.Object.set_property_at_index ctx obj i
      (JSC.Value.make_number ctx (Float.of_int bytes.(i)))
  done;
  let to_string_fn =
    JSC.Object.make_function_with_callback ctx (Some "toString")
      (fun _ctx args ->
        let encoding =
          if Array.length args >= 1 then JSC.Value.to_string _ctx args.(0)
          else "utf8"
        in
        let data = get_buffer_data _ctx obj in
        let str =
          if
            String.equal encoding "utf8"
            || String.equal encoding "utf-8"
            || String.equal encoding "ascii"
          then
            Stdlib.String.init (Array.length data) (fun i ->
                Char.of_int_exn (data.(i) land 0xFF))
          else if String.equal encoding "hex" then
            Array.to_list data
            |> List.map ~f:(fun b -> Printf.sprintf "%02x" b)
            |> String.concat
          else if String.equal encoding "base64" then (
            let chars =
              "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
            in
            let len = Array.length data in
            let buf = Stdlib.Buffer.create ((len + 2) / 3 * 4) in
            let i = ref 0 in
            while !i < len do
              let b0 = data.(!i) in
              let b1 = if !i + 1 < len then data.(!i + 1) else 0 in
              let b2 = if !i + 2 < len then data.(!i + 2) else 0 in
              Stdlib.Buffer.add_char buf
                (String.get chars ((b0 lsr 2) land 0x3F));
              Stdlib.Buffer.add_char buf
                (String.get chars ((b0 lsl 4) lor (b1 lsr 4) land 0x3F));
              if !i + 1 < len then
                Stdlib.Buffer.add_char buf
                  (String.get chars ((b1 lsl 2) lor (b2 lsr 6) land 0x3F))
              else Stdlib.Buffer.add_char buf '=';
              if !i + 2 < len then
                Stdlib.Buffer.add_char buf (String.get chars (b2 land 0x3F))
              else Stdlib.Buffer.add_char buf '=';
              i := !i + 3
            done;
            Stdlib.Buffer.contents buf)
          else
            Stdlib.String.init (Array.length data) (fun i ->
                Char.of_int_exn (data.(i) land 0xFF))
        in
        JSC.Value.make_string _ctx str)
  in
  let slice_fn =
    JSC.Object.make_function_with_callback ctx (Some "slice") (fun _ctx args ->
        let data = get_buffer_data _ctx obj in
        let len = Array.length data in
        let start =
          if Array.length args >= 1 then
            let s = Int.of_float (JSC.Value.to_number _ctx args.(0)) in
            if s < 0 then Int.max 0 (len + s) else Int.min s len
          else 0
        in
        let end_ =
          if Array.length args >= 2 then
            let e = Int.of_float (JSC.Value.to_number _ctx args.(1)) in
            if e < 0 then Int.max 0 (len + e) else Int.min e len
          else len
        in
        let slice_len = Int.max 0 (end_ - start) in
        let slice_data = Array.sub data ~pos:start ~len:slice_len in
        make_buffer _ctx slice_data)
  in
  let copy_fn =
    JSC.Object.make_function_with_callback ctx (Some "copy") (fun _ctx args ->
        if Array.length args < 1 then JSC.Value.make_number _ctx 0.0
        else
          let target = args.(0) in
          let src_data = get_buffer_data _ctx obj in
          let src_len = Array.length src_data in
          let target_start =
            if Array.length args >= 2 then
              Int.of_float (JSC.Value.to_number _ctx args.(1))
            else 0
          in
          let source_start =
            if Array.length args >= 3 then
              Int.of_float (JSC.Value.to_number _ctx args.(2))
            else 0
          in
          let source_end =
            if Array.length args >= 4 then
              Int.of_float (JSC.Value.to_number _ctx args.(3))
            else src_len
          in
          let to_copy = source_end - source_start in
          for i = 0 to to_copy - 1 do
            let byte = src_data.(source_start + i) in
            JSC.Object.set_property_at_index _ctx target (target_start + i)
              (JSC.Value.make_number _ctx (Float.of_int byte));
            let target_data = JSC.Object.get_property _ctx target "__data__" in
            if JSC.Object.is_array _ctx target_data then
              JSC.Object.set_property_at_index _ctx target_data
                (target_start + i)
                (JSC.Value.make_number _ctx (Float.of_int byte))
          done;
          JSC.Value.make_number _ctx (Float.of_int to_copy))
  in
  let write_fn =
    JSC.Object.make_function_with_callback ctx (Some "write") (fun _ctx args ->
        if Array.length args < 1 then JSC.Value.make_number _ctx 0.0
        else
          let str = JSC.Value.to_string _ctx args.(0) in
          let offset =
            if Array.length args >= 2 then
              Int.of_float (JSC.Value.to_number _ctx args.(1))
            else 0
          in
          let str_len = String.length str in
          let data = JSC.Object.get_property _ctx obj "__data__" in
          let buf_len =
            let l = JSC.Object.get_property _ctx obj "length" in
            Int.of_float (JSC.Value.to_number _ctx l)
          in
          let to_write = Int.min str_len (buf_len - offset) in
          for i = 0 to to_write - 1 do
            let byte = Char.to_int (String.get str i) in
            JSC.Object.set_property_at_index _ctx obj (offset + i)
              (JSC.Value.make_number _ctx (Float.of_int byte));
            if JSC.Object.is_array _ctx data then
              JSC.Object.set_property_at_index _ctx data (offset + i)
                (JSC.Value.make_number _ctx (Float.of_int byte))
          done;
          JSC.Value.make_number _ctx (Float.of_int to_write))
  in
  let equals_fn =
    JSC.Object.make_function_with_callback ctx (Some "equals") (fun _ctx args ->
        if Array.length args < 1 then JSC.Value.make_bool _ctx false
        else
          let other = args.(0) in
          if not (is_buffer _ctx other) then JSC.Value.make_bool _ctx false
          else
            let data1 = get_buffer_data _ctx obj in
            let data2 = get_buffer_data _ctx other in
            JSC.Value.make_bool _ctx (Array.equal Int.equal data1 data2))
  in
  JSC.Object.set_property ctx obj "toString" to_string_fn;
  JSC.Object.set_property ctx obj "slice" slice_fn;
  JSC.Object.set_property ctx obj "subarray" slice_fn;
  JSC.Object.set_property ctx obj "copy" copy_fn;
  JSC.Object.set_property ctx obj "write" write_fn;
  JSC.Object.set_property ctx obj "equals" equals_fn;
  obj

let buffer_from ctx args =
  if Array.length args < 1 then make_buffer ctx [||]
  else
    let input = args.(0) in
    if JSC.Value.is_string ctx input then
      let str = JSC.Value.to_string ctx input in
      let encoding =
        if Array.length args >= 2 then JSC.Value.to_string ctx args.(1)
        else "utf8"
      in
      let bytes =
        if String.equal encoding "utf8" || String.equal encoding "utf-8" then
          let len = String.length str in
          Array.init len ~f:(fun i -> Char.to_int (String.get str i))
        else if String.equal encoding "hex" then
          let len = String.length str / 2 in
          Array.init len ~f:(fun i ->
              let hex = String.sub str ~pos:(i * 2) ~len:2 in
              Int.of_string ("0x" ^ hex))
        else if String.equal encoding "base64" then (
          let decode_char c =
            match c with
            | 'A' .. 'Z' -> Char.to_int c - Char.to_int 'A'
            | 'a' .. 'z' -> Char.to_int c - Char.to_int 'a' + 26
            | '0' .. '9' -> Char.to_int c - Char.to_int '0' + 52
            | '+' -> 62
            | '/' -> 63
            | _ -> 0
          in
          let str = String.filter str ~f:(fun c -> not (Char.equal c '=')) in
          let len = String.length str in
          let out_len = len * 3 / 4 in
          let result = Array.create ~len:out_len 0 in
          let i = ref 0 in
          let j = ref 0 in
          while !i < len do
            let b0 = if !i < len then decode_char (String.get str !i) else 0 in
            let b1 =
              if !i + 1 < len then decode_char (String.get str (!i + 1)) else 0
            in
            let b2 =
              if !i + 2 < len then decode_char (String.get str (!i + 2)) else 0
            in
            let b3 =
              if !i + 3 < len then decode_char (String.get str (!i + 3)) else 0
            in
            if !j < out_len then
              result.(!j) <- (b0 lsl 2) lor (b1 lsr 4) land 0xFF;
            if !j + 1 < out_len then
              result.(!j + 1) <- (b1 lsl 4) lor (b2 lsr 2) land 0xFF;
            if !j + 2 < out_len then
              result.(!j + 2) <- (b2 lsl 6) lor b3 land 0xFF;
            i := !i + 4;
            j := !j + 3
          done;
          result)
        else
          let len = String.length str in
          Array.init len ~f:(fun i -> Char.to_int (String.get str i))
      in
      make_buffer ctx bytes
    else if JSC.Object.is_array ctx input then (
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
          bytes.(i) <- Int.of_float (JSC.Value.to_number ctx v) land 0xFF
      done;
      make_buffer ctx bytes)
    else if is_buffer ctx input then
      let bytes = get_buffer_data ctx input in
      make_buffer ctx bytes
    else make_buffer ctx [||]

let buffer_alloc ctx args =
  if Array.length args < 1 then make_buffer ctx [||]
  else
    let size = Int.of_float (JSC.Value.to_number ctx args.(0)) in
    let fill =
      if Array.length args >= 2 then
        if JSC.Value.is_number ctx args.(1) then
          Int.of_float (JSC.Value.to_number ctx args.(1)) land 0xFF
        else if JSC.Value.is_string ctx args.(1) then
          let s = JSC.Value.to_string ctx args.(1) in
          if String.length s > 0 then Char.to_int (String.get s 0) else 0
        else 0
      else 0
    in
    let bytes = Array.create ~len:size fill in
    make_buffer ctx bytes

let buffer_alloc_unsafe ctx args =
  if Array.length args < 1 then make_buffer ctx [||]
  else
    let size = Int.of_float (JSC.Value.to_number ctx args.(0)) in
    let bytes = Array.create ~len:size 0 in
    make_buffer ctx bytes

let buffer_concat ctx args =
  if Array.length args < 1 then make_buffer ctx [||]
  else
    let list = args.(0) in
    if not (JSC.Object.is_array ctx list) then make_buffer ctx [||]
    else
      let len_val = JSC.Object.get_property ctx list "length" in
      let len =
        if JSC.Value.is_number ctx len_val then
          Int.of_float (JSC.Value.to_number ctx len_val)
        else 0
      in
      let all_bytes = ref [] in
      for i = 0 to len - 1 do
        let buf = JSC.Object.get_property_at_index ctx list i in
        if is_buffer ctx buf then
          let data = get_buffer_data ctx buf in
          all_bytes := !all_bytes @ Array.to_list data
      done;
      make_buffer ctx (Array.of_list !all_bytes)

let buffer_is_buffer ctx args =
  if Array.length args < 1 then JSC.Value.make_bool ctx false
  else JSC.Value.make_bool ctx (is_buffer ctx args.(0))

let buffer_byte_length ctx args =
  if Array.length args < 1 then JSC.Value.make_number ctx 0.0
  else if JSC.Value.is_string ctx args.(0) then
    let str = JSC.Value.to_string ctx args.(0) in
    JSC.Value.make_number ctx (Float.of_int (String.length str))
  else if is_buffer ctx args.(0) then
    let data = get_buffer_data ctx args.(0) in
    JSC.Value.make_number ctx (Float.of_int (Array.length data))
  else JSC.Value.make_number ctx 0.0

let register ctx =
  let global = JSC.Context.global_object ctx in
  let buffer_obj = JSC.Object.make ctx in
  let from_fn =
    JSC.Object.make_function_with_callback ctx (Some "from") buffer_from
  in
  let alloc_fn =
    JSC.Object.make_function_with_callback ctx (Some "alloc") buffer_alloc
  in
  let alloc_unsafe_fn =
    JSC.Object.make_function_with_callback ctx (Some "allocUnsafe")
      buffer_alloc_unsafe
  in
  let concat_fn =
    JSC.Object.make_function_with_callback ctx (Some "concat") buffer_concat
  in
  let is_buffer_fn =
    JSC.Object.make_function_with_callback ctx (Some "isBuffer")
      buffer_is_buffer
  in
  let byte_length_fn =
    JSC.Object.make_function_with_callback ctx (Some "byteLength")
      buffer_byte_length
  in
  JSC.Object.set_property ctx buffer_obj "from" from_fn;
  JSC.Object.set_property ctx buffer_obj "alloc" alloc_fn;
  JSC.Object.set_property ctx buffer_obj "allocUnsafe" alloc_unsafe_fn;
  JSC.Object.set_property ctx buffer_obj "concat" concat_fn;
  JSC.Object.set_property ctx buffer_obj "isBuffer" is_buffer_fn;
  JSC.Object.set_property ctx buffer_obj "byteLength" byte_length_fn;
  JSC.Object.set_property ctx global "Buffer" buffer_obj
