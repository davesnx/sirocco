(** JSON object — ES2024 25.5 *)

open Engine_value

let initialize ~(thrower : Builtin_types.error_thrower) ~function_prototype
    (json : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags json name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* @@toStringTag *)
  Js_object.set_by_key_with_flags json
    (Property.Key_symbol Symbol.to_string_tag)
    (Value.String (Js_string.of_string "JSON"))
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:true);

  (* JSON.parse(text [, reviver]) — ES2024 25.5.1
     Simplified: uses OCaml's Yojson-like parser or manual implementation *)
  add "parse" 2 (fun _this args ->
      let text =
        match args with
        | [| t; _ |] | [| t |] -> Value.to_string t
        | _ -> "undefined"
      in
      (* Simple recursive descent JSON parser *)
      let pos = ref 0 in
      let len = String.length text in
      let skip_ws () =
        while !pos < len && Char.is_whitespace (String.get text !pos) do
          Int.incr pos
        done
      in
      let peek () =
        skip_ws ();
        if !pos < len then Some (String.get text !pos) else None
      in
      let consume c =
        skip_ws ();
        if !pos < len && Char.equal (String.get text !pos) c then Int.incr pos
        else
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  ("JSON.parse: expected '" ^ String.make 1 c ^ "'")))
      in
      let consume_string () =
        skip_ws ();
        consume '"';
        let buf = Buffer.create 32 in
        let done_ = ref false in
        while not !done_ do
          if !pos >= len then
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "JSON.parse: unterminated string"));
          let c = String.get text !pos in
          Int.incr pos;
          if Char.equal c '"' then done_ := true
          else if Char.equal c '\\' then (
            if !pos >= len then
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error "JSON.parse: bad escape"));
            let esc = String.get text !pos in
            Int.incr pos;
            match esc with
            | '"' -> Buffer.add_char buf '"'
            | '\\' -> Buffer.add_char buf '\\'
            | '/' -> Buffer.add_char buf '/'
            | 'b' -> Buffer.add_char buf '\b'
            | 'f' -> Buffer.add_char buf '\012'
            | 'n' -> Buffer.add_char buf '\n'
            | 'r' -> Buffer.add_char buf '\r'
            | 't' -> Buffer.add_char buf '\t'
            | 'u' ->
                (* Parse 4 hex digits *)
                if !pos + 4 > len then
                  raise
                    (Js_throw.Js_throw
                       (thrower.throw_type_error
                          "JSON.parse: bad unicode escape"));
                let hex = String.sub text ~pos:!pos ~len:4 in
                pos := !pos + 4;
                let code = Int.of_string ("0x" ^ hex) in
                if code < 128 then Buffer.add_char buf (Char.of_int_exn code)
                else if code < 0x800 then (
                  Buffer.add_char buf (Char.of_int_exn (0xC0 lor (code lsr 6)));
                  Buffer.add_char buf
                    (Char.of_int_exn (0x80 lor (code land 0x3F))))
                else (
                  Buffer.add_char buf (Char.of_int_exn (0xE0 lor (code lsr 12)));
                  Buffer.add_char buf
                    (Char.of_int_exn (0x80 lor ((code lsr 6) land 0x3F)));
                  Buffer.add_char buf
                    (Char.of_int_exn (0x80 lor (code land 0x3F))))
            | _ ->
                raise
                  (Js_throw.Js_throw
                     (thrower.throw_type_error "JSON.parse: bad escape")))
          else Buffer.add_char buf c
        done;
        Buffer.contents buf
      in
      let rec parse_value () =
        skip_ws ();
        match peek () with
        | Some '"' -> Value.String (Js_string.of_string (consume_string ()))
        | Some '{' -> parse_object ()
        | Some '[' -> parse_array ()
        | Some 't' ->
            if
              !pos + 4 <= len
              && String.equal (String.sub text ~pos:!pos ~len:4) "true"
            then (
              pos := !pos + 4;
              Value.js_true)
            else
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error "JSON.parse: unexpected token"))
        | Some 'f' ->
            if
              !pos + 5 <= len
              && String.equal (String.sub text ~pos:!pos ~len:5) "false"
            then (
              pos := !pos + 5;
              Value.js_false)
            else
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error "JSON.parse: unexpected token"))
        | Some 'n' ->
            if
              !pos + 4 <= len
              && String.equal (String.sub text ~pos:!pos ~len:4) "null"
            then (
              pos := !pos + 4;
              Value.Null)
            else
              raise
                (Js_throw.Js_throw
                   (thrower.throw_type_error "JSON.parse: unexpected token"))
        | Some c when Char.equal c '-' || Char.is_digit c -> parse_number ()
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "JSON.parse: unexpected token"))
      and parse_number () =
        skip_ws ();
        let start = !pos in
        if !pos < len && Char.equal (String.get text !pos) '-' then Int.incr pos;
        while !pos < len && Char.is_digit (String.get text !pos) do
          Int.incr pos
        done;
        if !pos < len && Char.equal (String.get text !pos) '.' then (
          Int.incr pos;
          while !pos < len && Char.is_digit (String.get text !pos) do
            Int.incr pos
          done);
        if
          !pos < len
          && (Char.equal (String.get text !pos) 'e'
             || Char.equal (String.get text !pos) 'E')
        then (
          Int.incr pos;
          if
            !pos < len
            && (Char.equal (String.get text !pos) '+'
               || Char.equal (String.get text !pos) '-')
          then Int.incr pos;
          while !pos < len && Char.is_digit (String.get text !pos) do
            Int.incr pos
          done);
        let num_str = String.sub text ~pos:start ~len:(!pos - start) in
        match Float.of_string_opt num_str with
        | Some f -> Value.number f
        | None ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error "JSON.parse: invalid number"))
      and parse_object () =
        consume '{';
        let obj = Js_object.create () in
        skip_ws ();
        if !pos < len && Char.equal (String.get text !pos) '}' then (
          Int.incr pos;
          Value.Object obj)
        else
          let done_ = ref false in
          while not !done_ do
            let key = consume_string () in
            consume ':';
            let value = parse_value () in
            Js_object.set_property obj key value;
            skip_ws ();
            if !pos < len && Char.equal (String.get text !pos) ',' then
              Int.incr pos
            else done_ := true
          done;
          consume '}';
          Value.Object obj
      and parse_array () =
        consume '[';
        let elts = ref [] in
        skip_ws ();
        if !pos < len && Char.equal (String.get text !pos) ']' then (
          Int.incr pos;
          Value.Object (Js_object.create_array [||]))
        else
          let done_ = ref false in
          while not !done_ do
            let v = parse_value () in
            elts := v :: !elts;
            skip_ws ();
            if !pos < len && Char.equal (String.get text !pos) ',' then
              Int.incr pos
            else done_ := true
          done;
          consume ']';
          Value.Object (Js_object.create_array (Array.of_list (List.rev !elts)))
      in
      parse_value ());

  (* JSON.stringify(value [, replacer [, space]]) — ES2024 25.5.2
     Simplified: no replacer, basic space support *)
  add "stringify" 3 (fun _this args ->
      let value =
        match args with
        | [| v; _; _ |] | [| v; _ |] | [| v |] -> v
        | _ -> Value.Undefined
      in
      let indent =
        match args with
        | [| _; _; Int n |] -> String.make (Int.min 10 (Int.max 0 n)) ' '
        | [| _; _; String s |] ->
            let s = Js_string.to_string s in
            if String.length s > 10 then String.sub s ~pos:0 ~len:10 else s
        | _ -> ""
      in
      let has_indent = not (String.is_empty indent) in
      let rec stringify_value v depth =
        match v with
        | Value.Undefined -> None (* Undefined is omitted from objects *)
        | Value.Null -> Some "null"
        | Value.Boolean true -> Some "true"
        | Value.Boolean false -> Some "false"
        | Value.Int i -> Some (Int.to_string i)
        | Value.Float f ->
            if Float.is_nan f || Float.is_inf f then Some "null"
            else Some (Value.to_string v)
        | Value.String s -> Some (stringify_string (Js_string.to_string s))
        | Value.Object obj -> (
            (* Check for toJSON method *)
            let to_json = Js_object.get_property obj "toJSON" in
            match to_json with
            | Object fn_obj when Value.is_callable (Value.Object fn_obj) -> (
                match fn_obj.internal with
                | Function { fn_native = Some { nf_callback; _ }; _ } ->
                    stringify_value (nf_callback v [||]) depth
                | _ -> stringify_object_or_array obj depth)
            | _ -> stringify_object_or_array obj depth)
        | _ -> None (* Symbol, BigInt → undefined *)
      and stringify_string s =
        let buf = Buffer.create (String.length s + 2) in
        Buffer.add_char buf '"';
        String.iter s ~f:(fun c ->
            match c with
            | '"' -> Buffer.add_string buf "\\\""
            | '\\' -> Buffer.add_string buf "\\\\"
            | '\n' -> Buffer.add_string buf "\\n"
            | '\r' -> Buffer.add_string buf "\\r"
            | '\t' -> Buffer.add_string buf "\\t"
            | c when Char.to_int c < 0x20 ->
                Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.to_int c))
            | c -> Buffer.add_char buf c);
        Buffer.add_char buf '"';
        Buffer.contents buf
      and stringify_object_or_array obj depth =
        match obj.internal with
        | Array _ ->
            let len = Js_object.array_length obj in
            if len = 0 then Some "[]"
            else
              let buf = Buffer.create 64 in
              Buffer.add_char buf '[';
              let new_depth = depth + 1 in
              for i = 0 to len - 1 do
                if i > 0 then Buffer.add_char buf ',';
                if has_indent then (
                  Buffer.add_char buf '\n';
                  for _ = 1 to new_depth do
                    Buffer.add_string buf indent
                  done);
                let el = Js_object.get_element obj i in
                match stringify_value el new_depth with
                | Some s -> Buffer.add_string buf s
                | None -> Buffer.add_string buf "null"
              done;
              if has_indent then (
                Buffer.add_char buf '\n';
                for _ = 1 to depth do
                  Buffer.add_string buf indent
                done);
              Buffer.add_char buf ']';
              Some (Buffer.contents buf)
        | _ ->
            let keys = Js_object.own_string_keys obj in
            if List.is_empty keys then Some "{}"
            else
              let buf = Buffer.create 64 in
              Buffer.add_char buf '{';
              let new_depth = depth + 1 in
              let first = ref true in
              List.iter keys ~f:(fun k ->
                  let v = Js_object.get_property obj k in
                  match stringify_value v new_depth with
                  | Some sv ->
                      if not !first then Buffer.add_char buf ',';
                      first := false;
                      if has_indent then (
                        Buffer.add_char buf '\n';
                        for _ = 1 to new_depth do
                          Buffer.add_string buf indent
                        done);
                      Buffer.add_string buf (stringify_string k);
                      Buffer.add_char buf ':';
                      if has_indent then Buffer.add_char buf ' ';
                      Buffer.add_string buf sv
                  | None -> ());
              if has_indent then (
                Buffer.add_char buf '\n';
                for _ = 1 to depth do
                  Buffer.add_string buf indent
                done);
              Buffer.add_char buf '}';
              Some (Buffer.contents buf)
      in
      match stringify_value value 0 with
      | Some s -> Value.String (Js_string.of_string s)
      | None -> Value.Undefined)
