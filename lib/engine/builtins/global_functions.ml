(** Global functions — ES2024 19.2-19.4 *)

open Engine_value

(** parseInt(string, radix) — ES2024 19.2.5 *)
let parse_int args =
  let str =
    match args with
    | [| s; _ |] | [| s |] -> String.lstrip (Value.to_string s)
    | _ -> "undefined"
  in
  let radix =
    match args with
    | [| _; r |] ->
        let r = Int.of_float (Value.to_number r) in
        if r = 0 then 10 else r
    | _ -> 10
  in
  if radix < 2 || radix > 36 then Value.Float Float.nan
  else
    (* Strip leading sign *)
    let negative, str =
      if String.length str > 0 && Char.equal (String.get str 0) '-' then
        (true, String.sub str ~pos:1 ~len:(String.length str - 1))
      else if String.length str > 0 && Char.equal (String.get str 0) '+' then
        (false, String.sub str ~pos:1 ~len:(String.length str - 1))
      else (false, str)
    in
    (* Handle 0x prefix for hex *)
    let radix, str =
      if
        (radix = 16 || radix = 10)
        && String.length str >= 2
        && Char.equal (String.get str 0) '0'
        && (Char.equal (String.get str 1) 'x'
           || Char.equal (String.get str 1) 'X')
      then (16, String.sub str ~pos:2 ~len:(String.length str - 2))
      else if
        radix = 10
        && String.length str >= 2
        && Char.equal (String.get str 0) '0'
        && (Char.equal (String.get str 1) 'x'
           || Char.equal (String.get str 1) 'X')
      then (16, String.sub str ~pos:2 ~len:(String.length str - 2))
      else (radix, str)
    in
    let digit_value c =
      let code = Char.to_int c in
      if code >= Char.to_int '0' && code <= Char.to_int '9' then
        code - Char.to_int '0'
      else if code >= Char.to_int 'a' && code <= Char.to_int 'z' then
        code - Char.to_int 'a' + 10
      else if code >= Char.to_int 'A' && code <= Char.to_int 'Z' then
        code - Char.to_int 'A' + 10
      else -1
    in
    let result = ref 0.0 in
    let found_digit = ref false in
    let i = ref 0 in
    while !i < String.length str do
      let d = digit_value (String.get str !i) in
      if d >= 0 && d < radix then (
        result := (!result *. Float.of_int radix) +. Float.of_int d;
        found_digit := true;
        Int.incr i)
      else i := String.length str
      (* Stop on invalid digit *)
    done;
    if not !found_digit then Value.Float Float.nan
    else
      let r = if negative then Float.neg !result else !result in
      Value.number r

(** parseFloat(string) — ES2024 19.2.4 *)
let parse_float args =
  let str =
    match args with
    | [| s |] -> String.lstrip (Value.to_string s)
    | _ -> "undefined"
  in
  match Float.of_string_opt str with
  | Some f -> Value.number f
  | None -> (
      (* Try parsing as much as we can from the front *)
      let len = String.length str in
      if len = 0 then Value.Float Float.nan
      else
        let i = ref 0 in
        (* Allow leading sign *)
        if
          !i < len
          && (Char.equal (String.get str !i) '+'
             || Char.equal (String.get str !i) '-')
        then Int.incr i;
        let start = !i in
        (* Allow digits, one dot, and exponent *)
        let has_dot = ref false in
        while
          !i < len
          && (Char.is_digit (String.get str !i)
             || (Char.equal (String.get str !i) '.' && not !has_dot))
        do
          if Char.equal (String.get str !i) '.' then has_dot := true;
          Int.incr i
        done;
        (* Exponent *)
        if
          !i < len
          && (Char.equal (String.get str !i) 'e'
             || Char.equal (String.get str !i) 'E')
        then (
          Int.incr i;
          if
            !i < len
            && (Char.equal (String.get str !i) '+'
               || Char.equal (String.get str !i) '-')
          then Int.incr i;
          while !i < len && Char.is_digit (String.get str !i) do
            Int.incr i
          done);
        if !i = start && (start = 0 || start = 1) then Value.Float Float.nan
        else
          let num_str = String.sub str ~pos:0 ~len:!i in
          match Float.of_string_opt num_str with
          | Some f -> Value.number f
          | None -> Value.Float Float.nan)

(** Register global functions on the global object. *)
let register ~(thrower : Builtin_types.error_thrower) ~function_prototype
    (global : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags global name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* parseInt *)
  add "parseInt" 2 (fun _this args -> parse_int args);

  (* parseFloat *)
  add "parseFloat" 1 (fun _this args -> parse_float args);

  (* isNaN(number) — ES2024 19.2.3 *)
  add "isNaN" 1 (fun _this args ->
      match args with
      | [| v |] -> Value.Boolean (Float.is_nan (Value.to_number v))
      | _ -> Value.js_true);

  (* isFinite(number) — ES2024 19.2.2 *)
  add "isFinite" 1 (fun _this args ->
      match args with
      | [| v |] -> Value.Boolean (Float.is_finite (Value.to_number v))
      | _ -> Value.js_false);

  (* eval — stub *)
  add "eval" 1 (fun _this _args ->
      raise
        (Js_throw.Js_throw (thrower.throw_type_error "eval() is not supported")));

  (* undefined, NaN, Infinity *)
  Js_object.set_property_with_flags global "undefined" Value.Undefined
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:false);
  Js_object.set_property_with_flags global "NaN" (Value.Float Float.nan)
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:false);
  Js_object.set_property_with_flags global "Infinity"
    (Value.Float Float.infinity)
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:false)
