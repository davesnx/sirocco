(** Number.prototype methods — ES2024 21.1.3 *)

open Engine_value

let initialize ~(thrower : Builtin_types.error_thrower) ~function_prototype
    (proto : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags proto name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  let get_number this =
    match this with
    | Value.Int i -> Float.of_int i
    | Value.Float f -> f
    | Value.Object obj -> (
        match obj.internal with
        | NumberWrapper f -> f
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_type_error
                    "Number.prototype method requires a Number")))
    | _ ->
        raise
          (Js_throw.Js_throw
             (thrower.throw_type_error
                "Number.prototype method requires a Number"))
  in

  (* Number.prototype.toFixed(fractionDigits) — ES2024 21.1.3.3 *)
  add "toFixed" 1 (fun this args ->
      let n = get_number this in
      let digits =
        match args with [| d |] -> Int.of_float (Value.to_number d) | _ -> 0
      in
      if digits < 0 || digits > 100 then
        raise
          (Js_throw.Js_throw
             (thrower.throw_range_error
                "toFixed() digits argument must be between 0 and 100"));
      Value.String (Js_string.of_string (Printf.sprintf "%.*f" digits n)));

  (* Number.prototype.toString([radix]) — ES2024 21.1.3.6 *)
  add "toString" 1 (fun this args ->
      let n = get_number this in
      let radix =
        match args with
        | [| Undefined |] | [||] -> 10
        | [| r |] -> Int.of_float (Value.to_number r)
        | _ -> 10
      in
      if radix < 2 || radix > 36 then
        raise
          (Js_throw.Js_throw
             (thrower.throw_range_error
                "toString() radix must be between 2 and 36"));
      if radix = 10 then
        Value.String (Js_string.of_string (Value.to_string (Value.Float n)))
      else
        (* Simple radix conversion for integers *)
        let i = Int.of_float n in
        if Float.equal (Float.of_int i) n && Float.is_finite n then (
          let digits = "0123456789abcdefghijklmnopqrstuvwxyz" in
          let neg = i < 0 in
          let v = ref (Int.abs i) in
          if !v = 0 then Value.String (Js_string.of_string "0")
          else
            let buf = Buffer.create 32 in
            while !v > 0 do
              Buffer.add_char buf (String.get digits (!v % radix));
              v := !v / radix
            done;
            let s = Buffer.contents buf in
            let reversed =
              String.init (String.length s) ~f:(fun i ->
                  String.get s (String.length s - 1 - i))
            in
            let result = if neg then "-" ^ reversed else reversed in
            Value.String (Js_string.of_string result))
        else
          (* For non-integer or special values, fall back to base 10 *)
          Value.String (Js_string.of_string (Value.to_string (Value.Float n))));

  (* Number.prototype.valueOf() — ES2024 21.1.3.7 *)
  add "valueOf" 0 (fun this _args ->
      let n = get_number this in
      Value.number n);

  (* Number.prototype.toPrecision(precision) *)
  add "toPrecision" 1 (fun this args ->
      let n = get_number this in
      match args with
      | [| Undefined |] | [||] ->
          Value.String (Js_string.of_string (Value.to_string (Value.Float n)))
      | [| p |] ->
          let precision = Int.of_float (Value.to_number p) in
          if precision < 1 || precision > 100 then
            raise
              (Js_throw.Js_throw
                 (thrower.throw_range_error
                    "toPrecision() argument must be between 1 and 100"));
          Value.String (Js_string.of_string (Printf.sprintf "%.*g" precision n))
      | _ ->
          Value.String (Js_string.of_string (Value.to_string (Value.Float n))))
