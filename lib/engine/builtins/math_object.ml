(** Math object — ES2024 21.3 *)

open Engine_value

let initialize ~function_prototype (math : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags math name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  (* Math constants *)
  let nef =
    Property.make_flags ~writable:false ~enumerable:false ~configurable:false
  in
  Js_object.set_property_with_flags math "E" (Value.Float (Float.exp 1.0)) nef;
  Js_object.set_property_with_flags math "LN10"
    (Value.Float (Float.log 10.0))
    nef;
  Js_object.set_property_with_flags math "LN2" (Value.Float (Float.log 2.0)) nef;
  Js_object.set_property_with_flags math "LOG10E"
    (Value.Float (Float.log10 (Float.exp 1.0)))
    nef;
  Js_object.set_property_with_flags math "LOG2E"
    (Value.Float (1.0 /. Float.log 2.0))
    nef;
  Js_object.set_property_with_flags math "PI" (Value.Float Float.pi) nef;
  Js_object.set_property_with_flags math "SQRT1_2"
    (Value.Float (1.0 /. Float.sqrt 2.0))
    nef;
  Js_object.set_property_with_flags math "SQRT2"
    (Value.Float (Float.sqrt 2.0))
    nef;

  (* @@toStringTag *)
  Js_object.set_by_key_with_flags math
    (Property.Key_symbol Symbol.to_string_tag)
    (Value.String (Js_string.of_string "Math"))
    (Property.make_flags ~writable:false ~enumerable:false ~configurable:true);

  let unary_float name f =
    add name 1 (fun _this args ->
        let x =
          match args with [| v |] -> Value.to_number v | _ -> Float.nan
        in
        Value.number (f x))
  in

  (* Math methods — unary *)
  unary_float "abs" Float.abs;
  unary_float "ceil" Float.round_up;
  unary_float "floor" Float.round_down;
  unary_float "round" (fun x ->
      (* ES2024: Math.round(-0.5) = -0, Math.round(0.5) = 1 *)
      if Float.is_nan x || Float.is_inf x then x
      else
        let n = Float.round_down x in
        if Float.(x -. n >= 0.5) then n +. 1.0 else n);
  unary_float "trunc" (fun x ->
      if Float.is_nan x || Float.is_inf x then x
      else if Float.(x >= 0.0) then Float.round_down x
      else Float.round_up x);
  unary_float "sqrt" Float.sqrt;
  unary_float "cbrt" (fun x -> x **. (1.0 /. 3.0));
  unary_float "sin" Float.sin;
  unary_float "cos" Float.cos;
  unary_float "tan" Float.tan;
  unary_float "asin" Float.asin;
  unary_float "acos" Float.acos;
  unary_float "atan" Float.atan;
  unary_float "sinh" Float.sinh;
  unary_float "cosh" Float.cosh;
  unary_float "tanh" Float.tanh;
  unary_float "asinh" Float.asinh;
  unary_float "acosh" Float.acosh;
  unary_float "atanh" Float.atanh;
  unary_float "exp" Float.exp;
  unary_float "expm1" Float.expm1;
  unary_float "log" Float.log;
  unary_float "log10" Float.log10;
  unary_float "log2" Float.log2;
  unary_float "log1p" Float.log1p;
  unary_float "sign" (fun x ->
      if Float.is_nan x then Float.nan
      else if Float.(x > 0.0) then 1.0
      else if Float.(x < 0.0) then -1.0
      else x (* preserves +0/-0 *));
  unary_float "fround" (fun x ->
      (* Convert to float32 and back *)
      Int32.float_of_bits (Int32.bits_of_float x));

  (* clz32 *)
  add "clz32" 1 (fun _this args ->
      let x = match args with [| v |] -> Value.to_number v | _ -> 0.0 in
      let n = Int32.of_float x in
      if Int32.equal n 0l then Value.Int 32
      else
        let count = ref 0 in
        let v = ref n in
        let continue_ = ref true in
        for bit = 31 downto 0 do
          if !continue_ then
            if Int32.equal (Int32.bit_and !v (Int32.shift_left 1l bit)) 0l then
              Int.incr count
            else continue_ := false
        done;
        Value.Int !count);

  (* Math.atan2(y, x) *)
  add "atan2" 2 (fun _this args ->
      let y =
        match args with [| y; _ |] -> Value.to_number y | _ -> Float.nan
      in
      let x =
        match args with [| _; x |] -> Value.to_number x | _ -> Float.nan
      in
      Value.number (Float.atan2 y x));

  (* Math.pow(base, exponent) *)
  add "pow" 2 (fun _this args ->
      let base =
        match args with [| b; _ |] -> Value.to_number b | _ -> Float.nan
      in
      let exp =
        match args with [| _; e |] -> Value.to_number e | _ -> Float.nan
      in
      Value.number (base **. exp));

  (* Math.hypot(...values) *)
  add "hypot" 2 (fun _this args ->
      if Array.length args = 0 then Value.Int 0
      else
        let sum =
          Array.fold args ~init:0.0 ~f:(fun acc v ->
              let x = Value.to_number v in
              acc +. (x *. x))
        in
        Value.number (Float.sqrt sum));

  (* Math.max(...values) *)
  add "max" 2 (fun _this args ->
      if Array.length args = 0 then Value.Float Float.neg_infinity
      else
        let result =
          Array.fold args ~init:Float.neg_infinity ~f:(fun acc v ->
              let x = Value.to_number v in
              if Float.is_nan x then Float.nan else Float.max acc x)
        in
        Value.number result);

  (* Math.min(...values) *)
  add "min" 2 (fun _this args ->
      if Array.length args = 0 then Value.Float Float.infinity
      else
        let result =
          Array.fold args ~init:Float.infinity ~f:(fun acc v ->
              let x = Value.to_number v in
              if Float.is_nan x then Float.nan else Float.min acc x)
        in
        Value.number result);

  (* Math.random() *)
  add "random" 0 (fun _this _args -> Value.Float (Random.float 1.0));

  (* Math.imul(a, b) *)
  add "imul" 2 (fun _this args ->
      let a = match args with [| a; _ |] -> Value.to_number a | _ -> 0.0 in
      let b = match args with [| _; b |] -> Value.to_number b | _ -> 0.0 in
      let a32 = Int32.of_float a in
      let b32 = Int32.of_float b in
      Value.Int (Int32.to_int_exn (Int32.( * ) a32 b32)))
