(** RegExp.prototype methods — ES2024 22.2.6.

    Implements:
    - test(string) — 22.2.6.15
    - exec(string) — 22.2.6.2
    - toString() — 22.2.6.14
    - Symbol.match() — 22.2.6.8 (stub)
    - Symbol.replace() — 22.2.6.10 (stub)
    - Symbol.search() — 22.2.6.11 (stub)
    - Symbol.split() — 22.2.6.12 (stub) *)

open Engine_value
open Engine_regexp

(** Helper: extract regexp_data from this value *)
let get_regexp_data (thrower : Builtin_types.error_thrower) this =
  match this with
  | Value.Object obj -> (
      match obj.internal with
      | RegExp rd -> (obj, rd)
      | _ ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  "Method called on incompatible receiver")))
  | _ ->
      raise
        (Js_throw.Js_throw
           (thrower.throw_type_error "Method called on incompatible receiver"))

(** Run the regexp matcher, handling global/sticky lastIndex logic. Returns
    (match_result option, lastIndex_after). *)
let run_regexp_exec (rd : Value.regexp_data) (obj : Js_object.t)
    (input_str : string) : Regexp_matcher.match_result option =
  let compiled = Regexp_constructor.ensure_compiled rd in
  let input_cps = Regexp_constructor.get_input_codepoints rd ~input:input_str in
  let flags_str = rd.rx_flags in
  let is_global = String.contains flags_str 'g' in
  let is_sticky = String.contains flags_str 'y' in
  let last_index =
    if is_global || is_sticky then
      match Js_object.get_property obj "lastIndex" with
      | Value.Int n -> n
      | Value.Float f -> Float.to_int f
      | _ -> 0
    else 0
  in
  let result =
    Regexp_matcher.run_on_codepoints compiled ~input_cps ~start_index:last_index
  in
  (* Update lastIndex *)
  (if is_global || is_sticky then
     match result with
     | Some m -> (
         match m.captures.(0) with
         | Some c ->
             Js_object.set_property obj "lastIndex" (Value.Int c.cap_end)
         | None -> Js_object.set_property obj "lastIndex" (Value.Int 0))
     | None -> Js_object.set_property obj "lastIndex" (Value.Int 0));
  result

(** Initialize RegExp.prototype with methods *)
let initialize ~(thrower : Builtin_types.error_thrower) ~function_prototype
    ~array_prototype regexp_prototype =
  let add name len cb =
    Builtin_types.add_method ~function_prototype regexp_prototype name len cb
  in
  let fast_to_string = function
    | Value.String js -> Js_string.to_wtf8 js
    | Value.Object obj -> (
        match obj.internal with
        | StringWrapper js -> Js_string.to_wtf8 js
        | _ -> Value.to_string (Value.Object obj))
    | v -> Value.to_string v
  in
  (* RegExp.prototype.test(string) *)
  add "test" 1 (fun this args ->
      let regexp_obj, rd = get_regexp_data thrower this in
      let flags_str = rd.rx_flags in
      let is_global = String.contains flags_str 'g' in
      let is_sticky = String.contains flags_str 'y' in
      if is_global || is_sticky then
        let input_str =
          if Array.length args > 0 then fast_to_string args.(0) else ""
        in
        let result = run_regexp_exec rd regexp_obj input_str in
        Value.Boolean (Option.is_some result)
      else
        let input_str =
          if Array.length args > 0 then fast_to_string args.(0) else ""
        in
        match (rd.rx_last_test_input, rd.rx_last_test_result) with
        | Some cached_input, Some cached_result
          when String.equal cached_input input_str ->
            Value.Boolean cached_result
        | _ ->
            let rec find_cached = function
              | [] -> None
              | (cached_input, cached_result) :: rest ->
                  if String.equal cached_input input_str then Some cached_result
                  else find_cached rest
            in
            let trim6 entries =
              let rec take n acc = function
                | _ when n <= 0 -> List.rev acc
                | [] -> List.rev acc
                | x :: xs -> take (n - 1) (x :: acc) xs
              in
              take 6 [] entries
            in
            let result =
              match find_cached rd.rx_test_cache with
              | Some b -> b
              | None ->
                  let compiled = Regexp_constructor.ensure_compiled rd in
                  let input_cps =
                    Regexp_constructor.get_input_codepoints rd ~input:input_str
                  in
                  let b =
                    Regexp_matcher.run_has_match_on_codepoints compiled
                      ~input_cps ~start_index:0
                  in
                  rd.rx_test_cache <- trim6 ((input_str, b) :: rd.rx_test_cache);
                  b
            in
            rd.rx_last_test_input <- Some input_str;
            rd.rx_last_test_result <- Some result;
            Value.Boolean result);

  (* RegExp.prototype.exec(string) *)
  add "exec" 1 (fun this args ->
      let _obj, rd = get_regexp_data thrower this in
      let input_str =
        if Array.length args > 0 then fast_to_string args.(0) else ""
      in
      let obj =
        match this with Value.Object o -> o | _ -> Js_object.create ()
      in
      let result = run_regexp_exec rd obj input_str in
      match result with
      | None -> Value.Null
      | Some m ->
          (* Build result array *)
          let arr_obj =
            Js_object.create_with_proto (Value.Object array_prototype)
          in
          let num_groups = Array.length m.captures in
          arr_obj.internal <- Array { arr_length = num_groups };
          let elems = Array.create ~len:num_groups Value.Undefined in
          for i = 0 to num_groups - 1 do
            match m.captures.(i) with
            | Some cap ->
                let matched =
                  String.sub input_str ~pos:cap.cap_start
                    ~len:(cap.cap_end - cap.cap_start)
                in
                elems.(i) <- Value.String (Js_string.of_string matched)
            | None -> elems.(i) <- Value.Undefined
          done;
          arr_obj.elements <- Dense elems;
          (* Set index property *)
          (match m.captures.(0) with
          | Some cap ->
              Js_object.set_property arr_obj "index" (Value.Int cap.cap_start)
          | None -> ());
          (* Set input property *)
          Js_object.set_property arr_obj "input"
            (Value.String (Js_string.of_string input_str));
          (* Set groups property (named groups) *)
          let compiled = Regexp_constructor.ensure_compiled rd in
          if compiled.has_named_capture_groups then (
            let groups_obj = Js_object.create () in
            groups_obj.prototype <- Value.Null;
            Array.iteri compiled.capture_group_names ~f:(fun i name_opt ->
                match name_opt with
                | Some name ->
                    let group_idx = i + 1 in
                    if group_idx < num_groups then
                      Js_object.set_property groups_obj name elems.(group_idx)
                | None -> ());
            Js_object.set_property arr_obj "groups" (Value.Object groups_obj))
          else Js_object.set_property arr_obj "groups" Value.Undefined;
          Value.Object arr_obj);

  (* RegExp.prototype.toString() *)
  add "toString" 0 (fun this _args ->
      let _, rd = get_regexp_data thrower this in
      Value.String
        (Js_string.of_string (Printf.sprintf "/%s/%s" rd.rx_source rd.rx_flags)));

  (* RegExp.prototype[Symbol.match] — simplified *)
  (* For now we don't register Symbol.match, will do in later phase *)
  ()
