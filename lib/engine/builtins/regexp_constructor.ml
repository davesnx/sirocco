(** RegExp constructor — ES2024 22.2.3.

    new RegExp(pattern, flags) creates a RegExp object with internal
    [[RegExpMatcher]], [[OriginalSource]], and [[OriginalFlags]] slots. *)

open Engine_value
open Engine_regexp

(** Lazily compile a regexp_data if not already compiled. Returns the compiled
    regexp, using Obj.magic to break the circular dep. *)
let ensure_compiled (rd : Value.regexp_data) : Compiled_regexp.t =
  match rd.rx_compiled with
  | Some obj -> (Stdlib.Obj.obj obj : Compiled_regexp.t)
  | None ->
      let ast =
        Regexp_parser.parse ~pattern:rd.rx_source ~flags_str:rd.rx_flags
      in
      let compiled =
        Regexp_compiler.compile ast ~escaped_pattern_source:rd.rx_source
      in
      rd.rx_compiled <- Some (Stdlib.Obj.repr compiled);
      compiled

let get_input_codepoints (rd : Value.regexp_data) ~(input : string) : int array
    =
  match (rd.rx_last_input, rd.rx_last_input_cps) with
  | Some prev_input, Some cps when String.equal prev_input input -> cps
  | _ -> (
      match (rd.rx_last_input2, rd.rx_last_input_cps2) with
      | Some prev_input2, Some cps2 when String.equal prev_input2 input ->
          rd.rx_last_input2 <- rd.rx_last_input;
          rd.rx_last_input_cps2 <- rd.rx_last_input_cps;
          rd.rx_last_input <- Some prev_input2;
          rd.rx_last_input_cps <- Some cps2;
          cps2
      | _ ->
          let cps = Regexp_matcher.string_to_codepoints input in
          rd.rx_last_input2 <- rd.rx_last_input;
          rd.rx_last_input_cps2 <- rd.rx_last_input_cps;
          rd.rx_last_input <- Some input;
          rd.rx_last_input_cps <- Some cps;
          cps)

(** Create the RegExp constructor function.

    RegExp(pattern, flags):
    - If pattern is already a RegExp and flags is undefined, return pattern
    - Otherwise, convert pattern to string (or "" if undefined) and flags to
      string (or "" if undefined), create new RegExp object. *)
let create ~(thrower : Builtin_types.error_thrower) ~regexp_prototype
    ~function_prototype =
  Builtin_types.make_builtin_fn ~proto:function_prototype ~name:"RegExp"
    ~length:2 (fun _this args ->
      let pattern_arg =
        if Array.length args > 0 then args.(0) else Value.Undefined
      in
      let flags_arg =
        if Array.length args > 1 then args.(1) else Value.Undefined
      in
      (* Extract pattern and flags strings *)
      let pattern_str =
        match pattern_arg with
        | Value.Undefined -> ""
        | Value.String s -> Js_string.to_string s
        | Value.Object obj -> (
            match obj.internal with
            | RegExp rd -> rd.rx_source
            | _ -> Value.to_string pattern_arg)
        | _ -> Value.to_string pattern_arg
      in
      let flags_str =
        match flags_arg with
        | Value.Undefined -> (
            match pattern_arg with
            | Value.Object obj -> (
                match obj.internal with RegExp rd -> rd.rx_flags | _ -> "")
            | _ -> "")
        | Value.String s -> Js_string.to_string s
        | _ -> Value.to_string flags_arg
      in
      (* Validate by parsing *)
      (match Regexp_parser.parse ~pattern:pattern_str ~flags_str with
      | _ast -> ()
      | exception Regexp_parser.Parse_error e ->
          raise
            (Js_throw.Js_throw
               (thrower.throw_type_error
                  (Printf.sprintf "Invalid regular expression: /%s/%s: %s"
                     pattern_str flags_str e.message))));
      (* Create the RegExp object *)
      let obj = Js_object.create_with_proto (Value.Object regexp_prototype) in
      let rd : Value.regexp_data =
        {
          rx_source = pattern_str;
          rx_flags = flags_str;
          rx_compiled = None;
          rx_last_input = None;
          rx_last_input_cps = None;
          rx_last_input2 = None;
          rx_last_input_cps2 = None;
          rx_last_global_match_input = None;
          rx_last_global_match_values = None;
          rx_last_global_match_input2 = None;
          rx_last_global_match_values2 = None;
          rx_last_test_input = None;
          rx_last_test_result = None;
          rx_last_test_input2 = None;
          rx_last_test_result2 = None;
          rx_test_cache = [];
        }
      in
      obj.internal <- RegExp rd;
      (* Set source and flags properties *)
      Js_object.set_property_with_flags obj "source"
        (Value.String (Js_string.of_string pattern_str))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      Js_object.set_property_with_flags obj "flags"
        (Value.String (Js_string.of_string flags_str))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      (* Set flag accessors as data properties *)
      Js_object.set_property_with_flags obj "global"
        (Value.Boolean (String.contains flags_str 'g'))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      Js_object.set_property_with_flags obj "ignoreCase"
        (Value.Boolean (String.contains flags_str 'i'))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      Js_object.set_property_with_flags obj "multiline"
        (Value.Boolean (String.contains flags_str 'm'))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      Js_object.set_property_with_flags obj "dotAll"
        (Value.Boolean (String.contains flags_str 's'))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      Js_object.set_property_with_flags obj "unicode"
        (Value.Boolean (String.contains flags_str 'u'))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      Js_object.set_property_with_flags obj "sticky"
        (Value.Boolean (String.contains flags_str 'y'))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      Js_object.set_property_with_flags obj "hasIndices"
        (Value.Boolean (String.contains flags_str 'd'))
        (Property.make_flags ~writable:false ~enumerable:false
           ~configurable:true);
      (* Initialize lastIndex to 0 *)
      Js_object.set_property_with_flags obj "lastIndex" (Value.Int 0)
        (Property.make_flags ~writable:true ~enumerable:false
           ~configurable:false);
      Value.Object obj)
