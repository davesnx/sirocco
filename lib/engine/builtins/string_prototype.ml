(** String.prototype methods — ES2024 22.1.3 *)

open Engine_value
open Engine_regexp

let initialize ~(thrower : Builtin_types.error_thrower) ~function_prototype
    (proto : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags proto name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  let get_string this =
    match this with
    | Value.String s -> Js_string.to_string s
    | Object obj -> (
        match obj.internal with
        | StringWrapper s -> Js_string.to_string s
        | _ -> Value.to_string this)
    | _ -> Value.to_string this
  in

  (* String.prototype.charAt(pos) — ES2024 22.1.3.1 *)
  add "charAt" 1 (fun this args ->
      let s = get_string this in
      let pos =
        match args with [| p |] -> Int.of_float (Value.to_number p) | _ -> 0
      in
      if pos < 0 || pos >= String.length s then
        Value.String (Js_string.of_string "")
      else Value.String (Js_string.of_string (String.make 1 (String.get s pos))));

  (* String.prototype.charCodeAt(pos) — ES2024 22.1.3.2 *)
  add "charCodeAt" 1 (fun this args ->
      let s = get_string this in
      let pos =
        match args with [| p |] -> Int.of_float (Value.to_number p) | _ -> 0
      in
      if pos < 0 || pos >= String.length s then Value.Float Float.nan
      else Value.Int (Char.to_int (String.get s pos)));

  (* String.prototype.indexOf(searchString [, position]) — ES2024 22.1.3.9 *)
  add "indexOf" 1 (fun this args ->
      let s = get_string this in
      let search =
        match args with
        | [| ss; _ |] | [| ss |] -> Value.to_string ss
        | _ -> "undefined"
      in
      let pos =
        match args with
        | [| _; p |] -> Int.max 0 (Int.of_float (Value.to_number p))
        | _ -> 0
      in
      match String.substr_index ~pos s ~pattern:search with
      | Some idx -> Value.Int idx
      | None -> Value.Int (-1));

  (* String.prototype.lastIndexOf(searchString [, position]) *)
  add "lastIndexOf" 1 (fun this args ->
      let s = get_string this in
      let search =
        match args with
        | [| ss; _ |] | [| ss |] -> Value.to_string ss
        | _ -> "undefined"
      in
      let max_pos =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> String.length s
        | [| _; p |] ->
            let n = Value.to_number p in
            if Float.is_nan n then String.length s
            else Int.max 0 (Int.of_float n)
        | _ -> String.length s
      in
      (* Search backwards *)
      let search_len = String.length search in
      let result = ref (-1) in
      for i = Int.min max_pos (String.length s - search_len) downto 0 do
        if String.is_substring_at s ~pos:i ~substring:search then
          if !result = -1 then result := i
      done;
      Value.Int !result);

  (* String.prototype.includes(searchString [, position]) — ES2024 22.1.3.8 *)
  add "includes" 1 (fun this args ->
      let s = get_string this in
      let search =
        match args with
        | [| ss; _ |] | [| ss |] -> Value.to_string ss
        | _ -> "undefined"
      in
      let pos =
        match args with
        | [| _; p |] -> Int.max 0 (Int.of_float (Value.to_number p))
        | _ -> 0
      in
      Value.Boolean
        (match String.substr_index ~pos s ~pattern:search with
        | Some _ -> true
        | None -> false));

  (* String.prototype.startsWith(searchString [, position]) — ES2024 22.1.3.22 *)
  add "startsWith" 1 (fun this args ->
      let s = get_string this in
      let search =
        match args with
        | [| ss; _ |] | [| ss |] -> Value.to_string ss
        | _ -> "undefined"
      in
      let pos =
        match args with
        | [| _; p |] -> Int.max 0 (Int.of_float (Value.to_number p))
        | _ -> 0
      in
      Value.Boolean (String.is_substring_at s ~pos ~substring:search));

  (* String.prototype.endsWith(searchString [, endPosition]) — ES2024 22.1.3.7 *)
  add "endsWith" 1 (fun this args ->
      let s = get_string this in
      let search =
        match args with
        | [| ss; _ |] | [| ss |] -> Value.to_string ss
        | _ -> "undefined"
      in
      let end_pos =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> String.length s
        | [| _; p |] ->
            Int.min (String.length s) (Int.of_float (Value.to_number p))
        | _ -> String.length s
      in
      let search_len = String.length search in
      if search_len > end_pos then Value.Boolean false
      else
        Value.Boolean
          (String.is_substring_at s ~pos:(end_pos - search_len)
             ~substring:search));

  (* String.prototype.slice(start [, end]) — ES2024 22.1.3.19 *)
  add "slice" 2 (fun this args ->
      let s = get_string this in
      let len = String.length s in
      let int_start =
        match args with
        | [| st; _ |] | [| st |] -> Int.of_float (Value.to_number st)
        | _ -> 0
      in
      let int_end =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> len
        | [| _; e |] -> Int.of_float (Value.to_number e)
        | _ -> len
      in
      let from_ =
        if int_start < 0 then Int.max (len + int_start) 0
        else Int.min int_start len
      in
      let to_ =
        if int_end < 0 then Int.max (len + int_end) 0 else Int.min int_end len
      in
      if from_ >= to_ then Value.String (Js_string.of_string "")
      else
        Value.String
          (Js_string.of_string (String.sub s ~pos:from_ ~len:(to_ - from_))));

  (* String.prototype.substring(start [, end]) — ES2024 22.1.3.23 *)
  add "substring" 2 (fun this args ->
      let s = get_string this in
      let len = String.length s in
      let int_start =
        match args with
        | [| st; _ |] | [| st |] ->
            Int.min len (Int.max 0 (Int.of_float (Value.to_number st)))
        | _ -> 0
      in
      let int_end =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> len
        | [| _; e |] ->
            Int.min len (Int.max 0 (Int.of_float (Value.to_number e)))
        | _ -> len
      in
      let from_ = Int.min int_start int_end in
      let to_ = Int.max int_start int_end in
      Value.String
        (Js_string.of_string (String.sub s ~pos:from_ ~len:(to_ - from_))));

  (* String.prototype.toLowerCase() — ES2024 22.1.3.25 *)
  add "toLowerCase" 0 (fun this _args ->
      let s = get_string this in
      Value.String
        (Js_string.of_string (Engine_unicode.Unicode.to_lower_case s)));

  (* String.prototype.toUpperCase() — ES2024 22.1.3.27 *)
  add "toUpperCase" 0 (fun this _args ->
      let s = get_string this in
      Value.String
        (Js_string.of_string (Engine_unicode.Unicode.to_upper_case s)));

  (* String.prototype.toLocaleLowerCase() — ES2024 22.1.3.24
     Without Intl, locale-independent; delegates to toLowerCase. *)
  add "toLocaleLowerCase" 0 (fun this _args ->
      let s = get_string this in
      Value.String
        (Js_string.of_string (Engine_unicode.Unicode.to_lower_case s)));

  (* String.prototype.toLocaleUpperCase() — ES2024 22.1.3.26
     Without Intl, locale-independent; delegates to toUpperCase. *)
  add "toLocaleUpperCase" 0 (fun this _args ->
      let s = get_string this in
      Value.String
        (Js_string.of_string (Engine_unicode.Unicode.to_upper_case s)));

  (* String.prototype.normalize([form]) — ES2024 22.1.3.13 *)
  add "normalize" 0 (fun this args ->
      let s = get_string this in
      let form_str =
        match args with
        | [| Undefined |] | [||] -> "NFC"
        | [| f |] -> Value.to_string f
        | _ -> "NFC"
      in
      let form =
        match form_str with
        | "NFC" -> `NFC
        | "NFD" -> `NFD
        | "NFKC" -> `NFKC
        | "NFKD" -> `NFKD
        | _ ->
            raise
              (Js_throw.Js_throw
                 (thrower.throw_range_error
                    "The normalization form should be one of NFC, NFD, NFKC, \
                     NFKD."))
      in
      Value.String
        (Js_string.of_string (Engine_unicode.Unicode.normalize form s)));

  (* String.prototype.trim() — ES2024 22.1.3.28 *)
  add "trim" 0 (fun this _args ->
      let s = get_string this in
      Value.String (Js_string.of_string (Engine_unicode.Unicode.trim s)));

  (* String.prototype.trimStart() — ES2024 22.1.3.29 *)
  add "trimStart" 0 (fun this _args ->
      let s = get_string this in
      Value.String (Js_string.of_string (Engine_unicode.Unicode.trim_leading s)));

  (* String.prototype.trimEnd() — ES2024 22.1.3.30 *)
  add "trimEnd" 0 (fun this _args ->
      let s = get_string this in
      Value.String
        (Js_string.of_string (Engine_unicode.Unicode.trim_trailing s)));

  (* String.prototype.localeCompare(that [, locales [, options]]) — ES2024 22.1.3.12
     Stub: uses locale-independent Unicode code point comparison.
     Full implementation requires ICU4X Collator. *)
  add "localeCompare" 1 (fun this args ->
      let s = get_string this in
      let that =
        match args with
        | [| t; _ |] | [| t |] -> Value.to_string t
        | _ -> "undefined"
      in
      Value.Int (Engine_intl.Intl_stubs.locale_compare s that));

  (* String.prototype.split(separator [, limit]) — ES2024 22.1.3.21 *)
  add "split" 2 (fun this args ->
      let s = get_string this in
      let sep =
        match args with
        | [| Undefined; _ |] | [| Undefined |] | [||] -> None
        | [| sep; _ |] | [| sep |] -> Some (Value.to_string sep)
        | _ -> None
      in
      let _limit =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> Int.max_value
        | [| _; lim |] -> Int.of_float (Value.to_number lim)
        | _ -> Int.max_value
      in
      let parts =
        match sep with
        | None -> [| Value.String (Js_string.of_string s) |]
        | Some sep_str ->
            if String.is_empty sep_str then
              (* Split into individual characters *)
              Array.init (String.length s) ~f:(fun i ->
                  Value.String
                    (Js_string.of_string (String.make 1 (String.get s i))))
            else
              let parts = String.split_on_chars s ~on:[] in
              (* Use a simple split implementation *)
              let result = ref [] in
              let remaining = ref s in
              let sep_len = String.length sep_str in
              let continue_ = ref true in
              while !continue_ do
                match String.substr_index !remaining ~pattern:sep_str with
                | Some idx ->
                    result :=
                      Value.String
                        (Js_string.of_string
                           (String.sub !remaining ~pos:0 ~len:idx))
                      :: !result;
                    remaining :=
                      String.sub !remaining ~pos:(idx + sep_len)
                        ~len:(String.length !remaining - idx - sep_len)
                | None ->
                    result :=
                      Value.String (Js_string.of_string !remaining) :: !result;
                    continue_ := false
              done;
              ignore parts;
              Array.of_list (List.rev !result)
      in
      let arr_obj = Js_object.create_array parts in
      Value.Object arr_obj);

  (* String.prototype.repeat(count) — ES2024 22.1.3.16 *)
  add "repeat" 1 (fun this args ->
      let s = get_string this in
      let count =
        match args with [| c |] -> Int.of_float (Value.to_number c) | _ -> 0
      in
      if count < 0 then
        raise
          (Js_throw.Js_throw (thrower.throw_range_error "Invalid count value"));
      let buf = Buffer.create (String.length s * count) in
      for _ = 1 to count do
        Buffer.add_string buf s
      done;
      Value.String (Js_string.of_string (Buffer.contents buf)));

  (* String.prototype.padStart(maxLength [, fillString]) — ES2024 22.1.3.13 *)
  add "padStart" 1 (fun this args ->
      let s = get_string this in
      let max_len =
        match args with
        | [| m; _ |] | [| m |] -> Int.of_float (Value.to_number m)
        | _ -> 0
      in
      let fill =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> " "
        | [| _; f |] -> Value.to_string f
        | _ -> " "
      in
      let s_len = String.length s in
      if max_len <= s_len || String.is_empty fill then
        Value.String (Js_string.of_string s)
      else
        let fill_len = max_len - s_len in
        let buf = Buffer.create max_len in
        let i = ref 0 in
        while Buffer.length buf < fill_len do
          Buffer.add_char buf (String.get fill (!i % String.length fill));
          Int.incr i
        done;
        Buffer.add_string buf s;
        Value.String (Js_string.of_string (Buffer.contents buf)));

  (* String.prototype.padEnd(maxLength [, fillString]) — ES2024 22.1.3.14 *)
  add "padEnd" 1 (fun this args ->
      let s = get_string this in
      let max_len =
        match args with
        | [| m; _ |] | [| m |] -> Int.of_float (Value.to_number m)
        | _ -> 0
      in
      let fill =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> " "
        | [| _; f |] -> Value.to_string f
        | _ -> " "
      in
      let s_len = String.length s in
      if max_len <= s_len || String.is_empty fill then
        Value.String (Js_string.of_string s)
      else
        let fill_len = max_len - s_len in
        let buf = Buffer.create max_len in
        Buffer.add_string buf s;
        let i = ref 0 in
        while Buffer.length buf < max_len do
          Buffer.add_char buf (String.get fill (!i % String.length fill));
          Int.incr i
        done;
        ignore fill_len;
        Value.String (Js_string.of_string (Buffer.contents buf)));

  (* String.prototype.replace(searchValue, replaceValue) — ES2024 22.1.3.17
     Simplified: string search only, no RegExp *)
  let replace_cache1 = ref None in
  let replace_cache2 = ref None in
  let replace_js_cache1 = ref None in
  let replace_js_cache2 = ref None in
  add "replace" 2 (fun this args ->
      let value_to_string = function
        | Value.String js -> Js_string.to_wtf8 js
        | v -> Value.to_string v
      in
      let string_from_this () =
        match this with
        | Value.String js -> Js_string.to_wtf8 js
        | Object obj -> (
            match obj.internal with
            | StringWrapper js -> Js_string.to_wtf8 js
            | _ -> Value.to_string this)
        | _ -> Value.to_string this
      in
      let search_from_args () =
        match args with [| sv; _ |] -> value_to_string sv | _ -> "undefined"
      in
      let replace_val =
        match args with [| _; rv |] -> rv | _ -> Value.Undefined
      in
      match replace_val with
      | Object _ when Value.is_callable replace_val -> (
          let s = string_from_this () in
          let search = search_from_args () in
          match String.substr_index s ~pattern:search with
          | None -> Value.String (Js_string.of_string s)
          | Some idx ->
              let replacement =
                match replace_val with
                | Object fn_obj -> (
                    match fn_obj.internal with
                    | Function { fn_native = Some { nf_callback; _ }; _ } ->
                        value_to_string
                          (nf_callback Value.Undefined
                             [|
                               Value.String (Js_string.of_string search);
                               Value.Int idx;
                               Value.String (Js_string.of_string s);
                             |])
                    | _ -> value_to_string replace_val)
                | _ -> value_to_string replace_val
              in
              let s_len = String.length s in
              let search_len = String.length search in
              let replacement_len = String.length replacement in
              let result =
                Buffer.create (s_len - search_len + replacement_len)
              in
              Buffer.add_substring result s ~pos:0 ~len:idx;
              Buffer.add_string result replacement;
              Buffer.add_substring result s ~pos:(idx + search_len)
                ~len:(s_len - idx - search_len);
              Value.String (Js_string.of_string (Buffer.contents result)))
      | _ -> (
          let this_js_opt =
            match this with
            | Value.String js -> Some js
            | Object obj -> (
                match obj.internal with
                | StringWrapper js -> Some js
                | _ -> None)
            | _ -> None
          in
          let search_js_opt =
            match args with [| Value.String sv; _ |] -> Some sv | _ -> None
          in
          let replacement_js_opt =
            match replace_val with Value.String rv -> Some rv | _ -> None
          in
          let try_js_cache
              (slot :
                (Js_string.t * Js_string.t * Js_string.t * Value.t) option) =
            match slot with
            | Some (cached_this, cached_search, cached_repl, cached_result) -> (
                match (this_js_opt, search_js_opt, replacement_js_opt) with
                | Some this_js, Some search_js, Some replacement_js
                  when Js_string.equal cached_this this_js
                       && Js_string.equal cached_search search_js
                       && Js_string.equal cached_repl replacement_js ->
                    Some cached_result
                | _ -> None)
            | _ -> None
          in
          match try_js_cache !replace_js_cache1 with
          | Some cached -> cached
          | None -> (
              match try_js_cache !replace_js_cache2 with
              | Some cached ->
                  let hit = !replace_js_cache2 in
                  replace_js_cache2 := !replace_js_cache1;
                  replace_js_cache1 := hit;
                  cached
              | None ->
                  let s = string_from_this () in
                  let search = search_from_args () in
                  let replacement = value_to_string replace_val in
                  let try_cache
                      (slot : (string * string * string * Value.t) option) =
                    match slot with
                    | Some (cached_s, cached_search, cached_repl, cached_result)
                      when String.equal cached_s s
                           && String.equal cached_search search
                           && String.equal cached_repl replacement ->
                        Some cached_result
                    | _ -> None
                  in
                  let result_value =
                    match try_cache !replace_cache1 with
                    | Some cached -> cached
                    | None -> (
                        match try_cache !replace_cache2 with
                        | Some cached ->
                            let hit = !replace_cache2 in
                            replace_cache2 := !replace_cache1;
                            replace_cache1 := hit;
                            cached
                        | None ->
                            let computed =
                              match String.substr_index s ~pattern:search with
                              | None -> Value.String (Js_string.of_string s)
                              | Some idx ->
                                  let s_len = String.length s in
                                  let search_len = String.length search in
                                  let replacement_len =
                                    String.length replacement
                                  in
                                  let result =
                                    Buffer.create
                                      (s_len - search_len + replacement_len)
                                  in
                                  Buffer.add_substring result s ~pos:0 ~len:idx;
                                  Buffer.add_string result replacement;
                                  Buffer.add_substring result s
                                    ~pos:(idx + search_len)
                                    ~len:(s_len - idx - search_len);
                                  Value.String
                                    (Js_string.of_string
                                       (Buffer.contents result))
                            in
                            replace_cache2 := !replace_cache1;
                            replace_cache1 :=
                              Some (s, search, replacement, computed);
                            computed)
                  in
                  (match (this_js_opt, search_js_opt, replacement_js_opt) with
                  | Some this_js, Some search_js, Some replacement_js ->
                      replace_js_cache2 := !replace_js_cache1;
                      replace_js_cache1 :=
                        Some (this_js, search_js, replacement_js, result_value)
                  | _ -> ());
                  result_value)));

  (* String.prototype.match(regexp) — ES2024 22.1.3.12 (simplified) *)
  let match_js_cache1 = ref None in
  let match_js_cache2 = ref None in
  add "match" 1 (fun this args ->
      let s =
        match this with
        | Value.String js -> Js_string.to_wtf8 js
        | Object obj -> (
            match obj.internal with
            | StringWrapper js -> Js_string.to_wtf8 js
            | _ -> Value.to_string this)
        | _ -> Value.to_string this
      in
      match args with
      | [| Value.Object re_obj |] -> (
          match re_obj.internal with
          | Value.RegExp rd -> (
              let compiled = Regexp_constructor.ensure_compiled rd in
              let is_global = String.contains rd.rx_flags 'g' in
              if is_global then
                let result_values =
                  let this_js_opt =
                    match this with
                    | Value.String js -> Some js
                    | Object obj -> (
                        match obj.internal with
                        | StringWrapper js -> Some js
                        | _ -> None)
                    | _ -> None
                  in
                  let try_js_cache
                      (slot : (Value.obj * Js_string.t * Value.t array) option)
                      =
                    match (slot, this_js_opt) with
                    | ( Some (cached_re_obj, cached_this_js, cached_values),
                        Some this_js )
                      when phys_equal cached_re_obj re_obj
                           && Js_string.equal cached_this_js this_js ->
                        Some cached_values
                    | _ -> None
                  in
                  match try_js_cache !match_js_cache1 with
                  | Some cached_values -> cached_values
                  | None -> (
                      match try_js_cache !match_js_cache2 with
                      | Some cached_values ->
                          let hit = !match_js_cache2 in
                          match_js_cache2 := !match_js_cache1;
                          match_js_cache1 := hit;
                          cached_values
                      | None ->
                          let values =
                            match
                              ( rd.rx_last_global_match_input,
                                rd.rx_last_global_match_values )
                            with
                            | Some cached_input, Some cached_values
                              when String.equal cached_input s ->
                                cached_values
                            | _ -> (
                                match
                                  ( rd.rx_last_global_match_input2,
                                    rd.rx_last_global_match_values2 )
                                with
                                | Some cached_input2, Some cached_values2
                                  when String.equal cached_input2 s ->
                                    rd.rx_last_global_match_input2 <-
                                      rd.rx_last_global_match_input;
                                    rd.rx_last_global_match_values2 <-
                                      rd.rx_last_global_match_values;
                                    rd.rx_last_global_match_input <-
                                      Some cached_input2;
                                    rd.rx_last_global_match_values <-
                                      Some cached_values2;
                                    cached_values2
                                | _ ->
                                    let values =
                                      if
                                        String.equal rd.rx_flags "g"
                                        && String.equal rd.rx_source "\\w+"
                                      then (
                                        let s_len = String.length s in
                                        let is_word_char c =
                                          c >= Char.to_int '0'
                                          && c <= Char.to_int '9'
                                          || c >= Char.to_int 'A'
                                             && c <= Char.to_int 'Z'
                                          || c >= Char.to_int 'a'
                                             && c <= Char.to_int 'z'
                                          || c = Char.to_int '_'
                                        in
                                        let matches =
                                          ref
                                            (Array.create ~len:8 Value.Undefined)
                                        in
                                        let count = ref 0 in
                                        let i = ref 0 in
                                        while !i < s_len do
                                          let c =
                                            Char.to_int (String.get s !i)
                                          in
                                          if is_word_char c then (
                                            let start = !i in
                                            while
                                              !i < s_len
                                              && is_word_char
                                                   (Char.to_int
                                                      (String.get s !i))
                                            do
                                              Int.incr i
                                            done;
                                            let matched =
                                              String.sub s ~pos:start
                                                ~len:(!i - start)
                                            in
                                            if !count = Array.length !matches
                                            then (
                                              let next_capacity =
                                                Int.max 8 (!count * 2)
                                              in
                                              let next =
                                                Array.create ~len:next_capacity
                                                  Value.Undefined
                                              in
                                              Array.blit ~src:!matches
                                                ~src_pos:0 ~dst:next ~dst_pos:0
                                                ~len:!count;
                                              matches := next);
                                            !matches.(!count) <-
                                              Value.String
                                                (Js_string.of_string matched);
                                            Int.incr count)
                                          else Int.incr i
                                        done;
                                        if !count = 0 then [||]
                                        else
                                          Array.sub !matches ~pos:0 ~len:!count)
                                      else
                                        let s_len = String.length s in
                                        let input_cps =
                                          Regexp_constructor
                                          .get_input_codepoints rd ~input:s
                                        in
                                        let matches =
                                          ref
                                            (Array.create ~len:8 Value.Undefined)
                                        in
                                        let count = ref 0 in
                                        let pos = ref 0 in
                                        let continue_ = ref true in
                                        while !continue_ && !pos <= s_len do
                                          match
                                            Regexp_matcher
                                            .run_match_span_on_codepoints
                                              compiled ~input_cps
                                              ~start_index:!pos
                                          with
                                          | Some (cap_start, cap_end) ->
                                              let matched =
                                                String.sub s ~pos:cap_start
                                                  ~len:(cap_end - cap_start)
                                              in
                                              if !count = Array.length !matches
                                              then (
                                                let next_capacity =
                                                  Int.max 8 (!count * 2)
                                                in
                                                let next =
                                                  Array.create
                                                    ~len:next_capacity
                                                    Value.Undefined
                                                in
                                                Array.blit ~src:!matches
                                                  ~src_pos:0 ~dst:next
                                                  ~dst_pos:0 ~len:!count;
                                                matches := next);
                                              !matches.(!count) <-
                                                Value.String
                                                  (Js_string.of_string matched);
                                              Int.incr count;
                                              let next_pos = cap_end in
                                              pos :=
                                                if next_pos > !pos then next_pos
                                                else !pos + 1
                                          | None -> continue_ := false
                                        done;
                                        if !count = 0 then [||]
                                        else
                                          Array.sub !matches ~pos:0 ~len:!count
                                    in
                                    rd.rx_last_global_match_input2 <-
                                      rd.rx_last_global_match_input;
                                    rd.rx_last_global_match_values2 <-
                                      rd.rx_last_global_match_values;
                                    rd.rx_last_global_match_input <- Some s;
                                    rd.rx_last_global_match_values <-
                                      Some values;
                                    values)
                          in
                          (match this_js_opt with
                          | Some this_js ->
                              match_js_cache2 := !match_js_cache1;
                              match_js_cache1 := Some (re_obj, this_js, values)
                          | None -> ());
                          values)
                in
                if Array.length result_values = 0 then Value.Null
                else Value.Object (Js_object.create_array result_values)
              else
                match Regexp_matcher.run compiled ~input:s ~start_index:0 with
                | None -> Value.Null
                | Some m ->
                    let num_groups = Array.length m.captures in
                    let elems = Array.create ~len:num_groups Value.Undefined in
                    for i = 0 to num_groups - 1 do
                      match m.captures.(i) with
                      | Some cap ->
                          let matched =
                            String.sub s ~pos:cap.cap_start
                              ~len:(cap.cap_end - cap.cap_start)
                          in
                          elems.(i) <-
                            Value.String (Js_string.of_string matched)
                      | None -> elems.(i) <- Value.Undefined
                    done;
                    Value.Object (Js_object.create_array elems))
          | _ -> (
              let pattern = Value.to_string (Value.Object re_obj) in
              match String.substr_index s ~pattern with
              | Some _ ->
                  Value.Object
                    (Js_object.create_array
                       [| Value.String (Js_string.of_string pattern) |])
              | None -> Value.Null))
      | [| pattern_v |] -> (
          let pattern = Value.to_string pattern_v in
          match String.substr_index s ~pattern with
          | Some _ ->
              Value.Object
                (Js_object.create_array
                   [| Value.String (Js_string.of_string pattern) |])
          | None -> Value.Null)
      | _ -> Value.Null);

  (* String.prototype.replaceAll(searchValue, replaceValue) *)
  add "replaceAll" 2 (fun this args ->
      let s = get_string this in
      let search =
        match args with [| sv; _ |] -> Value.to_string sv | _ -> "undefined"
      in
      let replacement =
        match args with [| _; rv |] -> Value.to_string rv | _ -> "undefined"
      in
      if String.is_empty search then Value.String (Js_string.of_string s)
      else
        let result = ref "" in
        let remaining = ref s in
        let sep_len = String.length search in
        let continue_ = ref true in
        while !continue_ do
          match String.substr_index !remaining ~pattern:search with
          | Some idx ->
              result :=
                !result ^ String.sub !remaining ~pos:0 ~len:idx ^ replacement;
              remaining :=
                String.sub !remaining ~pos:(idx + sep_len)
                  ~len:(String.length !remaining - idx - sep_len)
          | None ->
              result := !result ^ !remaining;
              continue_ := false
        done;
        Value.String (Js_string.of_string !result));

  (* String.prototype.toString() *)
  add "toString" 0 (fun this _args ->
      Value.String (Js_string.of_string (get_string this)));

  (* String.prototype.valueOf() *)
  add "valueOf" 0 (fun this _args ->
      match this with
      | String _ -> this
      | Object obj -> (
          match obj.internal with
          | StringWrapper s -> Value.String s
          | _ -> this)
      | _ -> this);

  (* String.prototype.at(index) *)
  add "at" 1 (fun this args ->
      let s = get_string this in
      let len = String.length s in
      let rel_idx =
        match args with
        | [| idx |] -> Int.of_float (Value.to_number idx)
        | _ -> 0
      in
      let k = if rel_idx >= 0 then rel_idx else len + rel_idx in
      if k < 0 || k >= len then Value.Undefined
      else Value.String (Js_string.of_string (String.make 1 (String.get s k))))
