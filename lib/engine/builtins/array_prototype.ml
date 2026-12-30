(** Array.prototype methods — ES2024 23.1.3 *)

open Engine_value

(** Helper: call a JS function value with arguments. *)
let call_fn fn_val this_arg args =
  match fn_val with
  | Value.Object fn_obj -> (
      match fn_obj.internal with
      | Function { fn_native = Some { nf_callback; _ }; _ } ->
          nf_callback this_arg args
      | _ -> Value.Undefined)
  | _ -> Value.Undefined

let initialize ~(thrower : Builtin_types.error_thrower) ~function_prototype
    (proto : Js_object.t) =
  let add name length callback =
    let fn_obj = Js_object.create_function ~name ~length callback in
    fn_obj.prototype <- Value.Object function_prototype;
    Js_object.set_property_with_flags proto name (Value.Object fn_obj)
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true)
  in

  let get_array_obj this =
    match this with
    | Value.Object obj -> obj
    | _ ->
        raise
          (Js_throw.Js_throw
             (thrower.throw_type_error
                "Array.prototype method called on non-object"))
  in

  let get_length obj =
    match obj.Value.internal with
    | Array data -> data.arr_length
    | _ ->
        let v = Js_object.get_property obj "length" in
        Int.max 0 (Int.of_float (Value.to_number v))
  in

  (* Array.prototype.push(...items) — ES2024 23.1.3.22 *)
  add "push" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      Array.iteri args ~f:(fun i item ->
          Js_object.set_element obj (len + i) item);
      let new_len = len + Array.length args in
      Js_object.set_array_length obj new_len;
      Value.Int new_len);

  (* Array.prototype.pop() — ES2024 23.1.3.21 *)
  add "pop" 0 (fun this _args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      if len = 0 then (
        Js_object.set_array_length obj 0;
        Value.Undefined)
      else
        let last = Js_object.get_element obj (len - 1) in
        ignore (Js_object.delete_element obj (len - 1));
        Js_object.set_array_length obj (len - 1);
        last);

  (* Array.prototype.shift() — ES2024 23.1.3.27 *)
  add "shift" 0 (fun this _args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      if len = 0 then Value.Undefined
      else
        let first = Js_object.get_element obj 0 in
        for i = 1 to len - 1 do
          Js_object.set_element obj (i - 1) (Js_object.get_element obj i)
        done;
        ignore (Js_object.delete_element obj (len - 1));
        Js_object.set_array_length obj (len - 1);
        first);

  (* Array.prototype.unshift(...items) — ES2024 23.1.3.33 *)
  add "unshift" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let arg_count = Array.length args in
      (* Shift existing elements right *)
      for i = len - 1 downto 0 do
        Js_object.set_element obj (i + arg_count) (Js_object.get_element obj i)
      done;
      (* Insert new elements *)
      Array.iteri args ~f:(fun i v -> Js_object.set_element obj i v);
      let new_len = len + arg_count in
      Js_object.set_array_length obj new_len;
      Value.Int new_len);

  (* Array.prototype.join(separator) — ES2024 23.1.3.15 *)
  add "join" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let sep =
        match args with
        | [| Undefined |] | [||] -> ","
        | [| s |] -> Value.to_string s
        | _ -> ","
      in
      let buf = Buffer.create (len * 8) in
      for i = 0 to len - 1 do
        if i > 0 then Buffer.add_string buf sep;
        let el = Js_object.get_element obj i in
        match el with
        | Undefined | Null -> ()
        | _ -> Buffer.add_string buf (Value.to_string el)
      done;
      Value.String (Js_string.of_string (Buffer.contents buf)));

  (* Array.prototype.toString() — ES2024 23.1.3.32 *)
  add "toString" 0 (fun this _args ->
      let obj = get_array_obj this in
      (* Call join method *)
      let join_fn = Js_object.get_property obj "join" in
      call_fn join_fn this [||]);

  (* Array.prototype.indexOf(searchElement [, fromIndex]) — ES2024 23.1.3.14 *)
  add "indexOf" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let search =
        match args with [| s; _ |] | [| s |] -> s | _ -> Value.Undefined
      in
      let from_idx =
        match args with
        | [| _; Int i |] -> if i < 0 then Int.max 0 (len + i) else i
        | [| _; Float f |] ->
            let i = Int.of_float f in
            if i < 0 then Int.max 0 (len + i) else i
        | _ -> 0
      in
      let result = ref (-1) in
      let i = ref from_idx in
      while !i < len && !result = -1 do
        let el = Js_object.get_element obj !i in
        if Value.strict_equal el search then result := !i;
        Int.incr i
      done;
      Value.Int !result);

  (* Array.prototype.lastIndexOf(searchElement [, fromIndex]) *)
  add "lastIndexOf" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let search =
        match args with [| s; _ |] | [| s |] -> s | _ -> Value.Undefined
      in
      let from_idx =
        match args with
        | [| _; Int i |] -> if i < 0 then len + i else Int.min i (len - 1)
        | [| _; Float f |] ->
            let i = Int.of_float f in
            if i < 0 then len + i else Int.min i (len - 1)
        | _ -> len - 1
      in
      let result = ref (-1) in
      let i = ref from_idx in
      while !i >= 0 && !result = -1 do
        let el = Js_object.get_element obj !i in
        if Value.strict_equal el search then result := !i;
        Int.decr i
      done;
      Value.Int !result);

  (* Array.prototype.includes(searchElement [, fromIndex]) — ES2024 23.1.3.13 *)
  add "includes" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let search =
        match args with [| s; _ |] | [| s |] -> s | _ -> Value.Undefined
      in
      let from_idx =
        match args with
        | [| _; Int i |] -> if i < 0 then Int.max 0 (len + i) else i
        | _ -> 0
      in
      let found = ref false in
      let i = ref from_idx in
      while !i < len && not !found do
        let el = Js_object.get_element obj !i in
        if Value.same_value_zero el search then found := true;
        Int.incr i
      done;
      Value.Boolean !found);

  (* Array.prototype.slice(start, end) — ES2024 23.1.3.28 *)
  add "slice" 2 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let rel_start =
        match args with
        | [| s; _ |] | [| s |] -> Int.of_float (Value.to_number s)
        | _ -> 0
      in
      let rel_end =
        match args with
        | [| _; Undefined |] | [| _ |] | [||] -> len
        | [| _; e |] -> Int.of_float (Value.to_number e)
        | _ -> len
      in
      let k =
        if rel_start < 0 then Int.max (len + rel_start) 0
        else Int.min rel_start len
      in
      let final_ =
        if rel_end < 0 then Int.max (len + rel_end) 0 else Int.min rel_end len
      in
      let count = Int.max 0 (final_ - k) in
      let result =
        Array.init count ~f:(fun i -> Js_object.get_element obj (k + i))
      in
      let arr_obj = Js_object.create_array result in
      arr_obj.prototype <- Value.Object proto;
      Value.Object arr_obj);

  (* Array.prototype.concat(...items) — ES2024 23.1.3.1 *)
  add "concat" 1 (fun this args ->
      let result = ref [] in
      let add_element v = result := v :: !result in
      let spread_array v =
        match v with
        | Value.Object obj
          when match obj.internal with Array _ -> true | _ -> false ->
            let len = get_length obj in
            for i = 0 to len - 1 do
              add_element (Js_object.get_element obj i)
            done
        | _ -> add_element v
      in
      spread_array this;
      Array.iter args ~f:spread_array;
      let arr = Js_object.create_array (Array.of_list (List.rev !result)) in
      arr.prototype <-
        Value.Object (match proto.prototype with Object o -> o | _ -> proto);
      Value.Object arr);

  (* Array.prototype.forEach(callbackfn [, thisArg]) — ES2024 23.1.3.12 *)
  add "forEach" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      for i = 0 to len - 1 do
        let el = Js_object.get_element obj i in
        if not (Value.is_undefined el) then
          ignore (call_fn callback this_arg [| el; Value.Int i; this |])
      done;
      Value.Undefined);

  (* Array.prototype.map(callbackfn [, thisArg]) — ES2024 23.1.3.18 *)
  add "map" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      let result =
        Array.init len ~f:(fun i ->
            let el = Js_object.get_element obj i in
            call_fn callback this_arg [| el; Value.Int i; this |])
      in
      let arr_obj = Js_object.create_array result in
      arr_obj.prototype <- Value.Object proto;
      Value.Object arr_obj);

  (* Array.prototype.filter(callbackfn [, thisArg]) — ES2024 23.1.3.8 *)
  add "filter" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      let result = ref [] in
      for i = 0 to len - 1 do
        let el = Js_object.get_element obj i in
        let keep = call_fn callback this_arg [| el; Value.Int i; this |] in
        if Value.to_boolean keep then result := el :: !result
      done;
      let arr_obj = Js_object.create_array (Array.of_list (List.rev !result)) in
      arr_obj.prototype <- Value.Object proto;
      Value.Object arr_obj);

  (* Array.prototype.reduce(callbackfn [, initialValue]) — ES2024 23.1.3.23 *)
  add "reduce" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let has_initial = Array.length args >= 2 in
      let initial = if has_initial then args.(1) else Value.Undefined in
      if len = 0 && not has_initial then
        raise
          (Js_throw.Js_throw
             (thrower.throw_type_error
                "Reduce of empty array with no initial value"));
      let acc = ref initial in
      let start =
        if has_initial then 0
        else (
          acc := Js_object.get_element obj 0;
          1)
      in
      for i = start to len - 1 do
        let el = Js_object.get_element obj i in
        acc :=
          call_fn callback Value.Undefined [| !acc; el; Value.Int i; this |]
      done;
      !acc);

  (* Array.prototype.reduceRight(callbackfn [, initialValue]) *)
  add "reduceRight" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let has_initial = Array.length args >= 2 in
      let initial = if has_initial then args.(1) else Value.Undefined in
      if len = 0 && not has_initial then
        raise
          (Js_throw.Js_throw
             (thrower.throw_type_error
                "Reduce of empty array with no initial value"));
      let acc = ref initial in
      let start =
        if has_initial then len - 1
        else (
          acc := Js_object.get_element obj (len - 1);
          len - 2)
      in
      for i = start downto 0 do
        let el = Js_object.get_element obj i in
        acc :=
          call_fn callback Value.Undefined [| !acc; el; Value.Int i; this |]
      done;
      !acc);

  (* Array.prototype.find(predicate [, thisArg]) — ES2024 23.1.3.9 *)
  add "find" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let predicate =
        match args with [| p; _ |] | [| p |] -> p | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      let result = ref Value.Undefined in
      let i = ref 0 in
      while !i < len && Value.is_undefined !result do
        let el = Js_object.get_element obj !i in
        let test = call_fn predicate this_arg [| el; Value.Int !i; this |] in
        if Value.to_boolean test then result := el;
        Int.incr i
      done;
      !result);

  (* Array.prototype.findIndex(predicate [, thisArg]) — ES2024 23.1.3.10 *)
  add "findIndex" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let predicate =
        match args with [| p; _ |] | [| p |] -> p | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      let result = ref (-1) in
      let i = ref 0 in
      while !i < len && !result = -1 do
        let el = Js_object.get_element obj !i in
        let test = call_fn predicate this_arg [| el; Value.Int !i; this |] in
        if Value.to_boolean test then result := !i;
        Int.incr i
      done;
      Value.Int !result);

  (* Array.prototype.some(callbackfn [, thisArg]) — ES2024 23.1.3.29 *)
  add "some" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      let found = ref false in
      let i = ref 0 in
      while !i < len && not !found do
        let el = Js_object.get_element obj !i in
        if
          Value.to_boolean
            (call_fn callback this_arg [| el; Value.Int !i; this |])
        then found := true;
        Int.incr i
      done;
      Value.Boolean !found);

  (* Array.prototype.every(callbackfn [, thisArg]) — ES2024 23.1.3.6 *)
  add "every" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      let all_pass = ref true in
      let i = ref 0 in
      while !i < len && !all_pass do
        let el = Js_object.get_element obj !i in
        if
          not
            (Value.to_boolean
               (call_fn callback this_arg [| el; Value.Int !i; this |]))
        then all_pass := false;
        Int.incr i
      done;
      Value.Boolean !all_pass);

  (* Array.prototype.reverse() — ES2024 23.1.3.25 *)
  add "reverse" 0 (fun this _args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let half = len / 2 in
      for i = 0 to half - 1 do
        let j = len - 1 - i in
        let a = Js_object.get_element obj i in
        let b = Js_object.get_element obj j in
        Js_object.set_element obj i b;
        Js_object.set_element obj j a
      done;
      this);

  (* Array.prototype.sort(comparefn) — ES2024 23.1.3.30 *)
  add "sort" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let comparefn = match args with [| c |] -> Some c | _ -> None in
      (* Extract elements *)
      let elts = Array.init len ~f:(fun i -> Js_object.get_element obj i) in
      (* Stable sort *)
      let compare a b =
        match (a, b) with
        | Value.Undefined, Value.Undefined -> 0
        | Value.Undefined, _ -> 1
        | _, Value.Undefined -> -1
        | _ -> (
            match comparefn with
            | Some fn ->
                let r = call_fn fn Value.Undefined [| a; b |] in
                let n = Value.to_number r in
                if Float.is_nan n then 0
                else if Float.(n < 0.0) then -1
                else if Float.(n > 0.0) then 1
                else 0
            | None -> String.compare (Value.to_string a) (Value.to_string b))
      in
      (* Use OCaml's stable sort *)
      Array.sort elts ~compare;
      (* Put back *)
      Array.iteri elts ~f:(fun i v -> Js_object.set_element obj i v);
      this);

  (* Array.prototype.splice(start, deleteCount, ...items) — ES2024 23.1.3.31 *)
  add "splice" 2 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let rel_start =
        match args with
        | [| s; _; _ |] | [| s; _ |] | [| s |] ->
            Int.of_float (Value.to_number s)
        | _ -> 0
      in
      let actual_start =
        if rel_start < 0 then Int.max (len + rel_start) 0
        else Int.min rel_start len
      in
      let delete_count =
        match args with
        | [| _ |] -> len - actual_start
        | [| _; d; _ |] | [| _; d |] ->
            Int.max 0
              (Int.min (Int.of_float (Value.to_number d)) (len - actual_start))
        | _ -> 0
      in
      let insert_items =
        if Array.length args > 2 then
          Array.sub args ~pos:2 ~len:(Array.length args - 2)
        else [||]
      in
      (* Collect deleted elements *)
      let deleted =
        Array.init delete_count ~f:(fun i ->
            Js_object.get_element obj (actual_start + i))
      in
      let item_count = Array.length insert_items in
      let new_len = len - delete_count + item_count in
      if item_count < delete_count then (
        (* Shift elements left *)
        for i = actual_start + delete_count to len - 1 do
          Js_object.set_element obj
            (i - delete_count + item_count)
            (Js_object.get_element obj i)
        done;
        Js_object.set_array_length obj new_len)
      else if item_count > delete_count then (
        (* Shift elements right *)
        for i = len - 1 downto actual_start + delete_count do
          Js_object.set_element obj
            (i + item_count - delete_count)
            (Js_object.get_element obj i)
        done;
        Js_object.set_array_length obj new_len);
      (* Insert new items *)
      Array.iteri insert_items ~f:(fun i v ->
          Js_object.set_element obj (actual_start + i) v);
      let result = Js_object.create_array deleted in
      result.prototype <-
        Value.Object (match proto.prototype with Object o -> o | _ -> proto);
      Value.Object result);

  (* Array.prototype.flat([depth]) *)
  add "flat" 0 (fun this args ->
      let obj = get_array_obj this in
      let depth =
        match args with
        | [| Undefined |] | [||] -> 1
        | [| d |] -> Int.max 0 (Int.of_float (Value.to_number d))
        | _ -> 1
      in
      let result = ref [] in
      let rec flatten (o : Value.obj) d =
        let len = get_length o in
        for i = 0 to len - 1 do
          let el = Js_object.get_element o i in
          match el with
          | Object sub_obj
            when d > 0
                 && match sub_obj.internal with Array _ -> true | _ -> false ->
              flatten sub_obj (d - 1)
          | _ -> result := el :: !result
        done
      in
      flatten obj depth;
      let arr_obj = Js_object.create_array (Array.of_list (List.rev !result)) in
      arr_obj.prototype <- Value.Object proto;
      Value.Object arr_obj);

  (* Array.prototype.flatMap(mapperFunction [, thisArg]) *)
  add "flatMap" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let callback =
        match args with [| c; _ |] | [| c |] -> c | _ -> Value.Undefined
      in
      let this_arg = match args with [| _; t |] -> t | _ -> Value.Undefined in
      let result = ref [] in
      for i = 0 to len - 1 do
        let el = Js_object.get_element obj i in
        let mapped = call_fn callback this_arg [| el; Value.Int i; this |] in
        match mapped with
        | Object sub_obj
          when match sub_obj.internal with Array _ -> true | _ -> false ->
            let sub_len = get_length sub_obj in
            for j = 0 to sub_len - 1 do
              result := Js_object.get_element sub_obj j :: !result
            done
        | _ -> result := mapped :: !result
      done;
      let arr_obj = Js_object.create_array (Array.of_list (List.rev !result)) in
      arr_obj.prototype <- Value.Object proto;
      Value.Object arr_obj);

  (* Array.prototype.fill(value [, start [, end]]) — ES2024 23.1.3.7 *)
  add "fill" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let value =
        match args with
        | [| v; _; _ |] | [| v; _ |] | [| v |] -> v
        | _ -> Value.Undefined
      in
      let rel_start =
        match args with
        | [| _; s; _ |] | [| _; s |] -> Int.of_float (Value.to_number s)
        | _ -> 0
      in
      let rel_end =
        match args with
        | [| _; _; e |] -> Int.of_float (Value.to_number e)
        | _ -> len
      in
      let k =
        if rel_start < 0 then Int.max (len + rel_start) 0
        else Int.min rel_start len
      in
      let final_ =
        if rel_end < 0 then Int.max (len + rel_end) 0 else Int.min rel_end len
      in
      for i = k to final_ - 1 do
        Js_object.set_element obj i value
      done;
      this);

  (* Array.prototype.at(index) — ES2024 23.1.3.1 *)
  add "at" 1 (fun this args ->
      let obj = get_array_obj this in
      let len = get_length obj in
      let rel_idx =
        match args with
        | [| idx |] -> Int.of_float (Value.to_number idx)
        | _ -> 0
      in
      let k = if rel_idx >= 0 then rel_idx else len + rel_idx in
      if k < 0 || k >= len then Value.Undefined else Js_object.get_element obj k);

  (* Array.prototype.length getter is handled in the VM property access,
     not here. But set Array.prototype[@@toStringTag] etc. if needed. *)
  ()
