(** Benchmarks for engine_value — property access, value creation, string ops *)

open Engine_value

let bench name n f =
  let start = Unix.gettimeofday () in
  for _ = 1 to n do
    f ()
  done;
  let elapsed = Unix.gettimeofday () -. start in
  let ns_per_op = elapsed *. 1e9 /. Float.of_int n in
  Printf.printf "%-40s %8.1f ns/op  (%d ops in %.3f s)\n%!" name ns_per_op n
    elapsed

let () =
  Printf.printf "=== Engine Value Benchmarks ===\n\n%!";

  (* Value creation *)
  bench "Int creation" 10_000_000 (fun () -> ignore (Value.Int 42));

  bench "Float creation" 10_000_000 (fun () -> ignore (Value.Float 3.14));

  bench "String creation (small)" 1_000_000 (fun () ->
      ignore (Value.String (Js_string.of_string "hello")));

  bench "number() smart constructor" 10_000_000 (fun () ->
      ignore (Value.number 42.0));

  (* typeof *)
  let obj = Js_object.create () in
  let v = Value.Object obj in
  bench "typeof (object)" 10_000_000 (fun () -> ignore (Value.typeof v));

  let v_int = Value.Int 42 in
  bench "typeof (int)" 10_000_000 (fun () -> ignore (Value.typeof v_int));

  (* ToBoolean *)
  bench "to_boolean (Int 0)" 10_000_000 (fun () ->
      ignore (Value.to_boolean (Value.Int 0)));

  bench "to_boolean (Object)" 10_000_000 (fun () -> ignore (Value.to_boolean v));

  (* Comparison *)
  let a = Value.Int 42 in
  let b = Value.Int 42 in
  bench "strict_equal (Int)" 10_000_000 (fun () ->
      ignore (Value.strict_equal a b));

  let sa = Value.String (Js_string.of_string "hello") in
  let sb = Value.String (Js_string.of_string "hello") in
  bench "strict_equal (String)" 10_000_000 (fun () ->
      ignore (Value.strict_equal sa sb));

  Printf.printf "\n%!";

  (* Property access *)
  let obj = Js_object.create () in
  for i = 0 to 99 do
    Js_object.set_property obj (Printf.sprintf "prop%d" i) (Value.Int i)
  done;

  bench "property get (100 props, existing)" 1_000_000 (fun () ->
      ignore (Js_object.get_property obj "prop50"));

  bench "property get (100 props, missing)" 1_000_000 (fun () ->
      ignore (Js_object.get_property obj "nonexistent"));

  bench "property set (existing)" 1_000_000 (fun () ->
      Js_object.set_property obj "prop50" (Value.Int 999));

  bench "has_own_property" 1_000_000 (fun () ->
      ignore (Js_object.has_own_property obj "prop50"));

  Printf.printf "\n%!";

  (* Array access *)
  let arr = Js_object.create_array (Array.init 1000 (fun i -> Value.Int i)) in
  bench "element get (dense, idx 500)" 1_000_000 (fun () ->
      ignore (Js_object.get_element arr 500));

  bench "element set (dense, idx 500)" 1_000_000 (fun () ->
      Js_object.set_element arr 500 (Value.Int 999));

  Printf.printf "\n%!";

  (* String operations *)
  let s = Js_string.of_string "hello world, this is a test string" in
  bench "Js_string.length" 1_000_000 (fun () -> ignore (Js_string.length s));

  bench "Js_string.equal (same)" 1_000_000 (fun () ->
      ignore (Js_string.equal s s));

  let s2 = Js_string.of_string "hello world, this is a test string" in
  bench "Js_string.equal (eq content)" 1_000_000 (fun () ->
      ignore (Js_string.equal s s2));

  bench "Js_string.to_number" 1_000_000 (fun () ->
      ignore (Js_string.to_number (Js_string.of_string "42")));

  Printf.printf "\n%!";

  (* Environment lookup *)
  let env = Environment.create_declarative None in
  Environment.create_binding env "x" ~mutable_:true;
  Environment.initialize_binding env "x" (Value.Int 42);
  bench "env get_binding" 1_000_000 (fun () ->
      ignore (Environment.get_binding env "x"));

  bench "env set_binding" 1_000_000 (fun () ->
      Environment.set_binding env "x" (Value.Int 99));

  (* Nested scope lookup *)
  let outer = Environment.create_declarative None in
  Environment.create_binding outer "deep" ~mutable_:true;
  Environment.initialize_binding outer "deep" (Value.Int 1);
  let mid = Environment.create_declarative (Some outer) in
  let inner = Environment.create_declarative (Some mid) in

  bench "env lookup (3 levels)" 1_000_000 (fun () ->
      ignore (Environment.lookup inner "deep"));

  Printf.printf "\nDone.\n%!"
