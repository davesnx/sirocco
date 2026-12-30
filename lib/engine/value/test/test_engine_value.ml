(** Tests for engine_value library — value semantics, object model, string
    representation, and environment records. *)

open Engine_value
open Value

(* ================================================================== *)
(* Value typeof tests — ES2024 Table 41                               *)
(* ================================================================== *)

let test_typeof_undefined () =
  Alcotest.(check string)
    "typeof undefined" "undefined" (typeof_string Undefined)

let test_typeof_null () =
  (* typeof null === "object" — historical bug enshrined in spec *)
  Alcotest.(check string) "typeof null" "object" (typeof_string Null)

let test_typeof_boolean () =
  Alcotest.(check string) "typeof true" "boolean" (typeof_string (Boolean true))

let test_typeof_int () =
  Alcotest.(check string) "typeof 42" "number" (typeof_string (Int 42))

let test_typeof_float () =
  Alcotest.(check string) "typeof 3.14" "number" (typeof_string (Float 3.14))

let test_typeof_string () =
  Alcotest.(check string)
    "typeof 'hello'" "string"
    (typeof_string (String (Js_string.of_string "hello")))

let test_typeof_symbol () =
  Alcotest.(check string)
    "typeof Symbol()" "symbol"
    (typeof_string (Symbol (Symbol.create (Some "test"))))

let test_typeof_bigint () =
  Alcotest.(check string) "typeof 1n" "bigint" (typeof_string (BigInt Z.one))

let test_typeof_object () =
  let obj = Js_object.create () in
  Alcotest.(check string) "typeof {}" "object" (typeof_string (Object obj))

let test_typeof_function () =
  let fn = Js_object.create_function (fun _this _args -> Undefined) in
  Alcotest.(check string)
    "typeof function" "function"
    (typeof_string (Object fn))

let typeof_tests =
  [
    Alcotest.test_case "undefined" `Quick test_typeof_undefined;
    Alcotest.test_case "null" `Quick test_typeof_null;
    Alcotest.test_case "boolean" `Quick test_typeof_boolean;
    Alcotest.test_case "int" `Quick test_typeof_int;
    Alcotest.test_case "float" `Quick test_typeof_float;
    Alcotest.test_case "string" `Quick test_typeof_string;
    Alcotest.test_case "symbol" `Quick test_typeof_symbol;
    Alcotest.test_case "bigint" `Quick test_typeof_bigint;
    Alcotest.test_case "object" `Quick test_typeof_object;
    Alcotest.test_case "function" `Quick test_typeof_function;
  ]

(* ================================================================== *)
(* ToBoolean tests — ES2024 7.1.2                                    *)
(* ================================================================== *)

let test_to_boolean_falsy () =
  Alcotest.(check bool) "undefined" false (to_boolean Undefined);
  Alcotest.(check bool) "null" false (to_boolean Null);
  Alcotest.(check bool) "false" false (to_boolean (Boolean false));
  Alcotest.(check bool) "0" false (to_boolean (Int 0));
  Alcotest.(check bool) "0.0" false (to_boolean (Float 0.0));
  Alcotest.(check bool) "-0.0" false (to_boolean (Float (-0.0)));
  Alcotest.(check bool) "NaN" false (to_boolean (Float Float.nan));
  Alcotest.(check bool)
    "empty string" false
    (to_boolean (String Js_string.empty));
  Alcotest.(check bool) "0n" false (to_boolean (BigInt Z.zero))

let test_to_boolean_truthy () =
  Alcotest.(check bool) "true" true (to_boolean (Boolean true));
  Alcotest.(check bool) "1" true (to_boolean (Int 1));
  Alcotest.(check bool) "-1" true (to_boolean (Int (-1)));
  Alcotest.(check bool) "1.0" true (to_boolean (Float 1.0));
  Alcotest.(check bool)
    "non-empty string" true
    (to_boolean (String (Js_string.of_string "x")));
  Alcotest.(check bool)
    "object" true
    (to_boolean (Object (Js_object.create ())));
  Alcotest.(check bool) "symbol" true (to_boolean (Symbol (Symbol.create None)));
  Alcotest.(check bool) "1n" true (to_boolean (BigInt Z.one))

let to_boolean_tests =
  [
    Alcotest.test_case "falsy values" `Quick test_to_boolean_falsy;
    Alcotest.test_case "truthy values" `Quick test_to_boolean_truthy;
  ]

(* ================================================================== *)
(* SameValue tests — ES2024 7.2.11 (Object.is)                       *)
(* ================================================================== *)

let test_same_value_zero_signs () =
  (* Object.is(+0, -0) === false *)
  Alcotest.(check bool) "+0 vs -0" false (same_value (Float 0.0) (Float (-0.0)));
  Alcotest.(check bool) "+0 vs +0" true (same_value (Float 0.0) (Float 0.0))

let test_same_value_nan () =
  (* Object.is(NaN, NaN) === true *)
  Alcotest.(check bool)
    "NaN vs NaN" true
    (same_value (Float Float.nan) (Float Float.nan))

let test_same_value_int_float () =
  (* Object.is(42, 42.0) === true *)
  Alcotest.(check bool) "42 vs 42.0" true (same_value (Int 42) (Float 42.0))

let test_same_value_objects () =
  let obj = Js_object.create () in
  Alcotest.(check bool) "same ref" true (same_value (Object obj) (Object obj));
  Alcotest.(check bool)
    "different refs" false
    (same_value (Object obj) (Object (Js_object.create ())))

let same_value_tests =
  [
    Alcotest.test_case "+0 vs -0" `Quick test_same_value_zero_signs;
    Alcotest.test_case "NaN vs NaN" `Quick test_same_value_nan;
    Alcotest.test_case "Int vs Float" `Quick test_same_value_int_float;
    Alcotest.test_case "Object identity" `Quick test_same_value_objects;
  ]

(* ================================================================== *)
(* StrictEquals tests — ES2024 7.2.16 (===)                           *)
(* ================================================================== *)

let test_strict_equal_zero () =
  (* +0 === -0 is true *)
  Alcotest.(check bool)
    "+0 === -0" true
    (strict_equal (Float 0.0) (Float (-0.0)))

let test_strict_equal_nan () =
  (* NaN !== NaN *)
  Alcotest.(check bool)
    "NaN !== NaN" false
    (strict_equal (Float Float.nan) (Float Float.nan))

let test_strict_equal_int_float () =
  Alcotest.(check bool) "42 === 42.0" true (strict_equal (Int 42) (Float 42.0));
  Alcotest.(check bool) "42 === 43.0" false (strict_equal (Int 42) (Float 43.0))

let test_strict_equal_strings () =
  Alcotest.(check bool)
    "same strings" true
    (strict_equal
       (String (Js_string.of_string "hello"))
       (String (Js_string.of_string "hello")));
  Alcotest.(check bool)
    "different strings" false
    (strict_equal
       (String (Js_string.of_string "hello"))
       (String (Js_string.of_string "world")))

let strict_equal_tests =
  [
    Alcotest.test_case "+0 === -0" `Quick test_strict_equal_zero;
    Alcotest.test_case "NaN !== NaN" `Quick test_strict_equal_nan;
    Alcotest.test_case "Int vs Float" `Quick test_strict_equal_int_float;
    Alcotest.test_case "Strings" `Quick test_strict_equal_strings;
  ]

(* ================================================================== *)
(* SameValueZero tests — ES2024 7.2.12                                *)
(* ================================================================== *)

let test_svz_zero () =
  (* +0 and -0 are equal in SameValueZero *)
  Alcotest.(check bool)
    "+0 svz -0" true
    (same_value_zero (Float 0.0) (Float (-0.0)))

let test_svz_nan () =
  Alcotest.(check bool)
    "NaN svz NaN" true
    (same_value_zero (Float Float.nan) (Float Float.nan))

let same_value_zero_tests =
  [
    Alcotest.test_case "+0 svz -0" `Quick test_svz_zero;
    Alcotest.test_case "NaN svz NaN" `Quick test_svz_nan;
  ]

(* ================================================================== *)
(* Smart number constructor                                            *)
(* ================================================================== *)

let test_number_int () =
  Alcotest.(check bool)
    "42.0 -> Int 42" true
    (match number 42.0 with Int 42 -> true | _ -> false)

let test_number_float () =
  Alcotest.(check bool)
    "3.14 -> Float" true
    (match number 3.14 with Float f -> f = 3.14 | _ -> false)

let test_number_nan () =
  Alcotest.(check bool)
    "NaN -> Float NaN" true
    (match number Float.nan with Float f -> Float.is_nan f | _ -> false)

let test_number_infinity () =
  Alcotest.(check bool)
    "Infinity -> Float" true
    (match number Float.infinity with
    | Float f -> Float.is_infinite f
    | _ -> false)

let number_tests =
  [
    Alcotest.test_case "42.0 -> Int" `Quick test_number_int;
    Alcotest.test_case "3.14 -> Float" `Quick test_number_float;
    Alcotest.test_case "NaN" `Quick test_number_nan;
    Alcotest.test_case "Infinity" `Quick test_number_infinity;
  ]

(* ================================================================== *)
(* Js_string tests                                                     *)
(* ================================================================== *)

let test_string_length_ascii () =
  let s = Js_string.of_string "hello" in
  Alcotest.(check int) "length" 5 (Js_string.length s)

let test_string_length_emoji () =
  (* U+1F600 GRINNING FACE — encoded as surrogate pair in UTF-16 = 2 code units *)
  let s = Js_string.of_string "\xF0\x9F\x98\x80" in
  Alcotest.(check int) "emoji length = 2" 2 (Js_string.length s)

let test_string_length_empty () =
  Alcotest.(check int) "empty length = 0" 0 (Js_string.length Js_string.empty)

let test_string_char_at () =
  let s = Js_string.of_string "ABC" in
  Alcotest.(check int) "char_at 0" 0x41 (Js_string.char_at s 0);
  Alcotest.(check int) "char_at 1" 0x42 (Js_string.char_at s 1);
  Alcotest.(check int) "char_at 2" 0x43 (Js_string.char_at s 2)

let test_string_char_at_surrogate () =
  (* U+1F600 = D83D DE00 in UTF-16 *)
  let s = Js_string.of_string "\xF0\x9F\x98\x80" in
  Alcotest.(check int) "high surrogate" 0xD83D (Js_string.char_at s 0);
  Alcotest.(check int) "low surrogate" 0xDE00 (Js_string.char_at s 1)

let test_string_code_point_at () =
  let s = Js_string.of_string "\xF0\x9F\x98\x80" in
  Alcotest.(check int) "code point" 0x1F600 (Js_string.code_point_at s 0)

let test_string_concat () =
  let a = Js_string.of_string "hello" in
  let b = Js_string.of_string " world" in
  let c = Js_string.concat a b in
  Alcotest.(check string) "concat" "hello world" (Js_string.to_string c);
  Alcotest.(check int) "concat length" 11 (Js_string.length c)

let test_string_substring () =
  let s = Js_string.of_string "hello world" in
  let sub = Js_string.substring s 0 5 in
  Alcotest.(check string) "substring" "hello" (Js_string.to_string sub)

let test_string_index_of () =
  let s = Js_string.of_string "hello world" in
  Alcotest.(check (option int))
    "found" (Some 6)
    (Js_string.index_of s (Js_string.of_string "world") 0);
  Alcotest.(check (option int))
    "not found" None
    (Js_string.index_of s (Js_string.of_string "xyz") 0);
  Alcotest.(check (option int))
    "empty needle" (Some 0)
    (Js_string.index_of s Js_string.empty 0)

let test_string_equal () =
  let a = Js_string.of_string "hello" in
  let b = Js_string.of_string "hello" in
  let c = Js_string.of_string "world" in
  Alcotest.(check bool) "equal" true (Js_string.equal a b);
  Alcotest.(check bool) "not equal" false (Js_string.equal a c)

let test_string_to_number () =
  Alcotest.(check (float 0.001))
    "42" 42.0
    (Js_string.to_number (Js_string.of_string "42"));
  Alcotest.(check (float 0.001))
    "3.14" 3.14
    (Js_string.to_number (Js_string.of_string "3.14"));
  Alcotest.(check (float 0.001))
    "empty" 0.0
    (Js_string.to_number (Js_string.of_string ""));
  Alcotest.(check (float 0.001))
    "whitespace" 0.0
    (Js_string.to_number (Js_string.of_string "   "));
  Alcotest.(check bool)
    "non-numeric is NaN" true
    (Float.is_nan (Js_string.to_number (Js_string.of_string "abc")));
  Alcotest.(check (float 0.001))
    "hex" 255.0
    (Js_string.to_number (Js_string.of_string "0xff"))

let test_string_from_code_units () =
  (* Unpaired surrogate *)
  let s = Js_string.from_code_units [| 0xD800; 0x0041 |] in
  Alcotest.(check int) "length" 2 (Js_string.length s);
  Alcotest.(check int) "unpaired surrogate" 0xD800 (Js_string.char_at s 0);
  Alcotest.(check int) "A" 0x41 (Js_string.char_at s 1)

let test_string_trim () =
  let s = Js_string.of_string "  hello  " in
  Alcotest.(check string)
    "trim" "hello"
    (Js_string.to_string (Js_string.trim s))

let test_string_case () =
  let s = Js_string.of_string "Hello World" in
  Alcotest.(check string)
    "uppercase" "HELLO WORLD"
    (Js_string.to_string (Js_string.to_uppercase s));
  Alcotest.(check string)
    "lowercase" "hello world"
    (Js_string.to_string (Js_string.to_lowercase s))

let test_string_well_known () =
  Alcotest.(check string)
    "undefined" "undefined"
    (Js_string.to_string Js_string.Well_known.undefined);
  Alcotest.(check string)
    "null" "null"
    (Js_string.to_string Js_string.Well_known.null_);
  Alcotest.(check string)
    "prototype" "prototype"
    (Js_string.to_string Js_string.Well_known.prototype)

let string_tests =
  [
    Alcotest.test_case "ASCII length" `Quick test_string_length_ascii;
    Alcotest.test_case "emoji length" `Quick test_string_length_emoji;
    Alcotest.test_case "empty length" `Quick test_string_length_empty;
    Alcotest.test_case "char_at" `Quick test_string_char_at;
    Alcotest.test_case "char_at surrogate" `Quick test_string_char_at_surrogate;
    Alcotest.test_case "code_point_at" `Quick test_string_code_point_at;
    Alcotest.test_case "concat" `Quick test_string_concat;
    Alcotest.test_case "substring" `Quick test_string_substring;
    Alcotest.test_case "index_of" `Quick test_string_index_of;
    Alcotest.test_case "equal" `Quick test_string_equal;
    Alcotest.test_case "to_number" `Quick test_string_to_number;
    Alcotest.test_case "from_code_units" `Quick test_string_from_code_units;
    Alcotest.test_case "trim" `Quick test_string_trim;
    Alcotest.test_case "case conversion" `Quick test_string_case;
    Alcotest.test_case "well-known strings" `Quick test_string_well_known;
  ]

(* ================================================================== *)
(* Object model tests                                                  *)
(* ================================================================== *)

let test_object_property_order () =
  let obj = Js_object.create () in
  Js_object.set_property obj "b" (Int 2);
  Js_object.set_property obj "a" (Int 1);
  Js_object.set_property obj "c" (Int 3);
  let keys = Js_object.own_string_keys obj in
  Alcotest.(check (list string)) "insertion order" [ "b"; "a"; "c" ] keys

let test_object_get_set () =
  let obj = Js_object.create () in
  Js_object.set_property obj "x" (Int 42);
  Alcotest.(check bool)
    "get x" true
    (strict_equal (Js_object.get_property obj "x") (Int 42));
  Alcotest.(check bool)
    "get y (undefined)" true
    (is_undefined (Js_object.get_property obj "y"))

let test_object_delete () =
  let obj = Js_object.create () in
  Js_object.set_property obj "x" (Int 42);
  Alcotest.(check bool) "has x before" true (Js_object.has_own_property obj "x");
  let deleted = Js_object.delete_property obj "x" in
  Alcotest.(check bool) "deleted" true deleted;
  Alcotest.(check bool) "has x after" false (Js_object.has_own_property obj "x")

let test_object_prototype_chain () =
  let proto = Js_object.create () in
  Js_object.set_property proto "inherited" (Int 99);
  let obj = Js_object.create_with_proto (Object proto) in
  Alcotest.(check bool)
    "inherited property" true
    (strict_equal (Js_object.get_property obj "inherited") (Int 99));
  Alcotest.(check bool)
    "not own" false
    (Js_object.has_own_property obj "inherited")

let test_dense_array () =
  let arr = Js_object.create_array [| Int 1; Int 2; Int 3 |] in
  Alcotest.(check bool)
    "element 0" true
    (strict_equal (Js_object.get_element arr 0) (Int 1));
  Alcotest.(check bool)
    "element 2" true
    (strict_equal (Js_object.get_element arr 2) (Int 3));
  Alcotest.(check int) "array length" 3 (Js_object.array_length arr)

let test_sparse_array () =
  let arr = Js_object.create_array [||] in
  Js_object.set_element arr 0 (Int 1);
  Js_object.set_element arr 1000000 (Int 2);
  Alcotest.(check bool)
    "element 0" true
    (strict_equal (Js_object.get_element arr 0) (Int 1));
  Alcotest.(check bool)
    "element 1000000" true
    (strict_equal (Js_object.get_element arr 1000000) (Int 2));
  Alcotest.(check bool)
    "hole" true
    (is_undefined (Js_object.get_element arr 500000))

let test_object_extensibility () =
  let obj = Js_object.create () in
  Alcotest.(check bool)
    "initially extensible" true
    (Js_object.is_extensible obj);
  Js_object.prevent_extensions obj;
  Alcotest.(check bool)
    "not extensible after prevent" false
    (Js_object.is_extensible obj)

let test_object_hash () =
  let obj = Js_object.create () in
  let h1 = Js_object.hash obj in
  let h2 = Js_object.hash obj in
  Alcotest.(check int) "stable hash" h1 h2;
  let obj2 = Js_object.create () in
  let h3 = Js_object.hash obj2 in
  Alcotest.(check bool) "different hashes" true (h1 <> h3)

let test_function_object () =
  let called = ref false in
  let fn =
    Js_object.create_function ~name:"test" ~length:1 (fun _this _args ->
        called := true;
        Int 42)
  in
  Alcotest.(check bool) "is callable" true (is_callable (Object fn));
  Alcotest.(check bool) "is constructor" true (is_constructor (Object fn));
  match fn.internal with
  | Function fd -> (
      match fd.fn_native with
      | Some nf ->
          let result = nf.nf_callback Undefined [||] in
          Alcotest.(check bool) "called" true !called;
          Alcotest.(check bool) "result" true (strict_equal result (Int 42))
      | None -> Alcotest.fail "expected native function")
  | _ -> Alcotest.fail "expected Function internal slot"

let object_tests =
  [
    Alcotest.test_case "property insertion order" `Quick
      test_object_property_order;
    Alcotest.test_case "get/set" `Quick test_object_get_set;
    Alcotest.test_case "delete" `Quick test_object_delete;
    Alcotest.test_case "prototype chain" `Quick test_object_prototype_chain;
    Alcotest.test_case "dense array" `Quick test_dense_array;
    Alcotest.test_case "sparse array" `Quick test_sparse_array;
    Alcotest.test_case "extensibility" `Quick test_object_extensibility;
    Alcotest.test_case "hash" `Quick test_object_hash;
    Alcotest.test_case "function object" `Quick test_function_object;
  ]

(* ================================================================== *)
(* Environment tests                                                   *)
(* ================================================================== *)

let test_declarative_env () =
  let env = Environment.create_declarative None in
  Environment.create_binding env "x" ~mutable_:true;
  Environment.initialize_binding env "x" (Int 42);
  Alcotest.(check bool)
    "get x" true
    (strict_equal (Environment.get_binding env "x") (Int 42));
  Environment.set_binding env "x" (Int 100);
  Alcotest.(check bool)
    "updated x" true
    (strict_equal (Environment.get_binding env "x") (Int 100))

let test_tdz () =
  let env = Environment.create_declarative None in
  Environment.create_binding env "x" ~mutable_:false;
  (* x exists but is not initialized — should raise ReferenceError *)
  Alcotest.(check bool)
    "TDZ throws" true
    (try
       ignore (Environment.get_binding env "x");
       false
     with Environment.Reference_error _ -> true)

let test_const_immutable () =
  let env = Environment.create_declarative None in
  Environment.create_binding env "x" ~mutable_:false;
  Environment.initialize_binding env "x" (Int 42);
  Alcotest.(check bool)
    "const assignment throws" true
    (try
       Environment.set_binding env "x" (Int 100);
       false
     with Environment.Reference_error _ -> true)

let test_scope_chain () =
  let outer = Environment.create_declarative None in
  Environment.create_binding outer "x" ~mutable_:true;
  Environment.initialize_binding outer "x" (Int 42);
  let inner = Environment.create_declarative (Some outer) in
  Environment.create_binding inner "y" ~mutable_:true;
  Environment.initialize_binding inner "y" (Int 99);
  (* Can find x through the scope chain *)
  Alcotest.(check bool)
    "lookup x from inner" true
    (strict_equal (Environment.lookup inner "x") (Int 42));
  Alcotest.(check bool)
    "lookup y from inner" true
    (strict_equal (Environment.lookup inner "y") (Int 99))

let test_scope_chain_not_found () =
  let env = Environment.create_declarative None in
  Alcotest.(check bool)
    "undefined throws" true
    (try
       ignore (Environment.lookup env "nonexistent");
       false
     with Environment.Reference_error _ -> true)

let test_function_env_this () =
  let this_val = Object (Js_object.create ()) in
  let env = Environment.create_function_env ~this:this_val None in
  Alcotest.(check bool)
    "this binding" true
    (strict_equal (Environment.get_this_binding env) this_val)

let test_global_env () =
  let global_obj = Js_object.create () in
  let env = Environment.create_global_env global_obj in
  Environment.create_global_var env "x" (Int 42);
  Alcotest.(check bool)
    "global var on object" true
    (strict_equal (Js_object.get_property global_obj "x") (Int 42))

let environment_tests =
  [
    Alcotest.test_case "declarative binding" `Quick test_declarative_env;
    Alcotest.test_case "TDZ" `Quick test_tdz;
    Alcotest.test_case "const immutable" `Quick test_const_immutable;
    Alcotest.test_case "scope chain lookup" `Quick test_scope_chain;
    Alcotest.test_case "scope chain not found" `Quick test_scope_chain_not_found;
    Alcotest.test_case "function env this" `Quick test_function_env_this;
    Alcotest.test_case "global env" `Quick test_global_env;
  ]

(* ================================================================== *)
(* Symbol tests                                                        *)
(* ================================================================== *)

let test_symbol_unique () =
  let a = Symbol.create (Some "test") in
  let b = Symbol.create (Some "test") in
  Alcotest.(check bool) "different IDs" false (Symbol.equal a b)

let test_symbol_well_known () =
  Alcotest.(check bool)
    "iterator is iterator" true
    (Symbol.equal Symbol.iterator Symbol.iterator);
  Alcotest.(check bool)
    "iterator != async_iterator" false
    (Symbol.equal Symbol.iterator Symbol.async_iterator)

let test_symbol_for () =
  let a = Symbol.for_ "shared" in
  let b = Symbol.for_ "shared" in
  Alcotest.(check bool) "same symbol" true (Symbol.equal a b);
  Alcotest.(check (option string)) "key_for" (Some "shared") (Symbol.key_for a)

let test_symbol_key_for_not_registered () =
  let s = Symbol.create (Some "local") in
  Alcotest.(check (option string)) "no key" None (Symbol.key_for s)

let symbol_tests =
  [
    Alcotest.test_case "unique symbols" `Quick test_symbol_unique;
    Alcotest.test_case "well-known symbols" `Quick test_symbol_well_known;
    Alcotest.test_case "Symbol.for" `Quick test_symbol_for;
    Alcotest.test_case "Symbol.keyFor not registered" `Quick
      test_symbol_key_for_not_registered;
  ]

(* ================================================================== *)
(* Property key tests                                                  *)
(* ================================================================== *)

let test_key_of_string_index () =
  match Property.key_of_string "42" with
  | Property.Key_index 42 -> ()
  | _ -> Alcotest.fail "expected Key_index 42"

let test_key_of_string_name () =
  match Property.key_of_string "hello" with
  | Property.Key_string "hello" -> ()
  | _ -> Alcotest.fail "expected Key_string"

let test_key_of_string_leading_zero () =
  (* "01" is not a canonical array index *)
  match Property.key_of_string "01" with
  | Property.Key_string "01" -> ()
  | _ -> Alcotest.fail "expected Key_string for 01"

let test_key_of_string_negative () =
  match Property.key_of_string "-1" with
  | Property.Key_string "-1" -> ()
  | _ -> Alcotest.fail "expected Key_string for -1"

let property_key_tests =
  [
    Alcotest.test_case "index key" `Quick test_key_of_string_index;
    Alcotest.test_case "string key" `Quick test_key_of_string_name;
    Alcotest.test_case "leading zero" `Quick test_key_of_string_leading_zero;
    Alcotest.test_case "negative" `Quick test_key_of_string_negative;
  ]

(* ================================================================== *)
(* Property map tests                                                  *)
(* ================================================================== *)

let test_property_map_order () =
  let map = Property_map.create () in
  Property_map.set map (Property.Key_string "b") 2;
  Property_map.set map (Property.Key_string "a") 1;
  Property_map.set map (Property.Key_string "c") 3;
  let keys = Property_map.keys map in
  let key_strings = List.map Property.key_to_string keys in
  Alcotest.(check (list string)) "insertion order" [ "b"; "a"; "c" ] key_strings

let test_property_map_update () =
  let map = Property_map.create () in
  Property_map.set map (Property.Key_string "x") 1;
  Property_map.set map (Property.Key_string "y") 2;
  Property_map.set map (Property.Key_string "x") 99;
  Alcotest.(check (option int))
    "updated value" (Some 99)
    (Property_map.get map (Property.Key_string "x"));
  (* x should still be first *)
  let keys = Property_map.keys map in
  let key_strings = List.map Property.key_to_string keys in
  Alcotest.(check (list string)) "order preserved" [ "x"; "y" ] key_strings

let test_property_map_delete () =
  let map = Property_map.create () in
  Property_map.set map (Property.Key_string "a") 1;
  Property_map.set map (Property.Key_string "b") 2;
  Property_map.set map (Property.Key_string "c") 3;
  let _ = Property_map.delete map (Property.Key_string "b") in
  let keys = Property_map.keys map in
  let key_strings = List.map Property.key_to_string keys in
  Alcotest.(check (list string)) "after delete" [ "a"; "c" ] key_strings;
  Alcotest.(check int) "length" 2 (Property_map.length map)

let property_map_tests =
  [
    Alcotest.test_case "insertion order" `Quick test_property_map_order;
    Alcotest.test_case "update preserves order" `Quick test_property_map_update;
    Alcotest.test_case "delete" `Quick test_property_map_delete;
  ]

(* ================================================================== *)
(* Heap tests                                                          *)
(* ================================================================== *)

let test_root () =
  let r = Heap.Root.create (Int 42) in
  Alcotest.(check bool)
    "root get" true
    (strict_equal (Heap.Root.get r) (Int 42));
  Heap.Root.set r (Int 99);
  Alcotest.(check bool)
    "root updated" true
    (strict_equal (Heap.Root.get r) (Int 99))

let test_weak_ref () =
  let wr = Heap.Weak_ref.create (Js_object.create ()) in
  (* Object should be alive since we just created it *)
  Alcotest.(check bool) "alive" true (Heap.Weak_ref.is_alive wr);
  match Heap.Weak_ref.get wr with
  | Some _ -> ()
  | None -> Alcotest.fail "expected live weak ref"

let heap_tests =
  [
    Alcotest.test_case "root" `Quick test_root;
    Alcotest.test_case "weak ref" `Quick test_weak_ref;
  ]

(* ================================================================== *)
(* ToNumber tests                                                      *)
(* ================================================================== *)

let test_to_number_undefined () =
  Alcotest.(check bool)
    "undefined -> NaN" true
    (Float.is_nan (to_number Undefined))

let test_to_number_null () =
  Alcotest.(check (float 0.001)) "null -> 0" 0.0 (to_number Null)

let test_to_number_bool () =
  Alcotest.(check (float 0.001)) "true -> 1" 1.0 (to_number (Boolean true));
  Alcotest.(check (float 0.001)) "false -> 0" 0.0 (to_number (Boolean false))

let test_to_number_int () =
  Alcotest.(check (float 0.001)) "42 -> 42.0" 42.0 (to_number (Int 42))

let test_to_number_string () =
  Alcotest.(check (float 0.001))
    "'42' -> 42.0" 42.0
    (to_number (String (Js_string.of_string "42")));
  Alcotest.(check bool)
    "'abc' -> NaN" true
    (Float.is_nan (to_number (String (Js_string.of_string "abc"))))

let to_number_tests =
  [
    Alcotest.test_case "undefined" `Quick test_to_number_undefined;
    Alcotest.test_case "null" `Quick test_to_number_null;
    Alcotest.test_case "boolean" `Quick test_to_number_bool;
    Alcotest.test_case "int" `Quick test_to_number_int;
    Alcotest.test_case "string" `Quick test_to_number_string;
  ]

(* ================================================================== *)
(* Run all tests                                                       *)
(* ================================================================== *)

let () =
  Alcotest.run "engine_value"
    [
      ("typeof", typeof_tests);
      ("to_boolean", to_boolean_tests);
      ("same_value", same_value_tests);
      ("strict_equal", strict_equal_tests);
      ("same_value_zero", same_value_zero_tests);
      ("number constructor", number_tests);
      ("to_number", to_number_tests);
      ("js_string", string_tests);
      ("symbol", symbol_tests);
      ("property_key", property_key_tests);
      ("property_map", property_map_tests);
      ("object", object_tests);
      ("environment", environment_tests);
      ("heap", heap_tests);
    ]
