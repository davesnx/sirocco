(** Tests for engine_unicode library: core Unicode operations and property
    resolution for RegExp \p{} escapes. *)

open Engine_unicode

(* ================================================================== *)
(* Test infrastructure                                                  *)
(* ================================================================== *)

let tests_run = ref 0
let tests_passed = ref 0
let tests_failed = ref 0

let test name f =
  incr tests_run;
  match f () with
  | () ->
      incr tests_passed;
      Printf.printf "  PASS: %s\n" name
  | exception exn ->
      incr tests_failed;
      Printf.printf "  FAIL: %s — %s\n" name (Printexc.to_string exn)

let assert_true msg b = if not b then failwith ("assert_true: " ^ msg)
let assert_false msg b = if b then failwith ("assert_false: " ^ msg)

let assert_equal_string msg a b =
  if a <> b then failwith (Printf.sprintf "%s: expected %S, got %S" msg b a)

let assert_some msg = function
  | Some _ -> ()
  | None -> failwith ("assert_some: expected Some, got None — " ^ msg)

let assert_none msg = function
  | None -> ()
  | Some _ -> failwith ("assert_none: expected None, got Some — " ^ msg)

let uchar cp = Uchar.of_int cp

(* ================================================================== *)
(* Core Unicode tests                                                   *)
(* ================================================================== *)

let test_identifier_validation () =
  Printf.printf "\n=== Identifier Validation ===\n";

  test "is_id_start: ASCII letters" (fun () ->
      assert_true "A" (Unicode.is_id_start (uchar 0x41));
      assert_true "z" (Unicode.is_id_start (uchar 0x7A));
      assert_false "0" (Unicode.is_id_start (uchar 0x30)));

  test "is_id_continue: digits allowed" (fun () ->
      assert_true "0" (Unicode.is_id_continue (uchar 0x30));
      assert_true "9" (Unicode.is_id_continue (uchar 0x39));
      assert_true "A" (Unicode.is_id_continue (uchar 0x41)));

  test "is_valid_identifier: simple names" (fun () ->
      assert_true "foo" (Unicode.is_valid_identifier "foo");
      assert_true "$bar" (Unicode.is_valid_identifier "$bar");
      assert_true "_baz" (Unicode.is_valid_identifier "_baz");
      assert_true "x1" (Unicode.is_valid_identifier "x1");
      assert_false "empty" (Unicode.is_valid_identifier "");
      assert_false "1abc" (Unicode.is_valid_identifier "1abc"));

  test "is_valid_identifier: Unicode names" (fun () ->
      (* Greek alpha *)
      assert_true "alpha" (Unicode.is_valid_identifier "\xCE\xB1");
      (* CJK ideograph *)
      assert_true "CJK" (Unicode.is_valid_identifier "\xE4\xB8\xAD");
      (* ZWNJ/ZWJ in continue position *)
      assert_true "a+ZWNJ" (Unicode.is_valid_identifier "a\xE2\x80\x8C");
      assert_true "a+ZWJ" (Unicode.is_valid_identifier "a\xE2\x80\x8D"))

let test_whitespace () =
  Printf.printf "\n=== Whitespace Detection ===\n";

  test "is_white_space: standard chars" (fun () ->
      assert_true "TAB" (Unicode.is_white_space (uchar 0x0009));
      assert_true "SP" (Unicode.is_white_space (uchar 0x0020));
      assert_true "NBSP" (Unicode.is_white_space (uchar 0x00A0));
      assert_true "ZWNBSP" (Unicode.is_white_space (uchar 0xFEFF));
      assert_false "A" (Unicode.is_white_space (uchar 0x41)));

  test "is_line_terminator" (fun () ->
      assert_true "LF" (Unicode.is_line_terminator (uchar 0x000A));
      assert_true "CR" (Unicode.is_line_terminator (uchar 0x000D));
      assert_true "LS" (Unicode.is_line_terminator (uchar 0x2028));
      assert_true "PS" (Unicode.is_line_terminator (uchar 0x2029));
      assert_false "SP" (Unicode.is_line_terminator (uchar 0x0020)));

  test "is_whitespace_or_line_terminator" (fun () ->
      assert_true "SP" (Unicode.is_whitespace_or_line_terminator (uchar 0x0020));
      assert_true "LF" (Unicode.is_whitespace_or_line_terminator (uchar 0x000A));
      assert_false "A" (Unicode.is_whitespace_or_line_terminator (uchar 0x0041)))

let test_case_mapping () =
  Printf.printf "\n=== Case Mapping ===\n";

  test "to_lower_case: ASCII" (fun () ->
      assert_equal_string "ABC->abc" (Unicode.to_lower_case "ABC") "abc";
      assert_equal_string "already lower" (Unicode.to_lower_case "xyz") "xyz");

  test "to_upper_case: ASCII" (fun () ->
      assert_equal_string "abc->ABC" (Unicode.to_upper_case "abc") "ABC";
      assert_equal_string "already upper" (Unicode.to_upper_case "XYZ") "XYZ");

  test "to_upper_case: sharp-s -> SS" (fun () ->
      (* ß (U+00DF) should map to SS *)
      assert_equal_string "eszett" (Unicode.to_upper_case "\xC3\x9F") "SS");

  test "to_lower_case: preserves non-cased" (fun () ->
      assert_equal_string "123" (Unicode.to_lower_case "123") "123";
      assert_equal_string "mixed"
        (Unicode.to_lower_case "Hello World")
        "hello world");

  test "to_upper_case: preserves non-cased" (fun () ->
      assert_equal_string "mixed"
        (Unicode.to_upper_case "Hello 123!")
        "HELLO 123!")

let test_case_folding () =
  Printf.printf "\n=== Case Folding ===\n";

  test "simple_case_fold: basic" (fun () ->
      (* A -> a *)
      let folded = Unicode.simple_case_fold (uchar 0x41) in
      assert_true "A folds to a" (Uchar.to_int folded = 0x61);
      (* a -> a (self) *)
      let folded2 = Unicode.simple_case_fold (uchar 0x61) in
      assert_true "a folds to a" (Uchar.to_int folded2 = 0x61));

  test "case_fold_utf_8: string" (fun () ->
      assert_equal_string "Hello" (Unicode.case_fold_utf_8 "Hello") "hello";
      assert_equal_string "ABC" (Unicode.case_fold_utf_8 "ABC") "abc")

let test_normalization () =
  Printf.printf "\n=== Normalization ===\n";

  test "NFC: basic" (fun () ->
      (* e + combining acute (U+0065 U+0301) -> e-acute (U+00E9) *)
      let input = "e\xCC\x81" in
      let result = Unicode.normalize `NFC input in
      assert_equal_string "NFC compose" result "\xC3\xA9");

  test "NFD: basic" (fun () ->
      (* e-acute (U+00E9) -> e + combining acute (U+0065 U+0301) *)
      let input = "\xC3\xA9" in
      let result = Unicode.normalize `NFD input in
      assert_equal_string "NFD decompose" result "e\xCC\x81");

  test "NFC: already normalized" (fun () ->
      let input = "hello" in
      assert_equal_string "NFC noop" (Unicode.normalize `NFC input) "hello");

  test "NFKC: compatibility decompose + compose" (fun () ->
      (* fi ligature (U+FB01) -> fi *)
      let input = "\xEF\xAC\x81" in
      let result = Unicode.normalize `NFKC input in
      assert_equal_string "NFKC fi ligature" result "fi");

  test "NFKD: compatibility decompose" (fun () ->
      (* fi ligature (U+FB01) -> fi *)
      let input = "\xEF\xAC\x81" in
      let result = Unicode.normalize `NFKD input in
      assert_equal_string "NFKD fi ligature" result "fi")

let test_classification () =
  Printf.printf "\n=== Character Classification ===\n";

  test "is_letter" (fun () ->
      assert_true "A" (Unicode.is_letter (uchar 0x41));
      assert_true "a" (Unicode.is_letter (uchar 0x61));
      assert_false "0" (Unicode.is_letter (uchar 0x30));
      assert_false "SP" (Unicode.is_letter (uchar 0x20)));

  test "is_digit" (fun () ->
      assert_true "0" (Unicode.is_digit (uchar 0x30));
      assert_true "9" (Unicode.is_digit (uchar 0x39));
      assert_false "A" (Unicode.is_digit (uchar 0x41)));

  test "is_alphabetic" (fun () ->
      assert_true "A" (Unicode.is_alphabetic (uchar 0x41));
      assert_false "0" (Unicode.is_alphabetic (uchar 0x30)));

  test "is_uppercase / is_lowercase" (fun () ->
      assert_true "A upper" (Unicode.is_uppercase (uchar 0x41));
      assert_false "a upper" (Unicode.is_uppercase (uchar 0x61));
      assert_true "a lower" (Unicode.is_lowercase (uchar 0x61));
      assert_false "A lower" (Unicode.is_lowercase (uchar 0x41)));

  test "is_cased" (fun () ->
      assert_true "A" (Unicode.is_cased (uchar 0x41));
      assert_true "a" (Unicode.is_cased (uchar 0x61));
      assert_false "0" (Unicode.is_cased (uchar 0x30)))

let test_trimming () =
  Printf.printf "\n=== String Trimming ===\n";

  test "trim_leading" (fun () ->
      assert_equal_string "spaces" (Unicode.trim_leading "  hello") "hello";
      assert_equal_string "tabs" (Unicode.trim_leading "\t\thello") "hello";
      assert_equal_string "mixed" (Unicode.trim_leading " \t\nhello") "hello";
      assert_equal_string "no trim" (Unicode.trim_leading "hello") "hello";
      assert_equal_string "all ws" (Unicode.trim_leading "   ") "");

  test "trim_trailing" (fun () ->
      assert_equal_string "spaces" (Unicode.trim_trailing "hello  ") "hello";
      assert_equal_string "tabs" (Unicode.trim_trailing "hello\t\t") "hello";
      assert_equal_string "mixed" (Unicode.trim_trailing "hello \t\n") "hello";
      assert_equal_string "no trim" (Unicode.trim_trailing "hello") "hello";
      assert_equal_string "all ws" (Unicode.trim_trailing "   ") "");

  test "trim" (fun () ->
      assert_equal_string "both" (Unicode.trim "  hello  ") "hello";
      assert_equal_string "empty" (Unicode.trim "   ") "";
      assert_equal_string "no ws" (Unicode.trim "hello") "hello");

  test "trim: Unicode whitespace" (fun () ->
      (* NBSP (U+00A0) *)
      assert_equal_string "NBSP lead"
        (Unicode.trim_leading "\xC2\xA0hello")
        "hello";
      (* IDEOGRAPHIC SPACE (U+3000) *)
      assert_equal_string "ideographic space"
        (Unicode.trim_leading "\xE3\x80\x80hello")
        "hello")

(* ================================================================== *)
(* Unicode Property tests                                               *)
(* ================================================================== *)

let test_general_category () =
  Printf.printf "\n=== General Category Resolution ===\n";

  test "resolve major categories" (fun () ->
      assert_some "Letter" (Unicode_property.resolve_general_category "Letter");
      assert_some "L" (Unicode_property.resolve_general_category "L");
      assert_some "Number" (Unicode_property.resolve_general_category "Number");
      assert_some "N" (Unicode_property.resolve_general_category "N");
      assert_some "Punctuation"
        (Unicode_property.resolve_general_category "Punctuation");
      assert_some "Symbol" (Unicode_property.resolve_general_category "Symbol");
      assert_some "Separator"
        (Unicode_property.resolve_general_category "Separator");
      assert_some "Other" (Unicode_property.resolve_general_category "Other"));

  test "resolve subcategories" (fun () ->
      assert_some "Lu"
        (Unicode_property.resolve_general_category "Uppercase_Letter");
      assert_some "Lu (short)" (Unicode_property.resolve_general_category "Lu");
      assert_some "Ll"
        (Unicode_property.resolve_general_category "Lowercase_Letter");
      assert_some "Nd"
        (Unicode_property.resolve_general_category "Decimal_Number");
      assert_some "Nd (short)" (Unicode_property.resolve_general_category "Nd"));

  test "Letter test function: correct matching" (fun () ->
      match Unicode_property.resolve_general_category "Letter" with
      | None -> failwith "Letter should resolve"
      | Some test_fn ->
          assert_true "A is Letter" (test_fn (uchar 0x41));
          assert_true "a is Letter" (test_fn (uchar 0x61));
          assert_false "0 is not Letter" (test_fn (uchar 0x30));
          assert_false "SP is not Letter" (test_fn (uchar 0x20)));

  test "Number test function: correct matching" (fun () ->
      match Unicode_property.resolve_general_category "Number" with
      | None -> failwith "Number should resolve"
      | Some test_fn ->
          assert_true "0 is Number" (test_fn (uchar 0x30));
          assert_true "9 is Number" (test_fn (uchar 0x39));
          assert_false "A is not Number" (test_fn (uchar 0x41)));

  test "unknown category returns None" (fun () ->
      assert_none "Bogus" (Unicode_property.resolve_general_category "Bogus"))

let test_binary_property () =
  Printf.printf "\n=== Binary Property Resolution ===\n";

  test "resolve ID_Start" (fun () ->
      assert_some "ID_Start"
        (Unicode_property.resolve_binary_property "ID_Start");
      assert_some "IDS" (Unicode_property.resolve_binary_property "IDS"));

  test "ID_Start test function" (fun () ->
      match Unicode_property.resolve_binary_property "ID_Start" with
      | None -> failwith "ID_Start should resolve"
      | Some test_fn ->
          assert_true "A" (test_fn (uchar 0x41));
          assert_false "0" (test_fn (uchar 0x30));
          assert_false "SP" (test_fn (uchar 0x20)));

  test "resolve ASCII" (fun () ->
      match Unicode_property.resolve_binary_property "ASCII" with
      | None -> failwith "ASCII should resolve"
      | Some test_fn ->
          assert_true "NUL" (test_fn (uchar 0x00));
          assert_true "DEL" (test_fn (uchar 0x7F));
          assert_false "0x80" (test_fn (uchar 0x80)));

  test "resolve Alphabetic" (fun () ->
      match Unicode_property.resolve_binary_property "Alphabetic" with
      | None -> failwith "Alphabetic should resolve"
      | Some test_fn ->
          assert_true "A" (test_fn (uchar 0x41));
          assert_false "0" (test_fn (uchar 0x30)));

  test "resolve White_Space" (fun () ->
      match Unicode_property.resolve_binary_property "White_Space" with
      | None -> failwith "White_Space should resolve"
      | Some test_fn ->
          assert_true "SP" (test_fn (uchar 0x20));
          assert_true "TAB" (test_fn (uchar 0x09));
          assert_false "A" (test_fn (uchar 0x41)));

  test "resolve Emoji" (fun () ->
      assert_some "Emoji" (Unicode_property.resolve_binary_property "Emoji");
      assert_some "Emoji_Presentation"
        (Unicode_property.resolve_binary_property "Emoji_Presentation"));

  test "resolve Hex_Digit" (fun () ->
      match Unicode_property.resolve_binary_property "Hex_Digit" with
      | None -> failwith "Hex_Digit should resolve"
      | Some test_fn ->
          assert_true "0" (test_fn (uchar 0x30));
          assert_true "A" (test_fn (uchar 0x41));
          assert_true "a" (test_fn (uchar 0x61));
          assert_true "F" (test_fn (uchar 0x46));
          assert_false "G" (test_fn (uchar 0x47)));

  test "resolve ASCII_Hex_Digit" (fun () ->
      match Unicode_property.resolve_binary_property "ASCII_Hex_Digit" with
      | None -> failwith "ASCII_Hex_Digit should resolve"
      | Some test_fn ->
          assert_true "0" (test_fn (uchar 0x30));
          assert_true "f" (test_fn (uchar 0x66));
          assert_false "g" (test_fn (uchar 0x67)));

  test "resolve Any/Assigned" (fun () ->
      match Unicode_property.resolve_binary_property "Any" with
      | None -> failwith "Any should resolve"
      | Some test_fn ->
          assert_true "any char" (test_fn (uchar 0x41));
          assert_true "any char2" (test_fn (uchar 0x10FFFF)));

  test "unknown property returns None" (fun () ->
      assert_none "Bogus" (Unicode_property.resolve_binary_property "Bogus"))

let test_script () =
  Printf.printf "\n=== Script Resolution ===\n";

  test "resolve common scripts" (fun () ->
      assert_some "Latin" (Unicode_property.resolve_script "Latin");
      assert_some "Latn" (Unicode_property.resolve_script "Latn");
      assert_some "Greek" (Unicode_property.resolve_script "Greek");
      assert_some "Grek" (Unicode_property.resolve_script "Grek");
      assert_some "Cyrillic" (Unicode_property.resolve_script "Cyrillic");
      assert_some "Arabic" (Unicode_property.resolve_script "Arabic");
      assert_some "Han" (Unicode_property.resolve_script "Han");
      assert_some "Hiragana" (Unicode_property.resolve_script "Hiragana");
      assert_some "Katakana" (Unicode_property.resolve_script "Katakana"));

  test "Latin script test function" (fun () ->
      match Unicode_property.resolve_script "Latin" with
      | None -> failwith "Latin should resolve"
      | Some test_fn ->
          assert_true "A is Latin" (test_fn (uchar 0x41));
          assert_true "z is Latin" (test_fn (uchar 0x7A));
          (* Greek alpha is not Latin *)
          assert_false "alpha not Latin" (test_fn (uchar 0x03B1)));

  test "Greek script test function" (fun () ->
      match Unicode_property.resolve_script "Greek" with
      | None -> failwith "Greek should resolve"
      | Some test_fn ->
          assert_true "alpha is Greek" (test_fn (uchar 0x03B1));
          assert_true "omega is Greek" (test_fn (uchar 0x03C9));
          assert_false "A is not Greek" (test_fn (uchar 0x41)));

  test "unknown script returns None" (fun () ->
      assert_none "Klingon" (Unicode_property.resolve_script "Klingon"))

let test_script_extensions () =
  Printf.printf "\n=== Script Extensions Resolution ===\n";

  test "resolve Script_Extensions" (fun () ->
      assert_some "Latin" (Unicode_property.resolve_script_extensions "Latin");
      assert_some "Latn" (Unicode_property.resolve_script_extensions "Latn");
      assert_none "Bogus" (Unicode_property.resolve_script_extensions "Bogus"))

let test_combined_resolution () =
  Printf.printf "\n=== Combined Resolution ===\n";

  test "resolve_lone_value: binary property first" (fun () ->
      assert_some "ASCII" (Unicode_property.resolve_lone_value "ASCII");
      assert_some "Alphabetic"
        (Unicode_property.resolve_lone_value "Alphabetic"));

  test "resolve_lone_value: general category" (fun () ->
      assert_some "Letter" (Unicode_property.resolve_lone_value "Letter");
      assert_some "Number" (Unicode_property.resolve_lone_value "Number");
      assert_some "Lu" (Unicode_property.resolve_lone_value "Lu"));

  test "resolve_lone_value: script fallback" (fun () ->
      assert_some "Latin" (Unicode_property.resolve_lone_value "Latin");
      assert_some "Greek" (Unicode_property.resolve_lone_value "Greek"));

  test "resolve_lone_value: unknown" (fun () ->
      assert_none "Bogus" (Unicode_property.resolve_lone_value "Bogus"));

  test "resolve_property_value: General_Category" (fun () ->
      assert_some "gc=Letter"
        (Unicode_property.resolve_property_value ~name:"General_Category"
           ~value:"Letter");
      assert_some "gc=Lu"
        (Unicode_property.resolve_property_value ~name:"gc" ~value:"Lu"));

  test "resolve_property_value: Script" (fun () ->
      assert_some "Script=Latin"
        (Unicode_property.resolve_property_value ~name:"Script" ~value:"Latin");
      assert_some "sc=Greek"
        (Unicode_property.resolve_property_value ~name:"sc" ~value:"Greek"));

  test "resolve_property_value: Script_Extensions" (fun () ->
      assert_some "scx=Latin"
        (Unicode_property.resolve_property_value ~name:"Script_Extensions"
           ~value:"Latin");
      assert_some "scx=Latn"
        (Unicode_property.resolve_property_value ~name:"scx" ~value:"Latn"));

  test "resolve_property_value: unknown property name" (fun () ->
      assert_none "bogus"
        (Unicode_property.resolve_property_value ~name:"Bogus" ~value:"Latin"))

(* ================================================================== *)
(* Run all tests                                                        *)
(* ================================================================== *)

let () =
  Printf.printf "Unicode Tests\n";
  Printf.printf "=============\n";

  (* Core Unicode *)
  test_identifier_validation ();
  test_whitespace ();
  test_case_mapping ();
  test_case_folding ();
  test_normalization ();
  test_classification ();
  test_trimming ();

  (* Unicode Property *)
  test_general_category ();
  test_binary_property ();
  test_script ();
  test_script_extensions ();
  test_combined_resolution ();

  Printf.printf "\n=============\n";
  Printf.printf "Total: %d  Passed: %d  Failed: %d\n" !tests_run !tests_passed
    !tests_failed;
  if !tests_failed > 0 then exit 1
