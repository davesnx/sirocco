(** Tests for the regexp engine: parser, compiler, and matcher. *)

open Base
open Engine_regexp

let pass_count = ref 0
let fail_count = ref 0

let assert_equal ~label expected actual =
  if String.equal expected actual then Int.incr pass_count
  else (
    Int.incr fail_count;
    Stdlib.Printf.printf "FAIL [%s]: expected %s, got %s\n" label expected
      actual)

let assert_true ~label cond =
  if cond then Int.incr pass_count
  else (
    Int.incr fail_count;
    Stdlib.Printf.printf "FAIL [%s]: expected true\n" label)

let _assert_false ~label cond =
  if not cond then Int.incr pass_count
  else (
    Int.incr fail_count;
    Stdlib.Printf.printf "FAIL [%s]: expected false\n" label)

let assert_none ~label opt =
  match opt with
  | None -> Int.incr pass_count
  | Some _ ->
      Int.incr fail_count;
      Stdlib.Printf.printf "FAIL [%s]: expected None\n" label

let assert_capture ~label (result : Regexp_matcher.match_result) group_idx
    expected_start expected_end =
  match result.captures.(group_idx) with
  | Some c ->
      if c.cap_start = expected_start && c.cap_end = expected_end then
        Int.incr pass_count
      else (
        Int.incr fail_count;
        Stdlib.Printf.printf
          "FAIL [%s]: group %d expected (%d,%d) got (%d,%d)\n" label group_idx
          expected_start expected_end c.cap_start c.cap_end)
  | None ->
      Int.incr fail_count;
      Stdlib.Printf.printf "FAIL [%s]: group %d expected (%d,%d) got None\n"
        label group_idx expected_start expected_end

let assert_capture_none ~label (result : Regexp_matcher.match_result) group_idx
    =
  match result.captures.(group_idx) with
  | None -> Int.incr pass_count
  | Some c ->
      Int.incr fail_count;
      Stdlib.Printf.printf "FAIL [%s]: group %d expected None got (%d,%d)\n"
        label group_idx c.cap_start c.cap_end

(* Helper: exec and return match_result option *)
let exec ?(flags = "") ~pattern ~input ?(start = 0) () =
  Regexp_matcher.exec ~pattern ~flags ~input ~start_index:start

(* ================================================================== *)
(* Parser tests                                                         *)
(* ================================================================== *)

let test_parser () =
  (* Basic parsing doesn't throw *)
  let _r = Regexp_parser.parse ~pattern:"abc" ~flags_str:"" in
  assert_true ~label:"parse abc" true;

  let _r = Regexp_parser.parse ~pattern:"a|b|c" ~flags_str:"" in
  assert_true ~label:"parse a|b|c" true;

  let _r = Regexp_parser.parse ~pattern:"[a-z]" ~flags_str:"" in
  assert_true ~label:"parse [a-z]" true;

  let _r = Regexp_parser.parse ~pattern:"(foo)(bar)" ~flags_str:"" in
  assert_true ~label:"parse groups" true;
  assert_equal ~label:"parse groups capture_count" "2"
    (Int.to_string _r.re_capture_count);

  let _r = Regexp_parser.parse ~pattern:"(?:foo)" ~flags_str:"" in
  assert_equal ~label:"parse non-capturing" "0"
    (Int.to_string _r.re_capture_count);

  let _r = Regexp_parser.parse ~pattern:"(?<name>x)" ~flags_str:"" in
  assert_equal ~label:"parse named group" "1"
    (Int.to_string _r.re_capture_count);
  assert_equal ~label:"parse named group name" "name"
    (let n, _ = List.hd_exn _r.re_group_names in
     n);

  let _r = Regexp_parser.parse ~pattern:"a*b+c?d{2,5}" ~flags_str:"" in
  assert_true ~label:"parse quantifiers" true;

  (* Flags parsing *)
  let _r = Regexp_parser.parse ~pattern:"." ~flags_str:"gims" in
  assert_true ~label:"parse flags gims" true;

  (* Escape sequences *)
  let _r = Regexp_parser.parse ~pattern:"\\d\\w\\s" ~flags_str:"" in
  assert_true ~label:"parse escape sequences" true;

  (* Assertions *)
  let _r = Regexp_parser.parse ~pattern:"^foo$" ~flags_str:"" in
  assert_true ~label:"parse assertions" true;

  let _r = Regexp_parser.parse ~pattern:"\\bword\\B" ~flags_str:"" in
  assert_true ~label:"parse word boundary" true;

  (* Lookaround *)
  let _r =
    Regexp_parser.parse ~pattern:"(?=foo)(?!bar)(?<=baz)(?<!qux)" ~flags_str:""
  in
  assert_true ~label:"parse lookaround" true;

  (* Backreference *)
  let _r = Regexp_parser.parse ~pattern:"(a)\\1" ~flags_str:"" in
  assert_true ~label:"parse backreference" true

(* ================================================================== *)
(* Matcher end-to-end tests                                             *)
(* ================================================================== *)

let test_basic_literals () =
  let r = exec ~pattern:"abc" ~input:"xabcx" () in
  assert_true ~label:"basic literal match" (Option.is_some r);
  assert_capture ~label:"basic literal" (Option.value_exn r) 0 1 4;

  let r = exec ~pattern:"abc" ~input:"xyz" () in
  assert_none ~label:"basic literal no match" r;

  let r = exec ~pattern:"" ~input:"abc" () in
  assert_true ~label:"empty pattern matches" (Option.is_some r);
  assert_capture ~label:"empty pattern" (Option.value_exn r) 0 0 0

let test_alternation () =
  let r = exec ~pattern:"foo|bar" ~input:"bar" () in
  assert_true ~label:"alternation bar" (Option.is_some r);
  assert_capture ~label:"alternation bar match" (Option.value_exn r) 0 0 3;

  let r = exec ~pattern:"foo|bar" ~input:"foo" () in
  assert_true ~label:"alternation foo" (Option.is_some r);
  assert_capture ~label:"alternation foo match" (Option.value_exn r) 0 0 3;

  let r = exec ~pattern:"a|b|c" ~input:"c" () in
  assert_true ~label:"alternation c" (Option.is_some r)

let test_char_classes () =
  let r = exec ~pattern:"[abc]" ~input:"b" () in
  assert_true ~label:"char class [abc]" (Option.is_some r);

  let r = exec ~pattern:"[a-z]" ~input:"m" () in
  assert_true ~label:"char class [a-z]" (Option.is_some r);

  let r = exec ~pattern:"[a-z]" ~input:"M" () in
  assert_none ~label:"char class [a-z] no match M" r;

  let r = exec ~pattern:"[^abc]" ~input:"d" () in
  assert_true ~label:"inverted class [^abc]" (Option.is_some r);

  let r = exec ~pattern:"[^abc]" ~input:"a" () in
  assert_none ~label:"inverted class [^abc] no match" r

let test_predefined_classes () =
  let r = exec ~pattern:"\\d" ~input:"5" () in
  assert_true ~label:"\\d matches digit" (Option.is_some r);

  let r = exec ~pattern:"\\d" ~input:"a" () in
  assert_none ~label:"\\d no match letter" r;

  let r = exec ~pattern:"\\D" ~input:"a" () in
  assert_true ~label:"\\D matches non-digit" (Option.is_some r);

  let r = exec ~pattern:"\\w" ~input:"x" () in
  assert_true ~label:"\\w matches word" (Option.is_some r);

  let r = exec ~pattern:"\\w" ~input:" " () in
  assert_none ~label:"\\w no match space" r;

  let r = exec ~pattern:"\\s" ~input:" " () in
  assert_true ~label:"\\s matches space" (Option.is_some r);

  let r = exec ~pattern:"\\s" ~input:"a" () in
  assert_none ~label:"\\s no match letter" r

let test_quantifiers () =
  let r = exec ~pattern:"a*" ~input:"aaa" () in
  assert_true ~label:"a* matches" (Option.is_some r);
  assert_capture ~label:"a* full" (Option.value_exn r) 0 0 3;

  let r = exec ~pattern:"a+" ~input:"aaa" () in
  assert_true ~label:"a+ matches" (Option.is_some r);
  assert_capture ~label:"a+ full" (Option.value_exn r) 0 0 3;

  let r = exec ~pattern:"a+" ~input:"bbb" () in
  assert_none ~label:"a+ no match" r;

  let r = exec ~pattern:"a?" ~input:"a" () in
  assert_true ~label:"a? matches" (Option.is_some r);
  assert_capture ~label:"a? full" (Option.value_exn r) 0 0 1;

  let r = exec ~pattern:"a{2,4}" ~input:"aaaa" () in
  assert_true ~label:"a{2,4} matches" (Option.is_some r);
  assert_capture ~label:"a{2,4} full" (Option.value_exn r) 0 0 4;

  let r = exec ~pattern:"a{2}" ~input:"aa" () in
  assert_true ~label:"a{2} matches" (Option.is_some r);
  assert_capture ~label:"a{2} full" (Option.value_exn r) 0 0 2;

  let r = exec ~pattern:"a{2}" ~input:"a" () in
  assert_none ~label:"a{2} no match" r

let test_lazy_quantifiers () =
  let r = exec ~pattern:"a*?" ~input:"aaa" () in
  assert_true ~label:"a*? matches" (Option.is_some r);
  assert_capture ~label:"a*? lazy" (Option.value_exn r) 0 0 0;

  let r = exec ~pattern:"a+?" ~input:"aaa" () in
  assert_true ~label:"a+? matches" (Option.is_some r);
  assert_capture ~label:"a+? lazy" (Option.value_exn r) 0 0 1

let test_wildcards () =
  let r = exec ~pattern:"a.c" ~input:"abc" () in
  assert_true ~label:"a.c matches abc" (Option.is_some r);

  let r = exec ~pattern:"a.c" ~input:"a\nc" () in
  assert_none ~label:"a.c no match newline" r;

  let r = exec ~pattern:"a.c" ~flags:"s" ~input:"a\nc" () in
  assert_true ~label:"a.c dotAll matches newline" (Option.is_some r)

let test_groups () =
  let r = exec ~pattern:"(ab)(cd)" ~input:"abcd" () in
  assert_true ~label:"groups match" (Option.is_some r);
  let m = Option.value_exn r in
  assert_capture ~label:"group 0" m 0 0 4;
  assert_capture ~label:"group 1" m 1 0 2;
  assert_capture ~label:"group 2" m 2 2 4;

  let r = exec ~pattern:"(?:ab)(cd)" ~input:"abcd" () in
  assert_true ~label:"non-capturing" (Option.is_some r);
  let m = Option.value_exn r in
  assert_capture ~label:"nc group 0" m 0 0 4;
  assert_capture ~label:"nc group 1" m 1 2 4

let test_assertions () =
  let r = exec ~pattern:"^abc" ~input:"abc" () in
  assert_true ~label:"^abc at start" (Option.is_some r);

  let r = exec ~pattern:"^abc" ~input:"xabc" () in
  assert_none ~label:"^abc not at start" r;

  let r = exec ~pattern:"abc$" ~input:"abc" () in
  assert_true ~label:"abc$ at end" (Option.is_some r);

  let r = exec ~pattern:"abc$" ~input:"abcx" () in
  assert_none ~label:"abc$ not at end" r;

  (* Multiline *)
  let r = exec ~pattern:"^b" ~flags:"m" ~input:"a\nb" () in
  assert_true ~label:"^b multiline" (Option.is_some r)

let test_backreferences () =
  let r = exec ~pattern:"(a)\\1" ~input:"aa" () in
  assert_true ~label:"backreference \\1" (Option.is_some r);

  let r = exec ~pattern:"(a)\\1" ~input:"ab" () in
  assert_none ~label:"backreference \\1 no match" r;

  let r = exec ~pattern:"(ab)\\1" ~input:"abab" () in
  assert_true ~label:"backreference \\1 longer" (Option.is_some r);
  assert_capture ~label:"backref full" (Option.value_exn r) 0 0 4

let test_lookahead () =
  let r = exec ~pattern:"foo(?=bar)" ~input:"foobar" () in
  assert_true ~label:"positive lookahead" (Option.is_some r);
  assert_capture ~label:"lookahead no consume" (Option.value_exn r) 0 0 3;

  let r = exec ~pattern:"foo(?=bar)" ~input:"foobaz" () in
  assert_none ~label:"positive lookahead no match" r;

  let r = exec ~pattern:"foo(?!bar)" ~input:"foobaz" () in
  assert_true ~label:"negative lookahead" (Option.is_some r);

  let r = exec ~pattern:"foo(?!bar)" ~input:"foobar" () in
  assert_none ~label:"negative lookahead no match" r

let test_lookbehind () =
  let r = exec ~pattern:"(?<=foo)bar" ~input:"foobar" () in
  assert_true ~label:"positive lookbehind" (Option.is_some r);
  assert_capture ~label:"lookbehind" (Option.value_exn r) 0 3 6;

  let r = exec ~pattern:"(?<=foo)bar" ~input:"xxxbar" () in
  assert_none ~label:"positive lookbehind no match" r;

  let r = exec ~pattern:"(?<!foo)bar" ~input:"xxxbar" () in
  assert_true ~label:"negative lookbehind" (Option.is_some r);

  let r = exec ~pattern:"(?<!foo)bar" ~input:"foobar" () in
  assert_none ~label:"negative lookbehind no match" r

let test_sticky () =
  (* Sticky: must match at start_index *)
  let r = exec ~pattern:"abc" ~flags:"y" ~input:"xabc" ~start:0 () in
  assert_none ~label:"sticky no match at 0" r;

  let r = exec ~pattern:"abc" ~flags:"y" ~input:"xabc" ~start:1 () in
  assert_true ~label:"sticky match at 1" (Option.is_some r)

let test_complex_patterns () =
  (* Email-like pattern *)
  let r = exec ~pattern:"[a-z]+@[a-z]+\\.[a-z]+" ~input:"test@foo.com" () in
  assert_true ~label:"email-like" (Option.is_some r);
  assert_capture ~label:"email-like match" (Option.value_exn r) 0 0 12;

  (* Nested groups *)
  let r = exec ~pattern:"((a)(b))" ~input:"ab" () in
  assert_true ~label:"nested groups" (Option.is_some r);
  let m = Option.value_exn r in
  assert_capture ~label:"nested g0" m 0 0 2;
  assert_capture ~label:"nested g1" m 1 0 2;
  assert_capture ~label:"nested g2" m 2 0 1;
  assert_capture ~label:"nested g3" m 3 1 2;

  (* Optional group *)
  let r = exec ~pattern:"a(b)?c" ~input:"ac" () in
  assert_true ~label:"optional group" (Option.is_some r);
  let m = Option.value_exn r in
  assert_capture ~label:"opt g0" m 0 0 2;
  assert_capture_none ~label:"opt g1 none" m 1;

  (* Alternation in group *)
  let r = exec ~pattern:"(foo|bar)baz" ~input:"barbaz" () in
  assert_true ~label:"alt in group" (Option.is_some r);
  let m = Option.value_exn r in
  assert_capture ~label:"alt g0" m 0 0 6;
  assert_capture ~label:"alt g1" m 1 0 3

let test_escape_sequences () =
  let r = exec ~pattern:"\\n" ~input:"\n" () in
  assert_true ~label:"\\n matches newline" (Option.is_some r);

  let r = exec ~pattern:"\\t" ~input:"\t" () in
  assert_true ~label:"\\t matches tab" (Option.is_some r);

  let r = exec ~pattern:"\\." ~input:"." () in
  assert_true ~label:"\\. matches literal dot" (Option.is_some r);

  let r = exec ~pattern:"\\." ~input:"a" () in
  assert_none ~label:"\\. no match letter" r

let test_word_boundary () =
  let r = exec ~pattern:"\\bfoo\\b" ~input:"foo bar" () in
  assert_true ~label:"\\b word boundary" (Option.is_some r);
  assert_capture ~label:"\\b match" (Option.value_exn r) 0 0 3;

  let r = exec ~pattern:"\\bfoo\\b" ~input:"afoo bar" () in
  assert_none ~label:"\\b no match embedded" r

let test_disassembler () =
  let regexp = Regexp_parser.parse ~pattern:"abc" ~flags_str:"" in
  let compiled = Regexp_compiler.compile regexp ~escaped_pattern_source:"abc" in
  let dis = Compiled_regexp.disassemble compiled in
  assert_true ~label:"disassemble not empty" (String.length dis > 0)

(* ================================================================== *)
(* Run all tests                                                        *)
(* ================================================================== *)

(* ================================================================== *)
(* Unicode property escapes (\p{} / \P{})                               *)
(* ================================================================== *)

let test_unicode_properties () =
  (* \p{ASCII} matches ASCII characters *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{ASCII}" ~flags:"u" ~input:"A"
      ~start_index:0
  in
  assert_true ~label:"\\p{ASCII} matches 'A'" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"\\p{ASCII}" ~flags:"u" ~input:"z"
      ~start_index:0
  in
  assert_true ~label:"\\p{ASCII} matches 'z'" (Option.is_some r);

  (* \p{Letter} matches letters *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{Letter}" ~flags:"u" ~input:"A"
      ~start_index:0
  in
  assert_true ~label:"\\p{Letter} matches 'A'" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"\\p{Letter}" ~flags:"u" ~input:"0"
      ~start_index:0
  in
  assert_none ~label:"\\p{Letter} does not match '0'" r;

  (* \p{L} short form *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{L}" ~flags:"u" ~input:"x" ~start_index:0
  in
  assert_true ~label:"\\p{L} matches 'x'" (Option.is_some r);

  (* \P{Letter} = not Letter *)
  let r =
    Regexp_matcher.exec ~pattern:"\\P{Letter}" ~flags:"u" ~input:"0"
      ~start_index:0
  in
  assert_true ~label:"\\P{Letter} matches '0'" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"\\P{Letter}" ~flags:"u" ~input:"A"
      ~start_index:0
  in
  assert_none ~label:"\\P{Letter} does not match 'A'" r;

  (* \p{Number} *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{Number}" ~flags:"u" ~input:"5"
      ~start_index:0
  in
  assert_true ~label:"\\p{Number} matches '5'" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"\\p{Number}" ~flags:"u" ~input:"A"
      ~start_index:0
  in
  assert_none ~label:"\\p{Number} does not match 'A'" r;

  (* \p{Nd} = Decimal_Number *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{Nd}" ~flags:"u" ~input:"7" ~start_index:0
  in
  assert_true ~label:"\\p{Nd} matches '7'" (Option.is_some r);

  (* \p{White_Space} *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{White_Space}" ~flags:"u" ~input:" "
      ~start_index:0
  in
  assert_true ~label:"\\p{White_Space} matches ' '" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"\\p{White_Space}" ~flags:"u" ~input:"A"
      ~start_index:0
  in
  assert_none ~label:"\\p{White_Space} does not match 'A'" r;

  (* \p{Alphabetic} *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{Alphabetic}" ~flags:"u" ~input:"Z"
      ~start_index:0
  in
  assert_true ~label:"\\p{Alphabetic} matches 'Z'" (Option.is_some r);

  (* Property=Value syntax: \p{General_Category=Letter} *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{General_Category=Letter}" ~flags:"u"
      ~input:"M" ~start_index:0
  in
  assert_true ~label:"\\p{General_Category=Letter} matches 'M'"
    (Option.is_some r);

  (* Property=Value: \p{gc=Nd} *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{gc=Nd}" ~flags:"u" ~input:"3"
      ~start_index:0
  in
  assert_true ~label:"\\p{gc=Nd} matches '3'" (Option.is_some r);

  (* \p{Script=Latin} *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{Script=Latin}" ~flags:"u" ~input:"A"
      ~start_index:0
  in
  assert_true ~label:"\\p{Script=Latin} matches 'A'" (Option.is_some r);

  (* Pattern with \p{} in context *)
  let r =
    Regexp_matcher.exec ~pattern:"^\\p{L}+$" ~flags:"u" ~input:"Hello"
      ~start_index:0
  in
  assert_true ~label:"^\\p{L}+$ matches 'Hello'" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"^\\p{L}+$" ~flags:"u" ~input:"Hello123"
      ~start_index:0
  in
  assert_none ~label:"^\\p{L}+$ does not match 'Hello123'" r;

  (* Mixed: \p{L} and \p{Nd} alternation *)
  let r =
    Regexp_matcher.exec ~pattern:"^[\\p{L}\\p{Nd}]+$" ~flags:"u" ~input:"abc123"
      ~start_index:0
  in
  assert_true ~label:"[\\p{L}\\p{Nd}]+ matches 'abc123'" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"^[\\p{L}\\p{Nd}]+$" ~flags:"u"
      ~input:"abc 123" ~start_index:0
  in
  assert_none ~label:"[\\p{L}\\p{Nd}]+ does not match 'abc 123'" r;

  (* In non-unicode mode, \p is identity escape *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p" ~flags:"" ~input:"p" ~start_index:0
  in
  assert_true ~label:"\\p without u flag matches literal 'p'" (Option.is_some r);

  (* \p{Hex_Digit} *)
  let r =
    Regexp_matcher.exec ~pattern:"^\\p{Hex_Digit}+$" ~flags:"u"
      ~input:"0123456789abcdefABCDEF" ~start_index:0
  in
  assert_true ~label:"\\p{Hex_Digit} matches hex chars" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"\\p{Hex_Digit}" ~flags:"u" ~input:"G"
      ~start_index:0
  in
  assert_none ~label:"\\p{Hex_Digit} does not match 'G'" r;

  (* \p{Uppercase} / \p{Lowercase} *)
  let r =
    Regexp_matcher.exec ~pattern:"\\p{Uppercase}" ~flags:"u" ~input:"A"
      ~start_index:0
  in
  assert_true ~label:"\\p{Uppercase} matches 'A'" (Option.is_some r);

  let r =
    Regexp_matcher.exec ~pattern:"\\p{Lowercase}" ~flags:"u" ~input:"a"
      ~start_index:0
  in
  assert_true ~label:"\\p{Lowercase} matches 'a'" (Option.is_some r)

let () =
  test_parser ();
  test_basic_literals ();
  test_alternation ();
  test_char_classes ();
  test_predefined_classes ();
  test_quantifiers ();
  test_lazy_quantifiers ();
  test_wildcards ();
  test_groups ();
  test_assertions ();
  test_backreferences ();
  test_lookahead ();
  test_lookbehind ();
  test_sticky ();
  test_complex_patterns ();
  test_escape_sequences ();
  test_word_boundary ();
  test_disassembler ();
  test_unicode_properties ();
  Stdlib.Printf.printf "\nRegexp tests: %d passed, %d failed (total %d)\n"
    !pass_count !fail_count
    (!pass_count + !fail_count);
  if !fail_count > 0 then Stdlib.exit 1
