(** Core Unicode operations for the JavaScript engine.

    Provides identifier validation, whitespace detection, case mapping, and
    normalization using the [uucp] and [uunf] pure-OCaml Unicode libraries.

    All operations work on UTF-8 encoded OCaml strings. *)

(* ================================================================== *)
(* Identifier Validation — ES2024 12.7                                 *)
(* ================================================================== *)

let is_id_start u = Uucp.Id.is_id_start u
let is_id_continue u = Uucp.Id.is_id_continue u

(** Validate a UTF-8 string as a JavaScript IdentifierName. An identifier must
    start with ID_Start or [$_], and continue with ID_Continue or [$] or ZWNJ
    (U+200C) or ZWJ (U+200D). *)
let is_valid_identifier s =
  if String.length s = 0 then false
  else
    let i = ref 0 in
    let max = String.length s - 1 in
    let first = ref true in
    let valid = ref true in
    while !i <= max && !valid do
      let dec = String.get_utf_8_uchar s !i in
      let u = Uchar.utf_decode_uchar dec in
      let cp = Uchar.to_int u in
      if !first then (
        first := false;
        if not (is_id_start u || cp = 0x24 (* $ *) || cp = 0x5F (* _ *)) then
          valid := false)
      else if
        not
          (is_id_continue u || cp = 0x24 || cp = 0x200C (* ZWNJ *)
         || cp = 0x200D (* ZWJ *))
      then valid := false;
      i := !i + Uchar.utf_decode_length dec
    done;
    !valid

(* ================================================================== *)
(* Whitespace — ES2024 12.2                                            *)
(* ================================================================== *)

(** ES2024 WhiteSpace: TAB, VT, FF, SP, NBSP, ZWNBSP, and any USP. *)
let is_white_space u =
  let cp = Uchar.to_int u in
  cp = 0x0009 (* TAB *) || cp = 0x000B
  (* VT *) || cp = 0x000C (* FF *)
  || cp = 0x0020 (* SP *) || cp = 0x00A0
  (* NBSP *) || cp = 0xFEFF (* ZWNBSP *)
  || Uucp.Gc.general_category u = `Zs

(** ES2024 LineTerminator: LF, CR, LS, PS. *)
let is_line_terminator u =
  let cp = Uchar.to_int u in
  cp = 0x000A (* LF *) || cp = 0x000D
  (* CR *) || cp = 0x2028 (* LS *)
  || cp = 0x2029 (* PS *)

(** ES2024 WhiteSpace or LineTerminator (used by String.prototype.trim). *)
let is_whitespace_or_line_terminator u =
  is_white_space u || is_line_terminator u

(* ================================================================== *)
(* Case Mapping — ES2024 22.1.3.27-28                                  *)
(* ================================================================== *)

(** Apply a character-level case mapping to a UTF-8 string. *)
let cmap_utf_8 cmap s =
  let buf = Buffer.create (String.length s * 2) in
  let i = ref 0 in
  let max = String.length s - 1 in
  while !i <= max do
    let dec = String.get_utf_8_uchar s !i in
    let u = Uchar.utf_decode_uchar dec in
    (match cmap u with
    | `Self -> Buffer.add_utf_8_uchar buf u
    | `Uchars us -> List.iter (Buffer.add_utf_8_uchar buf) us);
    i := !i + Uchar.utf_decode_length dec
  done;
  Buffer.contents buf

(** Unicode default case conversion to lowercase. Handles full case mappings
    (e.g., I -> i, SS -> ss for final sigma context is not implemented — this is
    locale-independent simple mapping). *)
let to_lower_case s = cmap_utf_8 Uucp.Case.Map.to_lower s

(** Unicode default case conversion to uppercase. Handles full case mappings
    (e.g., ß -> SS, fi -> FI). *)
let to_upper_case s = cmap_utf_8 Uucp.Case.Map.to_upper s

(** Unicode titlecase conversion. *)
let to_title_case s = cmap_utf_8 Uucp.Case.Map.to_title s

(* ================================================================== *)
(* Case Folding (for caseless matching)                                *)
(* ================================================================== *)

(** Simple case fold a code point. Returns the folded code point, or the input
    if it maps to itself. Used for RegExp case-insensitive matching. *)
let simple_case_fold u =
  match Uucp.Case.Fold.fold u with
  | `Self -> u
  | `Uchars [ u' ] -> u'
  | `Uchars _ -> u (* multi-char fold; simple fold returns first *)

(** Full case fold a UTF-8 string (for caseless matching). *)
let case_fold_utf_8 s = cmap_utf_8 Uucp.Case.Fold.fold s

(* ================================================================== *)
(* Normalization — ES2024 22.1.3.13                                    *)
(* ================================================================== *)

(** Normalize a UTF-8 string to one of the four Unicode normalization forms. *)
let normalize form s =
  let nf =
    match form with
    | `NFC -> `NFC
    | `NFD -> `NFD
    | `NFKC -> `NFKC
    | `NFKD -> `NFKD
  in
  Uunf_string.normalize_utf_8 nf s

(* ================================================================== *)
(* Character Classification                                            *)
(* ================================================================== *)

(** Unicode General Category. *)
let general_category u = Uucp.Gc.general_category u

let is_letter u =
  match Uucp.Gc.general_category u with
  | `Lu | `Ll | `Lt | `Lm | `Lo -> true
  | _ -> false

let is_digit u = Uucp.Gc.general_category u = `Nd
let is_alphabetic u = Uucp.Alpha.is_alphabetic u
let is_uppercase u = Uucp.Case.is_upper u
let is_lowercase u = Uucp.Case.is_lower u
let is_cased u = Uucp.Case.is_cased u

(* ================================================================== *)
(* String Trimming — Unicode-aware                                     *)
(* ================================================================== *)

(** Trim leading whitespace/line terminators from a UTF-8 string. *)
let trim_leading s =
  let len = String.length s in
  let i = ref 0 in
  let cont = ref true in
  while !i < len && !cont do
    let dec = String.get_utf_8_uchar s !i in
    let u = Uchar.utf_decode_uchar dec in
    if is_whitespace_or_line_terminator u then
      i := !i + Uchar.utf_decode_length dec
    else cont := false
  done;
  if !i = 0 then s else if !i >= len then "" else String.sub s !i (len - !i)

(** Trim trailing whitespace/line terminators from a UTF-8 string. *)
let trim_trailing s =
  let len = String.length s in
  if len = 0 then s
  else
    (* Find byte positions of all code point starts *)
    let starts = Array.make len 0 in
    let n = ref 0 in
    let i = ref 0 in
    while !i < len do
      starts.(!n) <- !i;
      incr n;
      let dec = String.get_utf_8_uchar s !i in
      i := !i + Uchar.utf_decode_length dec
    done;
    let num_cps = !n in
    (* Walk backwards from end *)
    let end_cp = ref num_cps in
    let cont = ref true in
    while !end_cp > 0 && !cont do
      let cp_start = starts.(!end_cp - 1) in
      let dec = String.get_utf_8_uchar s cp_start in
      let u = Uchar.utf_decode_uchar dec in
      if is_whitespace_or_line_terminator u then decr end_cp else cont := false
    done;
    if !end_cp = num_cps then s
    else if !end_cp = 0 then ""
    else
      let last_start = starts.(!end_cp - 1) in
      let last_dec = String.get_utf_8_uchar s last_start in
      let end_byte = last_start + Uchar.utf_decode_length last_dec in
      String.sub s 0 end_byte

(** Trim both leading and trailing whitespace/line terminators. *)
let trim s = trim_leading (trim_trailing s)
