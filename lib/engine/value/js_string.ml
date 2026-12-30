(** JavaScript string representation — WTF-8 internal encoding with UTF-16
    semantics.

    Internal representation:
    - [bytes]: WTF-8 encoded string data (superset of UTF-8 that allows unpaired
      surrogates)
    - [utf16_len]: cached UTF-16 code unit count (JavaScript's .length),
      computed lazily

    WTF-8 encoding of unpaired surrogates:
    - High surrogate (U+D800..U+DBFF): 3 bytes: ED A0 80 .. ED AF BF
    - Low surrogate (U+DC00..U+DFFF): 3 bytes: ED B0 80 .. ED BF BF Paired
      surrogates are encoded as the combined code point (4-byte UTF-8). *)

type t = { bytes : string; mutable utf16_len : int (* -1 = not yet computed *) }

(* --- WTF-8 decoding helpers --- *)

(** Decode one code point from WTF-8 at byte offset [i]. Returns (code_point,
    byte_count). *)
let decode_at bytes i =
  let len = String.length bytes in
  let b0 = Char.code (String.unsafe_get bytes i) in
  if b0 < 0x80 then (b0, 1)
  else if b0 < 0xC0 then
    (* Continuation byte — malformed, treat as replacement *)
    (0xFFFD, 1)
  else if b0 < 0xE0 then
    if i + 1 < len then
      let b1 = Char.code (String.unsafe_get bytes (i + 1)) in
      let cp = ((b0 land 0x1F) lsl 6) lor (b1 land 0x3F) in
      (cp, 2)
    else (0xFFFD, 1)
  else if b0 < 0xF0 then
    if i + 2 < len then
      let b1 = Char.code (String.unsafe_get bytes (i + 1)) in
      let b2 = Char.code (String.unsafe_get bytes (i + 2)) in
      let cp =
        ((b0 land 0x0F) lsl 12) lor ((b1 land 0x3F) lsl 6) lor (b2 land 0x3F)
      in
      (cp, 3)
    else (0xFFFD, 1)
  else if i + 3 < len then
    let b1 = Char.code (String.unsafe_get bytes (i + 1)) in
    let b2 = Char.code (String.unsafe_get bytes (i + 2)) in
    let b3 = Char.code (String.unsafe_get bytes (i + 3)) in
    let cp =
      ((b0 land 0x07) lsl 18)
      lor ((b1 land 0x3F) lsl 12)
      lor ((b2 land 0x3F) lsl 6)
      lor (b3 land 0x3F)
    in
    (cp, 4)
  else (0xFFFD, 1)

(** Is this code point a surrogate? *)
let is_surrogate cp = cp >= 0xD800 && cp <= 0xDFFF

let is_high_surrogate cp = cp >= 0xD800 && cp <= 0xDBFF
let is_low_surrogate cp = cp >= 0xDC00 && cp <= 0xDFFF

(** UTF-16 code unit count for a single code point. *)
let utf16_units_of_code_point cp = if cp >= 0x10000 then 2 else 1

(** Compute the UTF-16 length (in code units) of a WTF-8 string. *)
let compute_utf16_length bytes =
  let len = String.length bytes in
  let count = ref 0 in
  let i = ref 0 in
  while !i < len do
    let cp, byte_count = decode_at bytes !i in
    count := !count + utf16_units_of_code_point cp;
    i := !i + byte_count
  done;
  !count

(** Encode a code point as WTF-8 into a buffer. *)
let encode_code_point buf cp =
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then (
    Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
  else if cp < 0x10000 then (
    Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
  else (
    Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))

(* --- UTF-16 index <-> byte offset mapping --- *)

(** Find the byte offset for a given UTF-16 index. Returns the byte offset and
    the remaining UTF-16 index (should be 0). *)
let byte_offset_of_utf16_index bytes utf16_idx =
  let len = String.length bytes in
  let remaining = ref utf16_idx in
  let i = ref 0 in
  while !remaining > 0 && !i < len do
    let cp, byte_count = decode_at bytes !i in
    let units = utf16_units_of_code_point cp in
    remaining := !remaining - units;
    i := !i + byte_count
  done;
  !i

(* --- Build a UTF-16 code unit array for indexed access --- *)

(** Build array of (utf16_index -> code_unit) for the string. Used when random
    access by UTF-16 index is needed. *)
let build_code_unit_array t =
  let utf16_len = compute_utf16_length t.bytes in
  let arr = Array.make utf16_len 0 in
  let byte_len = String.length t.bytes in
  let i = ref 0 in
  let idx = ref 0 in
  while !i < byte_len do
    let cp, byte_count = decode_at t.bytes !i in
    if cp >= 0x10000 then (
      (* Surrogate pair *)
      let cp' = cp - 0x10000 in
      arr.(!idx) <- 0xD800 lor (cp' lsr 10);
      arr.(!idx + 1) <- 0xDC00 lor (cp' land 0x3FF);
      idx := !idx + 2)
    else (
      arr.(!idx) <- cp;
      idx := !idx + 1);
    i := !i + byte_count
  done;
  arr

(* --- Public API --- *)

let empty = { bytes = ""; utf16_len = 0 }

let ensure_utf16_len t =
  if t.utf16_len < 0 then t.utf16_len <- compute_utf16_length t.bytes;
  t.utf16_len

let of_string s =
  (* UTF-8 is a subset of WTF-8 (no unpaired surrogates) *)
  { bytes = s; utf16_len = -1 }

let of_wtf8_unsafe s = { bytes = s; utf16_len = -1 }

let from_code_units units =
  let buf = Buffer.create (Array.length units) in
  let len = Array.length units in
  let i = ref 0 in
  while !i < len do
    let cu = units.(!i) in
    if is_high_surrogate cu && !i + 1 < len && is_low_surrogate units.(!i + 1)
    then (
      (* Paired surrogates -> single code point *)
      let hi = cu in
      let lo = units.(!i + 1) in
      let cp = 0x10000 + ((hi - 0xD800) lsl 10) + (lo - 0xDC00) in
      encode_code_point buf cp;
      i := !i + 2)
    else (
      (* Regular code unit or unpaired surrogate *)
      encode_code_point buf cu;
      i := !i + 1)
  done;
  { bytes = Buffer.contents buf; utf16_len = len }

let of_code_point cp =
  let buf = Buffer.create 4 in
  encode_code_point buf cp;
  let utf16_len = utf16_units_of_code_point cp in
  { bytes = Buffer.contents buf; utf16_len }

let length t = ensure_utf16_len t
let byte_length t = String.length t.bytes
let is_empty t = String.length t.bytes = 0

let char_at t i =
  let len = length t in
  if i < 0 || i >= len then
    invalid_arg
      (Printf.sprintf "Js_string.char_at: index %d out of bounds (length %d)" i
         len);
  let arr = build_code_unit_array t in
  arr.(i)

let code_point_at t i =
  let len = length t in
  if i < 0 || i >= len then
    invalid_arg
      (Printf.sprintf
         "Js_string.code_point_at: index %d out of bounds (length %d)" i len);
  let arr = build_code_unit_array t in
  let cu = arr.(i) in
  if is_high_surrogate cu && i + 1 < len && is_low_surrogate arr.(i + 1) then
    0x10000 + ((cu - 0xD800) lsl 10) + (arr.(i + 1) - 0xDC00)
  else cu

let concat a b =
  if is_empty a then b
  else if is_empty b then a
  else
    let bytes = a.bytes ^ b.bytes in
    let utf16_len =
      if a.utf16_len >= 0 && b.utf16_len >= 0 then a.utf16_len + b.utf16_len
      else -1
    in
    { bytes; utf16_len }

let substring t start end_ =
  let len = length t in
  let start = max 0 (min start len) in
  let end_ = max 0 (min end_ len) in
  if start >= end_ then empty
  else if start = 0 && end_ = len then t
  else
    let byte_start = byte_offset_of_utf16_index t.bytes start in
    let byte_end = byte_offset_of_utf16_index t.bytes end_ in
    let bytes = String.sub t.bytes byte_start (byte_end - byte_start) in
    { bytes; utf16_len = end_ - start }

let index_of haystack needle from_index =
  let h_len = length haystack in
  let n_len = length needle in
  if n_len = 0 then Some (min from_index h_len)
  else if from_index + n_len > h_len then None
  else
    (* Build code unit arrays for comparison *)
    let h_arr = build_code_unit_array haystack in
    let n_arr = build_code_unit_array needle in
    let found = ref None in
    let i = ref from_index in
    while !found = None && !i + n_len <= h_len do
      let matches = ref true in
      let j = ref 0 in
      while !matches && !j < n_len do
        if h_arr.(!i + !j) <> n_arr.(!j) then matches := false;
        incr j
      done;
      if !matches then found := Some !i;
      incr i
    done;
    !found

let last_index_of haystack needle from_index =
  let h_len = length haystack in
  let n_len = length needle in
  if n_len = 0 then Some (min from_index h_len)
  else
    let h_arr = build_code_unit_array haystack in
    let n_arr = build_code_unit_array needle in
    let found = ref None in
    let start = min from_index (h_len - n_len) in
    let i = ref start in
    while !found = None && !i >= 0 do
      let matches = ref true in
      let j = ref 0 in
      while !matches && !j < n_len do
        if h_arr.(!i + !j) <> n_arr.(!j) then matches := false;
        incr j
      done;
      if !matches then found := Some !i;
      decr i
    done;
    !found

let repeat t n =
  if n <= 0 || is_empty t then empty
  else if n = 1 then t
  else
    let buf = Buffer.create (String.length t.bytes * n) in
    for _ = 1 to n do
      Buffer.add_string buf t.bytes
    done;
    let utf16_len = if t.utf16_len >= 0 then t.utf16_len * n else -1 in
    { bytes = Buffer.contents buf; utf16_len }

(* Whitespace characters for trim — ES2024 matches these: *)
let is_whitespace cp =
  cp = 0x0009 (* TAB *) || cp = 0x000A
  (* LF *) || cp = 0x000B (* VT *)
  || cp = 0x000C (* FF *) || cp = 0x000D
  (* CR *) || cp = 0x0020 (* SPACE *)
  || cp = 0x00A0 (* NBSP *)
  || cp = 0x1680 (* OGHAM SPACE MARK *)
  || (cp >= 0x2000 && cp <= 0x200A) (* EN QUAD .. HAIR SPACE *)
  || cp = 0x2028 (* LINE SEPARATOR *)
  || cp = 0x2029 (* PARAGRAPH SEPARATOR *)
  || cp = 0x202F (* NARROW NO-BREAK SPACE *)
  || cp = 0x205F (* MEDIUM MATHEMATICAL SPACE *)
  || cp = 0x3000 (* IDEOGRAPHIC SPACE *)
  || cp = 0xFEFF (* BOM *)

let trim_start t =
  let byte_len = String.length t.bytes in
  let i = ref 0 in
  let trimmed_units = ref 0 in
  let continue = ref true in
  while !continue && !i < byte_len do
    let cp, byte_count = decode_at t.bytes !i in
    if is_whitespace cp then (
      i := !i + byte_count;
      trimmed_units := !trimmed_units + utf16_units_of_code_point cp)
    else continue := false
  done;
  if !i = 0 then t
  else if !i >= byte_len then empty
  else
    let bytes = String.sub t.bytes !i (byte_len - !i) in
    let utf16_len =
      if t.utf16_len >= 0 then t.utf16_len - !trimmed_units else -1
    in
    { bytes; utf16_len }

let trim_end t =
  (* Walk backwards from the end *)
  let byte_len = String.length t.bytes in
  if byte_len = 0 then t
  else
    (* Build code point list with byte ranges *)
    let cps = ref [] in
    let i = ref 0 in
    while !i < byte_len do
      let cp, byte_count = decode_at t.bytes !i in
      cps := (cp, !i, byte_count) :: !cps;
      i := !i + byte_count
    done;
    (* Walk from the end, skipping whitespace *)
    let trimmed_units = ref 0 in
    let end_byte = ref byte_len in
    let continue = ref true in
    let remaining = ref !cps in
    while !continue do
      match !remaining with
      | [] -> continue := false
      | (cp, byte_off, _byte_count) :: rest ->
          if is_whitespace cp then (
            end_byte := byte_off;
            trimmed_units := !trimmed_units + utf16_units_of_code_point cp;
            remaining := rest)
          else continue := false
    done;
    if !end_byte = byte_len then t
    else if !end_byte = 0 then empty
    else
      let bytes = String.sub t.bytes 0 !end_byte in
      let utf16_len =
        if t.utf16_len >= 0 then t.utf16_len - !trimmed_units else -1
      in
      { bytes; utf16_len }

let trim t = trim_start (trim_end t)

(* Case conversion — operates on code points.
   For now, use ASCII-only fast path + Unicode-aware slow path via Char mapping.
   Full Unicode case mapping (with locale) will come in Phase 5 with Intl. *)

let to_uppercase t =
  let byte_len = String.length t.bytes in
  let buf = Buffer.create byte_len in
  let i = ref 0 in
  while !i < byte_len do
    let cp, byte_count = decode_at t.bytes !i in
    let upper_cp =
      if cp >= 0x61 && cp <= 0x7A then cp - 0x20 (* a-z -> A-Z *)
      else if cp >= 0xE0 && cp <= 0xFE && cp <> 0xF7 then
        cp - 0x20 (* Latin-1 lowercase *)
      else cp (* Leave others unchanged for now — full Unicode in Phase 5 *)
    in
    encode_code_point buf upper_cp;
    i := !i + byte_count
  done;
  { bytes = Buffer.contents buf; utf16_len = t.utf16_len }

let to_lowercase t =
  let byte_len = String.length t.bytes in
  let buf = Buffer.create byte_len in
  let i = ref 0 in
  while !i < byte_len do
    let cp, byte_count = decode_at t.bytes !i in
    let lower_cp =
      if cp >= 0x41 && cp <= 0x5A then cp + 0x20 (* A-Z -> a-z *)
      else if cp >= 0xC0 && cp <= 0xDE && cp <> 0xD7 then
        cp + 0x20 (* Latin-1 uppercase *)
      else cp (* Leave others unchanged for now — full Unicode in Phase 5 *)
    in
    encode_code_point buf lower_cp;
    i := !i + byte_count
  done;
  { bytes = Buffer.contents buf; utf16_len = t.utf16_len }

(* --- Conversion --- *)

let to_wtf8 t = t.bytes

let to_string t =
  (* Replace unpaired surrogates with U+FFFD *)
  let byte_len = String.length t.bytes in
  let buf = Buffer.create byte_len in
  let i = ref 0 in
  let has_surrogates = ref false in
  while !i < byte_len do
    let cp, byte_count = decode_at t.bytes !i in
    if is_surrogate cp then (
      has_surrogates := true;
      encode_code_point buf 0xFFFD)
    else encode_code_point buf cp;
    i := !i + byte_count
  done;
  if !has_surrogates then Buffer.contents buf
  else t.bytes (* Fast path: no surrogates, WTF-8 = UTF-8 *)

let to_number t =
  let s = String.trim t.bytes in
  if String.length s = 0 then 0.0
  else
    (* Try parsing as various JS number formats *)
    let len = String.length s in
    if len >= 2 && s.[0] = '0' then
      let c1 = s.[1] in
      if c1 = 'x' || c1 = 'X' then
        (* Hex: 0x... *)
        try float_of_string s with Failure _ -> Float.nan
      else if c1 = 'o' || c1 = 'O' then
        (* Octal: 0o... *)
        try float_of_string s with Failure _ -> Float.nan
      else if c1 = 'b' || c1 = 'B' then
        (* Binary: 0b... *)
        try float_of_string s with Failure _ -> Float.nan
      else try float_of_string s with Failure _ -> Float.nan
    else if s = "Infinity" || s = "+Infinity" then Float.infinity
    else if s = "-Infinity" then Float.neg_infinity
    else try float_of_string s with Failure _ -> Float.nan

(* --- Comparison --- *)

let equal a b =
  (* Fast path: physical equality (interned strings) *)
  a.bytes == b.bytes || String.equal a.bytes b.bytes

let compare a b =
  if a.bytes == b.bytes then 0
  else
    (* Compare by UTF-16 code units, not by bytes.
       For pure ASCII/BMP strings, byte comparison works,
       but supplementary plane characters and surrogates need careful handling. *)
    let a_arr = build_code_unit_array a in
    let b_arr = build_code_unit_array b in
    let a_len = Array.length a_arr in
    let b_len = Array.length b_arr in
    let min_len = min a_len b_len in
    let result = ref 0 in
    let i = ref 0 in
    while !result = 0 && !i < min_len do
      result := Int.compare a_arr.(!i) b_arr.(!i);
      incr i
    done;
    if !result <> 0 then !result else Int.compare a_len b_len

let hash t = Hashtbl.hash t.bytes

(* --- Interning --- *)

let intern_table : (string, t) Hashtbl.t = Hashtbl.create 256

let intern t =
  match Hashtbl.find_opt intern_table t.bytes with
  | Some interned -> interned
  | None ->
      Hashtbl.replace intern_table t.bytes t;
      t

let equal_interned a b = a.bytes == b.bytes

(* --- Well-known strings --- *)
module Well_known = struct
  let make s =
    let t = { bytes = s; utf16_len = String.length s } in
    Hashtbl.replace intern_table s t;
    t

  let empty = make ""
  let undefined = make "undefined"
  let null_ = make "null"
  let true_ = make "true"
  let false_ = make "false"
  let number = make "number"
  let string = make "string"
  let boolean = make "boolean"
  let bigint = make "bigint"
  let symbol = make "symbol"
  let object_ = make "object"
  let function_ = make "function"
  let length = make "length"
  let prototype = make "prototype"
  let constructor = make "constructor"
  let to_string = make "toString"
  let value_of = make "valueOf"
  let has_own_property = make "hasOwnProperty"
  let is_prototype_of = make "isPrototypeOf"
  let property_is_enumerable = make "propertyIsEnumerable"
  let name = make "name"
  let message = make "message"
  let stack = make "stack"
  let caller = make "caller"
  let callee = make "callee"
  let arguments = make "arguments"
  let apply = make "apply"
  let call = make "call"
  let bind = make "bind"
  let get = make "get"
  let set = make "set"
  let writable = make "writable"
  let enumerable = make "enumerable"
  let configurable = make "configurable"
  let default = make "default"
end
