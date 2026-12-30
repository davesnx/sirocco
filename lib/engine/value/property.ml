(** Property keys, descriptors, and property storage — ES2024 6.2.6 *)

(* --- Property keys --- *)

type key = Key_string of string | Key_symbol of Symbol.t | Key_index of int

let key_equal a b =
  match (a, b) with
  | Key_string a, Key_string b -> String.equal a b
  | Key_symbol a, Key_symbol b -> Symbol.equal a b
  | Key_index a, Key_index b -> Int.equal a b
  | _ -> false

let key_hash = function
  | Key_string s -> Hashtbl.hash s
  | Key_symbol s -> Symbol.hash s
  | Key_index i -> Hashtbl.hash i

let key_to_string = function
  | Key_string s -> s
  | Key_symbol s -> Format.asprintf "%a" Symbol.pp s
  | Key_index i -> string_of_int i

(** Maximum array index: 2^32 - 2 = 4294967294 *)
let max_array_index = 4294967294

let key_of_string s =
  (* Try to parse as array index *)
  match int_of_string_opt s with
  | Some i when i >= 0 && i <= max_array_index ->
      (* Verify canonical form: string_of_int i = s *)
      if String.equal (string_of_int i) s then Key_index i else Key_string s
  | _ -> Key_string s

let key_of_value = key_of_string

(** Fast path for known-string keys (e.g., from bytecode constant table). Skips
    the int_of_string_opt check since named properties are never array indices. *)
let key_string s = Key_string s

(* --- Property flags --- *)

type flags = int

(* Bit layout: bit 0 = writable, bit 1 = enumerable, bit 2 = configurable *)
let flag_writable = 0b001
let flag_enumerable = 0b010
let flag_configurable = 0b100

let default_flags =
  flag_writable lor flag_enumerable lor flag_configurable (* 0b111 = 7 *)

let readonly_flags = flag_enumerable lor flag_configurable (* 0b110 = 6 *)
let frozen_flags = flag_enumerable (* 0b010 = 2 *)
let non_enum_flags = flag_writable lor flag_configurable (* 0b101 = 5 *)

let make_flags ~writable ~enumerable ~configurable =
  (if writable then flag_writable else 0)
  lor (if enumerable then flag_enumerable else 0)
  lor if configurable then flag_configurable else 0

let is_writable f = f land flag_writable <> 0
let is_enumerable f = f land flag_enumerable <> 0
let is_configurable f = f land flag_configurable <> 0

(* --- Property descriptors --- *)

type descriptor = { value : descriptor_value; flags : flags }

and descriptor_value =
  | Data
  | Accessor of { get : accessor_fn; set : accessor_fn }

and accessor_fn = No_accessor | Accessor_present

(* --- Full descriptor for Object.defineProperty --- *)

type full_descriptor = {
  fd_value : [ `Absent | `Present ];
  fd_writable : bool option;
  fd_get : [ `Absent | `Present ];
  fd_set : [ `Absent | `Present ];
  fd_enumerable : bool option;
  fd_configurable : bool option;
}

let is_data_descriptor fd = fd.fd_value = `Present || fd.fd_writable <> None
let is_accessor_descriptor fd = fd.fd_get = `Present || fd.fd_set = `Present

let is_generic_descriptor fd =
  (not (is_data_descriptor fd)) && not (is_accessor_descriptor fd)
