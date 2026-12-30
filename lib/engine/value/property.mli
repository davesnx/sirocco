(** Property keys, descriptors, and property storage — ES2024 6.2.6 *)

(** {2 Property keys} *)

(** A property key is either a string, a symbol, or an array index. Array
    indices are integers in [0, 2^32 - 2] (max array length - 1). *)
type key = Key_string of string | Key_symbol of Symbol.t | Key_index of int

val key_equal : key -> key -> bool
val key_hash : key -> int
val key_to_string : key -> string

val key_of_string : string -> key
(** [key_of_string s] converts a string to a property key. If [s] is a valid
    array index (canonical string representation of an integer in [0, 2^32-2]),
    returns [Key_index]. Otherwise [Key_string]. *)

val key_of_value : string -> key
(** Alias for [key_of_string]. Named to match spec language "ToPropertyKey". *)

val key_string : string -> key
(** [key_string s] wraps a string directly as [Key_string s] without trying to
    parse as an array index. Use for known-string property names from bytecode
    constant tables where the value is never an array index. *)

(** {2 Property flags} *)

type flags = private int
(** Packed bitfield: writable | enumerable | configurable *)

val default_flags : flags
(** [writable=true, enumerable=true, configurable=true] — for assignment-created
    properties *)

val readonly_flags : flags
(** [writable=false, enumerable=true, configurable=true] *)

val frozen_flags : flags
(** [writable=false, enumerable=true, configurable=false] *)

val non_enum_flags : flags
(** [writable=true, enumerable=false, configurable=true] — typical for built-in
    methods *)

val make_flags : writable:bool -> enumerable:bool -> configurable:bool -> flags
val is_writable : flags -> bool
val is_enumerable : flags -> bool
val is_configurable : flags -> bool

(** {2 Property descriptors}
    — ES2024 6.2.6 *)

type descriptor = { value : descriptor_value; flags : flags }

and descriptor_value =
  | Data  (** Data descriptor — actual value stored externally *)
  | Accessor of { get : accessor_fn; set : accessor_fn }

and accessor_fn =
  | No_accessor
  | Accessor_present  (** Placeholder — actual function stored by object *)

(** {2 Full property descriptor for Object.defineProperty} *)

type full_descriptor = {
  fd_value : [ `Absent | `Present ];
  fd_writable : bool option;
  fd_get : [ `Absent | `Present ];
  fd_set : [ `Absent | `Present ];
  fd_enumerable : bool option;
  fd_configurable : bool option;
}

val is_data_descriptor : full_descriptor -> bool
val is_accessor_descriptor : full_descriptor -> bool
val is_generic_descriptor : full_descriptor -> bool
