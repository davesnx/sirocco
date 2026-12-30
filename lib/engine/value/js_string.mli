(** JavaScript string representation — WTF-8 internal encoding with UTF-16
    semantics.

    JavaScript strings are sequences of UTF-16 code units. They may contain
    unpaired surrogates, which makes them not valid UTF-16 (hence "WTF-16"). We
    store them internally as WTF-8 (UTF-8 extended to encode unpaired
    surrogates), which is compact for ASCII-heavy strings while preserving full
    fidelity.

    The [length] of a Js_string is always in UTF-16 code units, matching
    JavaScript's [String.prototype.length]. *)

type t

(** {2 Construction} *)

val empty : t

val of_string : string -> t
(** [of_string s] creates a JS string from an OCaml UTF-8 string. The string is
    assumed to be valid UTF-8 (no unpaired surrogates). *)

val of_wtf8_unsafe : string -> t
(** [of_wtf8_unsafe s] wraps raw WTF-8 bytes. The caller must ensure valid WTF-8
    encoding. UTF-16 length is computed lazily. *)

val from_code_units : int array -> t
(** [from_code_units units] creates a JS string from an array of UTF-16 code
    units (each in [0, 0xFFFF]). Surrogate pairs are combined into code points
    for WTF-8 encoding; unpaired surrogates are encoded individually. *)

val of_code_point : int -> t
(** [of_code_point cp] creates a single-character string from a Unicode code
    point. *)

(** {2 Accessors} *)

val length : t -> int
(** UTF-16 code unit count — matches JavaScript [.length]. *)

val byte_length : t -> int
(** WTF-8 byte count. *)

val is_empty : t -> bool

val char_at : t -> int -> int
(** [char_at t i] returns the UTF-16 code unit at index [i].
    @raise Invalid_argument if [i] is out of bounds. *)

val code_point_at : t -> int -> int
(** [code_point_at t i] returns the Unicode code point starting at UTF-16 index
    [i]. If [i] points to a high surrogate followed by a low surrogate, returns
    the combined code point. Otherwise returns the code unit value. *)

(** {2 Operations} *)

val concat : t -> t -> t

val substring : t -> int -> int -> t
(** [substring t start end_] extracts by UTF-16 index, like JS
    [String.prototype.substring]. *)

val index_of : t -> t -> int -> int option
(** [index_of haystack needle from_index] — UTF-16 index based. *)

val last_index_of : t -> t -> int -> int option
val repeat : t -> int -> t
val trim : t -> t
val trim_start : t -> t
val trim_end : t -> t
val to_uppercase : t -> t
val to_lowercase : t -> t

(** {2 Conversion} *)

val to_string : t -> string
(** To OCaml UTF-8 string. Unpaired surrogates become U+FFFD. *)

val to_wtf8 : t -> string
(** Raw WTF-8 bytes — preserves unpaired surrogates. *)

val to_number : t -> float
(** JavaScript string-to-number conversion (ToNumber applied to String). Handles
    decimal, hex (0x), octal (0o), binary (0b), and empty/whitespace. *)

(** {2 Comparison} *)

val equal : t -> t -> bool

val compare : t -> t -> int
(** Lexicographic comparison by UTF-16 code units. *)

val hash : t -> int

(** {2 Interning} *)

val intern : t -> t
(** Return an interned version of this string. Interned strings support fast
    pointer-equality comparison via [equal_interned]. *)

val equal_interned : t -> t -> bool
(** Fast comparison for interned strings — uses physical equality. *)

(** {2 Well-known interned strings} *)

module Well_known : sig
  val empty : t
  val undefined : t
  val null_ : t
  val true_ : t
  val false_ : t
  val number : t
  val string : t
  val boolean : t
  val bigint : t
  val symbol : t
  val object_ : t
  val function_ : t
  val length : t
  val prototype : t
  val constructor : t
  val to_string : t
  val value_of : t
  val has_own_property : t
  val is_prototype_of : t
  val property_is_enumerable : t
  val name : t
  val message : t
  val stack : t
  val caller : t
  val callee : t
  val arguments : t
  val apply : t
  val call : t
  val bind : t
  val get : t
  val set : t
  val writable : t
  val enumerable : t
  val configurable : t
  val default : t
end
