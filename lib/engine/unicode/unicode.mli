(** Core Unicode operations for the JavaScript engine.

    Provides identifier validation, whitespace detection, case mapping, and
    normalization for ES2024 conformance. All operations work on UTF-8 encoded
    OCaml strings. *)

(** {2 Identifier Validation — ES2024 12.7} *)

val is_id_start : Uchar.t -> bool
(** [is_id_start u] is [true] if [u] has the Unicode ID_Start property. *)

val is_id_continue : Uchar.t -> bool
(** [is_id_continue u] is [true] if [u] has the Unicode ID_Continue property. *)

val is_valid_identifier : string -> bool
(** [is_valid_identifier s] is [true] if the UTF-8 string [s] is a valid
    JavaScript IdentifierName (ID_Start or [$_] followed by ID_Continue, [$],
    ZWNJ, or ZWJ characters). *)

(** {2 Whitespace — ES2024 12.2} *)

val is_white_space : Uchar.t -> bool
(** [is_white_space u] is [true] if [u] is a JS WhiteSpace character: TAB, VT,
    FF, SP, NBSP, ZWNBSP, or any Unicode Space_Separator. *)

val is_line_terminator : Uchar.t -> bool
(** [is_line_terminator u] is [true] if [u] is a JS LineTerminator: LF, CR, LS,
    PS. *)

val is_whitespace_or_line_terminator : Uchar.t -> bool
(** [is_whitespace_or_line_terminator u] is [true] if [u] is either a WhiteSpace
    or LineTerminator. Used by String.prototype.trim. *)

(** {2 Case Mapping — ES2024 22.1.3.27-28} *)

val to_lower_case : string -> string
(** [to_lower_case s] applies Unicode default lowercase mapping to each
    character of the UTF-8 string [s]. Handles full case mappings. *)

val to_upper_case : string -> string
(** [to_upper_case s] applies Unicode default uppercase mapping to each
    character of the UTF-8 string [s]. Handles full case mappings (e.g., ß ->
    SS). *)

val to_title_case : string -> string
(** [to_title_case s] applies Unicode titlecase mapping. *)

(** {2 Case Folding} *)

val simple_case_fold : Uchar.t -> Uchar.t
(** [simple_case_fold u] returns the simple case-folded form of [u]. Used for
    RegExp case-insensitive matching. *)

val case_fold_utf_8 : string -> string
(** [case_fold_utf_8 s] applies full Unicode case folding to [s]. *)

(** {2 Normalization — ES2024 22.1.3.13} *)

val normalize : [ `NFC | `NFD | `NFKC | `NFKD ] -> string -> string
(** [normalize form s] normalizes the UTF-8 string [s] to the specified Unicode
    normalization form. *)

(** {2 Character Classification} *)

val general_category : Uchar.t -> Uucp.Gc.t
(** [general_category u] returns [u]'s Unicode General Category. *)

val is_letter : Uchar.t -> bool
val is_digit : Uchar.t -> bool
val is_alphabetic : Uchar.t -> bool
val is_uppercase : Uchar.t -> bool
val is_lowercase : Uchar.t -> bool
val is_cased : Uchar.t -> bool

(** {2 String Trimming — Unicode-aware} *)

val trim_leading : string -> string
(** Trim leading whitespace/line terminators from a UTF-8 string. *)

val trim_trailing : string -> string
(** Trim trailing whitespace/line terminators from a UTF-8 string. *)

val trim : string -> string
(** Trim both leading and trailing whitespace/line terminators. *)
