(** Regular expression AST — port of brimstone's regexp.rs.

    Represents the parsed structure of a JavaScript RegExp pattern. *)

type flags = {
  global : bool;  (** g — global match *)
  ignore_case : bool;  (** i — case-insensitive *)
  multiline : bool;  (** m — ^ and $ match line boundaries *)
  dot_all : bool;  (** s — . matches \n *)
  unicode : bool;  (** u — Unicode mode *)
  unicode_sets : bool;  (** v — Unicode Sets mode *)
  sticky : bool;  (** y — sticky (match from lastIndex) *)
  has_indices : bool;  (** d — generate indices for captures *)
}
(** RegExp flags — ES2024 22.2.1 *)

let empty_flags =
  {
    global = false;
    ignore_case = false;
    multiline = false;
    dot_all = false;
    unicode = false;
    unicode_sets = false;
    sticky = false;
    has_indices = false;
  }

(** Predefined character classes *)
type predefined_class =
  | Digit  (** \d *)
  | NotDigit  (** \D *)
  | Word  (** \w *)
  | NotWord  (** \W *)
  | Space  (** \s *)
  | NotSpace  (** \S *)

(** Character class element *)
type class_range =
  | Single of int  (** Single code point *)
  | Range of int * int  (** Range: start-end inclusive *)
  | Predefined of predefined_class  (** \d, \w, \s, etc. *)
  | NestedClass of char_class  (** Nested class (v-flag) *)
  | UnicodeProperty of (Uchar.t -> bool)
      (** \p[{...}] — resolved test function *)
  | NotUnicodeProperty of (Uchar.t -> bool)
      (** \P[{...}] — inverted test function *)

(** Character class expression type (v-flag set operations) *)
and class_expression_type =
  | ClassUnion  (** Default: union of ranges *)
  | ClassIntersection  (** v-flag: A&&B *)
  | ClassDifference  (** v-flag: A--B *)

and char_class = {
  cc_ranges : class_range list;
  cc_expression_type : class_expression_type;
  cc_inverted : bool;  (** [^...] *)
}
(** Character class *)

(** Assertion type *)
type assertion =
  | AssertStart  (** ^ *)
  | AssertEnd  (** $ *)
  | WordBoundary  (** \b *)
  | NotWordBoundary  (** \B *)

(** Capture kind *)
type capture_kind =
  | Capturing of int  (** Numbered group: index *)
  | Named of string * int  (** Named group: name + index *)
  | NonCapturing  (** (?:...) *)

type lookaround = {
  la_is_ahead : bool;  (** true = lookahead, false = lookbehind *)
  la_is_positive : bool;  (** true = positive, false = negative *)
  la_body : node;
}
(** Lookaround direction and polarity *)

and quantifier = {
  q_body : node;
  q_min : int;
  q_max : int option;  (** None = unbounded *)
  q_greedy : bool;
}
(** Quantifier *)

and group = { g_body : node; g_capture : capture_kind }
(** Capture group *)

(** RegExp AST node *)
and node =
  | Literal of int list
      (** Sequence of code points (optimized: adjacent literals merged) *)
  | Wildcard  (** . *)
  | CharClass of char_class  (** [...] or [^...] *)
  | Sequence of node list  (** Concatenation *)
  | Alternative of node list  (** a|b|c (disjunction) *)
  | Quantifier of quantifier  (** *, +, ?, [{n,m}] *)
  | Group of group  (** (...) *)
  | Backreference of int  (** \1, \2 etc. *)
  | NamedBackreference of string  (** \k<name> *)
  | Assertion of assertion  (** ^, $, \b, \B *)
  | Lookaround of lookaround  (** (?=..), (?!..), (?<=..), (?<!..) *)

type regexp = {
  re_node : node;
  re_flags : flags;
  re_capture_count : int;
  re_group_names : (string * int) list;
}
(** Parsed regexp result *)
