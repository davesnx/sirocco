(** Unicode property resolution for RegExp \p{} escapes.

    Maps property name strings to membership test functions.
    Supports General Category, Binary Properties, Script, and Script_Extensions
    per ES2024 22.2.2.8 (UnicodePropertyNameAndValue). *)

type property_test = Uchar.t -> bool
(** A function that tests whether a code point has a given property. *)

val resolve_general_category : string -> property_test option
(** [resolve_general_category name] resolves a General Category name (long or
    short) to a test function. E.g. ["Letter"], ["L"], ["Lu"],
    ["Uppercase_Letter"]. *)

val resolve_binary_property : string -> property_test option
(** [resolve_binary_property name] resolves a binary Unicode property name to a
    test function. Supports ID_Start, ID_Continue, Alphabetic, White_Space,
    ASCII, Emoji, Hex_Digit, etc. *)

val resolve_script : string -> property_test option
(** [resolve_script name] resolves a Script property name (long or short) to a
    test function. E.g. ["Latin"], ["Latn"], ["Greek"], ["Grek"]. *)

val resolve_script_extensions : string -> property_test option
(** [resolve_script_extensions name] resolves a Script_Extensions property. *)

val resolve_lone_value : string -> property_test option
(** [resolve_lone_value name] resolves a lone property value (e.g. \p[{Letter}],
    \p[{ASCII}], \p[{Greek}]). Tries binary properties, then general categories,
    then scripts. *)

val resolve_property_value : name:string -> value:string -> property_test option
(** [resolve_property_value ~name ~value] resolves a property=value pair (e.g.
    \p[{General_Category=Letter}], \p[{Script=Greek}]). *)
