(** JavaScript Object operations — ES2024 10.1

    Objects are represented as [Value.obj]. This module provides creation and
    manipulation functions. *)

type t = Value.obj
(** Alias for the object record type defined in {!Value}. *)

(** {2 Creation} *)

val create : unit -> t
(** Create a plain ordinary object with null prototype and no properties. *)

val create_with_proto : Value.t -> t
(** [create_with_proto proto] creates an object with the given prototype (must
    be Object or Null). *)

val create_array : Value.t array -> t
(** [create_array elements] creates an Array object with the given elements. *)

val create_function :
  ?name:string ->
  ?length:int ->
  ?is_constructor:bool ->
  ?is_strict:bool ->
  ?is_generator:bool ->
  ?is_async:bool ->
  ?fast0:(Value.t -> Value.t) ->
  ?fast1:(Value.t -> Value.t -> Value.t) ->
  ?home_object:t ->
  ?with_metadata_props:bool ->
  (Value.t -> Value.t array -> Value.t) ->
  t
(** [create_function callback] creates a native function object. *)

(** {2 Own property lookup} *)

val get_own_entry : t -> Property.key -> Value.property_entry option
(** [get_own_entry obj key] returns the raw property entry for an own property
    (not walking the prototype chain). *)

val get_own_value : t -> Property.key -> Value.t option
(** [get_own_value obj key] returns the value of an own data property (ignoring
    accessors). *)

val walk_proto_chain_entry : t -> Property.key -> Value.property_entry option
(** [walk_proto_chain_entry obj key] walks the prototype chain looking for a
    property entry. *)

val walk_proto_chain_entry_string :
  t -> Property.key -> Value.property_entry option
(** [walk_proto_chain_entry_string obj key] walks the prototype chain for
    string-keyed properties only. Skips element storage lookup, faster than
    [walk_proto_chain_entry] for named properties from bytecode. *)

(** {2 Property access (named)} *)

val get_property : t -> string -> Value.t
(** [get_property obj key] returns the property value, walking the prototype
    chain. Returns [Undefined] if not found. *)

val set_property : t -> string -> Value.t -> unit
(** [set_property obj key value] sets a data property with default flags
    (writable, enumerable, configurable). *)

val set_property_with_flags : t -> string -> Value.t -> Property.flags -> unit
(** [set_property_with_flags obj key value flags] sets a property with specific
    attribute flags. *)

val has_property : t -> string -> bool
(** [has_property obj key] checks own + prototype chain. *)

val has_own_property : t -> string -> bool
(** [has_own_property obj key] checks own properties only. *)

val set_prototype : t -> Value.t -> unit
(** [set_prototype obj proto] updates [[Prototype]] and bumps the object's
    property version for inline-cache invalidation. *)

val delete_property : t -> string -> bool
(** [delete_property obj key] removes an own property. Returns [false] if the
    property is non-configurable. *)

(** {2 Property access (by key)} *)

val get_by_key : t -> Property.key -> Value.t
val set_by_key : t -> Property.key -> Value.t -> unit

val set_by_key_with_flags :
  t -> Property.key -> Value.t -> Property.flags -> unit

val has_by_key : t -> Property.key -> bool
val delete_by_key : t -> Property.key -> bool

(** {2 Property definition — ES2024 10.1.6} *)

val entry_flags : Value.property_entry -> Property.flags
(** Extract the flags from a property entry (data or accessor). *)

val define_own_property : t -> Property.key -> Value.property_entry -> bool
(** [define_own_property obj key desc] — OrdinaryDefineOwnProperty (simplified).
    Validates constraints and applies the property descriptor. Returns [true] on
    success, [false] if rejected. *)

val get_own_property_descriptor :
  t -> Property.key -> Value.property_entry option
(** OrdinaryGetOwnProperty — returns the raw property entry if found. *)

val define_accessor_property :
  t -> string -> get:Value.t -> set:Value.t -> Property.flags -> unit
(** Define an accessor property with getter and setter by name. *)

val define_accessor_by_key :
  t -> Property.key -> get:Value.t -> set:Value.t -> Property.flags -> unit
(** Define an accessor property with getter and setter by key. *)

(** {2 Element access (indexed)} *)

val get_element : t -> int -> Value.t
(** [get_element obj index] returns the element at integer index. *)

val set_element : t -> int -> Value.t -> unit
(** [set_element obj index value] sets an element. May trigger dense-to-sparse
    transition if the index is far beyond current length. *)

val delete_element : t -> int -> bool

(** {2 Enumeration} *)

val own_property_keys : t -> Property.key list
(** Returns all own property keys in ES2024 enumeration order: integer indices
    (ascending) then string keys (insertion order) then symbol keys (insertion
    order). *)

val own_string_keys : t -> string list
(** Returns own enumerable string-keyed property names in order. *)

(** {2 Array helpers} *)

val array_length : t -> int
(** For Array objects, returns the length. For others, returns 0. *)

val set_array_length : t -> int -> unit
(** For Array objects, sets the length (truncating elements if shorter). *)

(** {2 Object status} *)

val is_extensible : t -> bool
val prevent_extensions : t -> unit
val is_sealed : t -> bool
val is_frozen : t -> bool

(** {2 Internal slots} *)

val internal_slots : t -> Value.internal_slots
val property_version : t -> int

(** {2 Identity} *)

val hash : t -> int
(** Returns a stable identity hash for this object (lazily computed). *)
