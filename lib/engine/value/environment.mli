(** Lexical environment records — ES2024 9.1

    Environment types are defined in {!Value} (due to mutual recursion). This
    module provides operations on them. *)

type t = Value.environment

(** {2 Creation} *)

val create_declarative : t option -> t
(** [create_declarative outer] creates a new declarative environment with the
    given outer environment. *)

val create_declarative_with_slots : int -> t option -> t
(** [create_declarative_with_slots num_slots outer] creates a declarative
    environment with pre-allocated indexed slots for the VM. *)

val create_function_env : this:Value.t -> t option -> t
(** [create_function_env ~this outer] creates a function environment with the
    given [this] binding. *)

val create_function_env_with_slots : this:Value.t -> int -> t option -> t
(** [create_function_env_with_slots ~this num_slots outer] creates a function
    environment with pre-allocated indexed slots for the VM. *)

val create_global_env : Value.obj -> t
(** [create_global_env global_object] creates a global environment backed by the
    global object for var/function declarations. *)

val create_object_env : Value.obj -> is_with:bool -> t option -> t
(** [create_object_env obj ~is_with outer] creates an object environment (for
    [with] statements or global scope). *)

val create_module_env : specifier:string -> t option -> t
(** [create_module_env ~specifier outer] creates a module environment with the
    given module specifier (canonical path). *)

(** {2 Binding operations} *)

exception Reference_error of string
(** Raised when accessing an uninitialized or non-existent binding. *)

val create_binding : t -> string -> mutable_:bool -> unit
(** [create_binding env name ~mutable_] creates a new binding. [mutable_ = true]
    for [let] and [var]; [false] for [const]. *)

val initialize_binding : t -> string -> Value.t -> unit
(** [initialize_binding env name value] initializes a previously created
    binding. *)

val get_binding : t -> string -> Value.t
(** [get_binding env name] returns the value of a binding.
    @raise Reference_error if the binding is not initialized (TDZ) or not found. *)

val set_binding : t -> string -> Value.t -> unit
(** [set_binding env name value] updates a mutable binding.
    @raise Reference_error if the binding is immutable (const) or not found. *)

val has_binding : t -> string -> bool
(** [has_binding env name] checks if a binding exists in this environment (not
    walking the outer chain). *)

val delete_binding : t -> string -> bool
(** [delete_binding env name] removes a binding if possible. *)

(** {2 this binding (function environments)} *)

val get_this_binding : t -> Value.t
(** [get_this_binding env] returns the [this] value for function environments.
    @raise Reference_error
      if [this] is uninitialized (derived constructor before super). *)

val bind_this : t -> Value.t -> unit
(** [bind_this env value] initializes the [this] binding. *)

(** {2 Environment chain} *)

val outer : t -> t option
(** [outer env] returns the outer (enclosing) environment. *)

val lookup : t -> string -> Value.t
(** [lookup env name] searches the entire scope chain for a binding.
    @raise Reference_error if not found in any scope. *)

(** {2 Global environment helpers} *)

val create_global_var : t -> string -> Value.t -> unit
(** For global [var] declarations. *)

val create_global_function : t -> string -> Value.t -> unit
(** For global function declarations. *)

val has_var_declaration : t -> string -> bool
