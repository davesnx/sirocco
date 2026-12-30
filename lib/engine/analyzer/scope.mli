open Engine_ast

(** Scope tree types for the JavaScript scope analyzer.

    This module defines the scope tree data structures used to track variable
    bindings, their locations at runtime (registers, closure captures, globals),
    and scope nesting. The design follows brimstone's scope_tree.rs
    architecture, adapted to OCaml idioms.

    The scope tree is built as a flat array of nodes indexed by integer IDs.
    Each node has a parent pointer for upward traversal. After analysis, every
    binding has a resolved [vm_location] that the bytecode compiler uses to emit
    the correct load/store instructions. *)

(** {1 Node and Binding Identifiers} *)

type scope_node_id = int
(** Index into the scope tree's node array. *)

type function_id = int
(** Unique identifier for each function in the program. *)

(** {1 Scope Node Kinds} *)

type scope_node_kind =
  | Global
  | Module
  | Function of { func_id : function_id; is_arrow : bool; is_expression : bool }
  | FunctionBody
      (** Separate body scope when function has parameter expressions; isolates
          body declarations from parameters. *)
  | Block
  | Switch
  | Class
  | CatchBody
  | With
  | Eval of { is_direct : bool; is_strict : bool }
  | StaticInitializer

val is_hoist_target : scope_node_kind -> bool
(** Returns [true] for scope kinds that are var hoisting targets: Global,
    Module, Function, FunctionBody, Eval, StaticInitializer. *)

(** {1 Binding Kinds} *)

type binding_kind =
  | BVar
  | BConst
  | BLet
  | BFunction of { is_lexical : bool; is_expression : bool }
  | BFunctionParameter of { index : int }
  | BClass of { in_body_scope : bool }
  | BCatchParameter
  | BImport of { is_namespace : bool }
  | BImplicitThis of { in_derived_constructor : bool }
  | BImplicitArguments
  | BImplicitNewTarget
  | BDerivedConstructor
  | BHomeObject
  | BPrivateName
  | BDefaultExportExpression

val is_lexically_scoped : binding_kind -> bool
(** Returns [true] for bindings scoped to the nearest block rather than the
    nearest function: Const, Let, Class, CatchParameter, Import,
    DefaultExportExpression, Function with [is_lexical = true]. *)

val is_immutable : binding_kind -> bool
(** Returns [true] for bindings that cannot be reassigned: Const, Class with
    [in_body_scope = true], Import. *)

val has_tdz : binding_kind -> bool
(** Returns [true] for binding kinds subject to Temporal Dead Zone: Const, Let,
    Class, CatchParameter, FunctionParameter, DefaultExportExpression. *)

(** {1 VM Locations} *)

type vm_location =
  | VGlobal  (** Var in global scope; accessed as a global property. *)
  | VArgument of int  (** Direct function argument slot (index). *)
  | VLocalRegister of int
      (** Local register in the enclosing function's register file. *)
  | VScope of { scope_id : scope_node_id; index : int }
      (** Heap-allocated in a VM scope object (for captures, dynamic access). *)
  | VModuleScope of { scope_id : scope_node_id; index : int }
      (** In module scope as an imported/exported boxed value. *)
  | VEvalVar
      (** Sloppy eval var; dynamically added to parent scope at runtime. *)
  | VWithVar  (** Var declared inside [with]; requires dynamic load/store. *)

(** {1 Bindings} *)

type binding = {
  kind : binding_kind;
  index : int;
      (** Insertion order index within the scope (for deterministic ordering). *)
  mutable is_captured : bool;
      (** Set during resolution if the binding is used from a different function
          than where it is defined. *)
  mutable is_exported : bool;
      (** Set during export analysis for module bindings. *)
  mutable force_vm_scope : bool;
      (** Force this binding into a heap-allocated VM scope node regardless of
          capture status. *)
  mutable needs_tdz_check : bool;
      (** Whether a runtime TDZ check is needed for this binding. Only
          meaningful when [has_tdz kind] is true. *)
  mutable init_pos : int;
      (** Source position (byte offset) of the initializer. Used for same-scope
          TDZ analysis. -1 means unset. *)
  mutable vm_location : vm_location option;
      (** Final runtime location, assigned during the location assignment
          phases. [None] means not yet assigned. *)
}

val make_binding : binding_kind -> index:int -> binding
(** Create a fresh binding with default values: not captured, not exported, no
    forced scope, no TDZ check, init_pos=-1, no location. *)

(** {1 Scope Nodes} *)

(** Ordered string map that preserves insertion order. *)
module Bindings : sig
  type t

  val create : unit -> t
  val find_opt : t -> string -> binding option
  val add : t -> string -> binding -> unit
  val mem : t -> string -> bool
  val length : t -> int
  val iter : (string * binding -> unit) -> t -> unit
  val fold : ('a -> string * binding -> 'a) -> 'a -> t -> 'a
  val to_list : t -> (string * binding) list
end

type scope_node = {
  id : scope_node_id;
  parent : scope_node_id option;
  kind : scope_node_kind;
  bindings : Bindings.t;
  extra_var_names : (string, unit) Hashtbl.t;
      (** Var names from child scopes (for lexical conflict detection). *)
  mutable num_bindings : int;
      (** Total bindings added (including duplicates that were merged). *)
  mutable supports_dynamic_access : bool;
      (** Set by eval/with propagation; forces all bindings to VM scope. *)
  mutable supports_dynamic_bindings : bool;
      (** Set for sloppy eval hoist targets; new vars can appear at runtime. *)
  mutable allow_empty_vm_node : bool;
      (** Force VM node even if no bindings need it. *)
  enclosing_scope : scope_node_id;
      (** Nearest Global/Function/Eval ancestor (or self). Used for O(1) capture
          detection. *)
  enclosed_scopes : scope_node_id list ref;
      (** All scope nodes enclosed by this function/global/eval scope. Populated
          during VM scope finishing. *)
  mutable num_local_registers : int;
      (** Total local registers for this function/global scope. *)
  mutable vm_scope : scope_node_id option;
      (** Index into vm_scope_nodes if a VM scope was created. *)
}

(** {1 VM Scope Nodes} *)

type vm_scope_node = {
  vm_bindings : string array;
      (** Ordered list of binding names in this VM scope. *)
}

(** {1 Resolution Results} *)

type resolved_use =
  | Resolved of {
      scope_id : scope_node_id;
      binding : binding;
      is_capture : bool;
    }
  | UnresolvedDynamic
      (** Binding could not be statically resolved due to [eval]/[with]. *)
  | UnresolvedGlobal
      (** Binding not found; assumed to be a global property access. *)

(** {1 Scope Tree} *)

type t
(** The scope tree. A flat array of scope nodes with cursor-based construction. *)

val create_global : unit -> t
(** Create a scope tree with a global root scope. *)

val create_module : unit -> t
(** Create a scope tree with a module root scope. *)

val root_id : t -> scope_node_id
(** The ID of the root scope node (always 0). *)

val num_nodes : t -> int
(** The total number of scope nodes in the tree. *)

val current_id : t -> scope_node_id
(** The ID of the current scope node (where the cursor is). *)

val get_node : t -> scope_node_id -> scope_node
(** Get a scope node by ID. *)

val current_node : t -> scope_node
(** Get the current scope node. *)

val find_binding_in_current_scope : t -> string -> binding option
(** Look up a binding by name in the current scope. *)

val get_vm_node : t -> int -> vm_scope_node
(** Get a VM scope node by its ID. *)

val vm_scope_num_slots : t -> scope_node_id -> int
(** Get the number of VM scope slots for a scope node. Returns 0 if the scope
    doesn't have a VM scope node. *)

val find_function_scope : t -> function_id -> scope_node_id option
(** Find the scope node for a given function_id. Returns [None] if not found. *)

val child_scopes : t -> scope_node_id -> scope_node_id list
(** Find all child scopes of the given parent, in ascending order. *)

val next_function_id : t -> function_id
(** Allocate and return a new unique function ID. *)

(** {2 Scope Construction} *)

val enter_scope : t -> scope_node_kind -> scope_node_id
(** Push a new scope. Returns the ID of the new scope node. *)

val exit_scope : t -> unit
(** Pop the current scope, restoring the cursor to the parent. *)

val add_binding : t -> string -> binding_kind -> binding
(** Add a binding to the appropriate scope (current for lexical, hoist target
    for var-scoped). Returns the binding. *)

(** {2 Binding Resolution} *)

val resolve_use : t -> scope_node_id -> string -> Location.t -> resolved_use
(** [resolve_use tree use_scope name loc] resolves a name reference starting
    from [use_scope], walking up the scope chain. Detects captures, sets TDZ
    flags, and lazily creates implicit bindings (arguments, new.target). *)

(** {2 Dynamic Access} *)

val support_dynamic_access : t -> scope_node_id -> unit
(** Mark all scopes from [scope_id] up to the root as supporting dynamic access.
    Called when [eval] or [with] is encountered. *)

val mark_sloppy_direct_eval : t -> scope_node_id -> unit
(** Mark the hoist target of [scope_id] as supporting dynamic bindings. Called
    for sloppy-mode direct eval. *)

(** {2 VM Scope Construction} *)

val finish_vm_scope_node : t -> scope_node_id -> int -> unit
(** [finish_vm_scope_node tree node_id num_extra_slots] constructs the VM scope
    node for [node_id]. Called when exiting each scope during analysis.
    [num_extra_slots] is for mapped arguments or class field slots. *)

val finish_vm_scope_tree : t -> unit
(** Final pass: assign [LocalRegister] locations to all remaining unlocated
    bindings. Called once at the end of analysis. *)

(** {2 Analysis Result} *)

type analysis_result = { scope_tree : t; errors : analysis_error list }
and analysis_error = { loc : Location.t; message : string }

(** {2 Well-Known Names} *)

val this_name : string
val arguments_name : string
val new_target_name : string
val constructor_name : string
val home_object_name : string
val static_home_object_name : string
val default_export_name : string
val shadowed_slot_name : string
val realm_slot_name : string
val module_slot_name : string
val class_field_slot_name : string
val anonymous_default_export_name : string
