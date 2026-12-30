(** GC integration — roots, weak references, finalization.

    Since we use OCaml's native GC, "heap management" is about:
    1. GC protection for values that must survive (event loop callbacks, etc.)
    2. Weak references for WeakRef/WeakMap/WeakSet
    3. Finalization for FinalizationRegistry *)

(** {2 GC Roots}

    In OCaml, any reachable value is protected from collection. A "root" is
    simply a strong reference that we manage explicitly. This replaces JSC's
    protect/unprotect pattern. *)
module Root : sig
  type 'a t

  val create : 'a -> 'a t
  val get : 'a t -> 'a
  val set : 'a t -> 'a -> unit
end

(** {2 Weak References}

    Uses OCaml's [Weak] module. The referent may be collected at any time. *)
module Weak_ref : sig
  type 'a t

  val create : 'a -> 'a t
  val get : 'a t -> 'a option
  val is_alive : 'a t -> bool
end

(** {2 Weak Map}

    Weak-keyed map using OCaml's [Ephemeron] module. Entries are automatically
    removed when keys are collected by the GC. *)
module Weak_map : sig
  type t

  val create : unit -> t
  val get : t -> Value.obj -> Value.t option
  val set : t -> Value.obj -> Value.t -> unit
  val has : t -> Value.obj -> bool
  val delete : t -> Value.obj -> bool
end

(** {2 Weak Set}

    Weak-valued set. Entries are removed when the element is collected. *)
module Weak_set : sig
  type t

  val create : unit -> t
  val add : t -> Value.obj -> unit
  val has : t -> Value.obj -> bool
  val delete : t -> Value.obj -> bool
end

(** {2 Finalization Registry}

    Uses OCaml's [Gc.finalise] to detect when target objects are collected and
    invoke cleanup callbacks. *)
module Finalization_registry : sig
  type t

  val create : (Value.t -> unit) -> t
  val register : t -> target:Value.obj -> held:Value.t -> unit
  val cleanup : t -> unit
end
