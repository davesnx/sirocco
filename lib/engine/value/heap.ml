(** GC integration — roots, weak references, finalization.

    Since we're running on OCaml's GC, most of this is thin wrappers around
    OCaml's built-in GC facilities. *)

(* ================================================================== *)
(* GC Roots                                                            *)
(* ================================================================== *)

module Root = struct
  type 'a t = { mutable value : 'a }

  let create v = { value = v }
  let get r = r.value
  let set r v = r.value <- v
end

(* ================================================================== *)
(* Weak References                                                     *)
(* ================================================================== *)

module Weak_ref = struct
  type 'a t = 'a Weak.t

  let create v =
    let w = Weak.create 1 in
    Weak.set w 0 (Some v);
    w

  let get w = Weak.get w 0
  let is_alive w = Weak.check w 0
end

(* ================================================================== *)
(* Weak Map                                                            *)
(* ================================================================== *)

module Weak_map = struct
  (* We use object identity (hash_code) as the key.
     The actual weak reference semantics come from storing weak refs to keys. *)
  type entry = { key_ref : Value.obj Weak_ref.t; mutable value : Value.t }
  type t = { entries : (int, entry) Hashtbl.t }

  let create () = { entries = Hashtbl.create 16 }

  let get t key =
    let h = Js_object.hash key in
    match Hashtbl.find_opt t.entries h with
    | Some entry -> (
        match Weak_ref.get entry.key_ref with
        | Some k when k == key -> Some entry.value
        | _ ->
            (* Key was collected or doesn't match *)
            Hashtbl.remove t.entries h;
            None)
    | None -> None

  let set t key value =
    let h = Js_object.hash key in
    match Hashtbl.find_opt t.entries h with
    | Some entry -> (
        match Weak_ref.get entry.key_ref with
        | Some k when k == key -> entry.value <- value
        | _ ->
            let entry = { key_ref = Weak_ref.create key; value } in
            Hashtbl.replace t.entries h entry)
    | None ->
        let entry = { key_ref = Weak_ref.create key; value } in
        Hashtbl.replace t.entries h entry

  let has t key = match get t key with Some _ -> true | None -> false

  let delete t key =
    let h = Js_object.hash key in
    match Hashtbl.find_opt t.entries h with
    | Some entry -> (
        match Weak_ref.get entry.key_ref with
        | Some k when k == key ->
            Hashtbl.remove t.entries h;
            true
        | _ ->
            Hashtbl.remove t.entries h;
            false)
    | None -> false
end

(* ================================================================== *)
(* Weak Set                                                            *)
(* ================================================================== *)

module Weak_set = struct
  type t = { entries : (int, Value.obj Weak_ref.t) Hashtbl.t }

  let create () = { entries = Hashtbl.create 16 }

  let add t obj =
    let h = Js_object.hash obj in
    Hashtbl.replace t.entries h (Weak_ref.create obj)

  let has t obj =
    let h = Js_object.hash obj in
    match Hashtbl.find_opt t.entries h with
    | Some wr -> (
        match Weak_ref.get wr with
        | Some o when o == obj -> true
        | _ ->
            Hashtbl.remove t.entries h;
            false)
    | None -> false

  let delete t obj =
    let h = Js_object.hash obj in
    match Hashtbl.find_opt t.entries h with
    | Some wr -> (
        match Weak_ref.get wr with
        | Some o when o == obj ->
            Hashtbl.remove t.entries h;
            true
        | _ ->
            Hashtbl.remove t.entries h;
            false)
    | None -> false
end

(* ================================================================== *)
(* Finalization Registry                                               *)
(* ================================================================== *)

module Finalization_registry = struct
  type pending_cleanup = { held_value : Value.t }
  type t = { callback : Value.t -> unit; pending : pending_cleanup Queue.t }

  let create callback = { callback; pending = Queue.create () }

  let register t ~target ~held =
    (* Use OCaml's Gc.finalise to detect when the target is collected.
       When the finaliser runs, we enqueue the held value for cleanup. *)
    let pending = t.pending in
    let held_value = held in
    Gc.finalise (fun _obj -> Queue.push { held_value } pending) target

  let cleanup t =
    while not (Queue.is_empty t.pending) do
      let entry = Queue.pop t.pending in
      t.callback entry.held_value
    done
end
