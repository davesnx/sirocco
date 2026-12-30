open Engine_ast

(* Scope tree implementation for the JavaScript scope analyzer.

   Follows brimstone's scope_tree.rs architecture:
   - Flat array of scope nodes indexed by integer IDs
   - Parent pointers for upward traversal
   - 4-phase VM location assignment
   - O(1) capture detection via enclosing_scope pointers *)

(* {1 Identifiers} *)

type scope_node_id = int
type function_id = int

(* {1 Scope Node Kinds} *)

type scope_node_kind =
  | Global
  | Module
  | Function of { func_id : function_id; is_arrow : bool; is_expression : bool }
  | FunctionBody
  | Block
  | Switch
  | Class
  | CatchBody
  | With
  | Eval of { is_direct : bool; is_strict : bool }
  | StaticInitializer

let is_hoist_target = function
  | Global | Module | Function _ | FunctionBody | Eval _ | StaticInitializer ->
      true
  | Block | Switch | Class | CatchBody | With -> false

(* {1 Binding Kinds} *)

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

let is_lexically_scoped = function
  | BConst | BLet | BClass _ | BCatchParameter | BImport _
  | BDefaultExportExpression ->
      true
  | BFunction { is_lexical; _ } -> is_lexical
  | BVar | BFunctionParameter _ | BImplicitThis _ | BImplicitArguments
  | BImplicitNewTarget | BDerivedConstructor | BHomeObject | BPrivateName ->
      false

let is_immutable = function
  | BConst -> true
  | BClass { in_body_scope } -> in_body_scope
  | BImport _ -> true
  | _ -> false

let has_tdz = function
  | BConst | BLet | BClass _ | BCatchParameter | BFunctionParameter _
  | BDefaultExportExpression ->
      true
  | _ -> false

(* {1 VM Locations} *)

type vm_location =
  | VGlobal
  | VArgument of int
  | VLocalRegister of int
  | VScope of { scope_id : scope_node_id; index : int }
  | VModuleScope of { scope_id : scope_node_id; index : int }
  | VEvalVar
  | VWithVar

(* {1 Bindings} *)

type binding = {
  kind : binding_kind;
  index : int;
  mutable is_captured : bool;
  mutable is_exported : bool;
  mutable force_vm_scope : bool;
  mutable needs_tdz_check : bool;
  mutable init_pos : int;
  mutable vm_location : vm_location option;
}

let make_binding kind ~index =
  {
    kind;
    index;
    is_captured = false;
    is_exported = false;
    force_vm_scope = false;
    needs_tdz_check = false;
    init_pos = -1;
    vm_location = None;
  }

(* {1 Ordered Bindings Map} *)

module Bindings = struct
  (* Insertion-ordered string->binding map.
     Uses a Hashtbl for O(1) lookup and a list for insertion order. *)
  type entry = { name : string; binding : binding }

  type t = {
    tbl : (string, binding) Hashtbl.t;
    mutable entries : entry list; (* reversed; reversed on iteration *)
  }

  let create () = { tbl = Hashtbl.create 8; entries = [] }
  let find_opt t name = Hashtbl.find_opt t.tbl name

  let add t name binding =
    Hashtbl.replace t.tbl name binding;
    t.entries <- { name; binding } :: t.entries

  let mem t name = Hashtbl.mem t.tbl name
  let length t = Hashtbl.length t.tbl
  let iter f t = List.iter (fun e -> f (e.name, e.binding)) (List.rev t.entries)

  let fold f acc t =
    List.fold_left
      (fun acc e -> f acc (e.name, e.binding))
      acc (List.rev t.entries)

  let to_list t = List.rev_map (fun e -> (e.name, e.binding)) t.entries
end

(* {1 Scope Nodes} *)

type scope_node = {
  id : scope_node_id;
  parent : scope_node_id option;
  kind : scope_node_kind;
  bindings : Bindings.t;
  extra_var_names : (string, unit) Hashtbl.t;
  mutable num_bindings : int;
  mutable supports_dynamic_access : bool;
  mutable supports_dynamic_bindings : bool;
  mutable allow_empty_vm_node : bool;
  enclosing_scope : scope_node_id;
  enclosed_scopes : scope_node_id list ref;
  mutable num_local_registers : int;
  mutable vm_scope : scope_node_id option;
}

(* {1 VM Scope Nodes} *)

type vm_scope_node = { vm_bindings : string array }

(* {1 Resolution Results} *)

type resolved_use =
  | Resolved of {
      scope_id : scope_node_id;
      binding : binding;
      is_capture : bool;
    }
  | UnresolvedDynamic
  | UnresolvedGlobal

(* {1 Well-Known Names} *)

let this_name = "this"
let arguments_name = "arguments"
let new_target_name = "%new.target"
let constructor_name = "%constructor"
let home_object_name = "%homeObject"
let static_home_object_name = "%staticHomeObject"
let default_export_name = "default"
let shadowed_slot_name = "%shadowed"
let realm_slot_name = "%realm"
let module_slot_name = "%module"
let class_field_slot_name = "%classField"
let anonymous_default_export_name = "%defaultExport"

(* {1 Analysis Result} *)

type analysis_error = { loc : Location.t; message : string }

type analysis_result = { scope_tree : t; errors : analysis_error list }

(* {1 Scope Tree} *)
and t = {
  nodes : scope_node array ref;
      (** Flat array of all AST scope nodes. Grows dynamically. *)
  vm_nodes : vm_scope_node array ref;
      (** Flat array of VM scope nodes. Grows dynamically. *)
  mutable num_nodes : int;
  mutable num_vm_nodes : int;
  mutable current_node_id : scope_node_id;
  mutable next_func_id : function_id;
}

let initial_capacity = 64

let grow_nodes tree =
  let old = !(tree.nodes) in
  let old_len = Array.length old in
  let new_len = old_len * 2 in
  let new_arr = Array.make new_len old.(0) in
  Array.blit old 0 new_arr 0 old_len;
  tree.nodes := new_arr

let grow_vm_nodes tree =
  let old = !(tree.vm_nodes) in
  let old_len = Array.length old in
  let new_len = max (old_len * 2) 8 in
  let dummy = { vm_bindings = [||] } in
  let new_arr = Array.make new_len dummy in
  Array.blit old 0 new_arr 0 old_len;
  tree.vm_nodes := new_arr

let make_scope_node ~id ~parent ~kind ~enclosing_scope =
  {
    id;
    parent;
    kind;
    bindings = Bindings.create ();
    extra_var_names = Hashtbl.create 4;
    num_bindings = 0;
    supports_dynamic_access = false;
    supports_dynamic_bindings = false;
    allow_empty_vm_node = false;
    enclosing_scope;
    enclosed_scopes = ref [];
    num_local_registers = 0;
    vm_scope = None;
  }

let add_node tree node =
  if tree.num_nodes >= Array.length !(tree.nodes) then grow_nodes tree;
  !(tree.nodes).(tree.num_nodes) <- node;
  tree.num_nodes <- tree.num_nodes + 1

let add_vm_node tree vm_node =
  if tree.num_vm_nodes >= Array.length !(tree.vm_nodes) then grow_vm_nodes tree;
  !(tree.vm_nodes).(tree.num_vm_nodes) <- vm_node;
  let id = tree.num_vm_nodes in
  tree.num_vm_nodes <- tree.num_vm_nodes + 1;
  id

let create_with_root kind =
  let root = make_scope_node ~id:0 ~parent:None ~kind ~enclosing_scope:0 in
  (* Add implicit this binding *)
  let this_binding =
    make_binding (BImplicitThis { in_derived_constructor = false }) ~index:0
  in
  Bindings.add root.bindings this_name this_binding;
  root.num_bindings <- 1;
  let dummy = root in
  let nodes = Array.make initial_capacity dummy in
  nodes.(0) <- root;
  let vm_dummy = { vm_bindings = [||] } in
  let tree =
    {
      nodes = ref nodes;
      vm_nodes = ref (Array.make 8 vm_dummy);
      num_nodes = 1;
      num_vm_nodes = 0;
      current_node_id = 0;
      next_func_id = 0;
    }
  in
  tree

let create_global () = create_with_root Global
let create_module () = create_with_root Module
let root_id _tree = 0
let num_nodes tree = tree.num_nodes
let current_id tree = tree.current_node_id

let get_node tree id =
  if id < 0 || id >= tree.num_nodes then
    failwith
      (Printf.sprintf "Scope.get_node: invalid id %d (num_nodes=%d)" id
         tree.num_nodes)
  else !(tree.nodes).(id)

let current_node tree = get_node tree tree.current_node_id

let get_vm_node tree vm_id =
  if vm_id < 0 || vm_id >= tree.num_vm_nodes then
    failwith
      (Printf.sprintf "Scope.get_vm_node: invalid id %d (num_vm_nodes=%d)" vm_id
         tree.num_vm_nodes)
  else !(tree.vm_nodes).(vm_id)

let vm_scope_num_slots tree node_id =
  let node = get_node tree node_id in
  match node.vm_scope with
  | None -> 0
  | Some vm_id ->
      let vm_node = get_vm_node tree vm_id in
      Array.length vm_node.vm_bindings

let find_binding_in_current_scope tree name =
  let node = current_node tree in
  Bindings.find_opt node.bindings name

let find_function_scope tree func_id =
  let result = ref None in
  for i = 0 to tree.num_nodes - 1 do
    let node = get_node tree i in
    match node.kind with
    | Function { func_id = fid; _ } when fid = func_id -> result := Some node.id
    | _ -> ()
  done;
  !result

(** Find child scopes of a given parent, in order. *)
let child_scopes tree parent_id =
  let result = ref [] in
  for i = tree.num_nodes - 1 downto 0 do
    let node = get_node tree i in
    if node.parent = Some parent_id then result := node.id :: !result
  done;
  !result

let next_function_id tree =
  let id = tree.next_func_id in
  tree.next_func_id <- tree.next_func_id + 1;
  id

(* {2 Enclosing Scope Computation} *)

(* {2 Scope Construction} *)

let enter_scope tree kind =
  let parent_id = tree.current_node_id in
  let new_id = tree.num_nodes in
  let enclosing_scope =
    match kind with
    | Global | Module | Function _ | Eval _ -> new_id (* self *)
    | StaticInitializer -> new_id (* acts as a function-like scope *)
    | FunctionBody ->
        (* FunctionBody shares enclosing scope with parent Function *)
        let parent = get_node tree parent_id in
        parent.enclosing_scope
    | Block | Switch | Class | CatchBody | With ->
        let parent = get_node tree parent_id in
        parent.enclosing_scope
  in
  let node =
    make_scope_node ~id:new_id ~parent:(Some parent_id) ~kind ~enclosing_scope
  in
  (* For FunctionBody, copy parent's bindings into extra_var_names so we can
     detect conflicts between body declarations and parameters *)
  (match kind with
  | FunctionBody ->
      let parent = get_node tree parent_id in
      Bindings.iter
        (fun (name, _) -> Hashtbl.replace node.extra_var_names name ())
        parent.bindings
  | _ -> ());
  add_node tree node;
  tree.current_node_id <- new_id;
  new_id

let exit_scope tree =
  let node = current_node tree in
  match node.parent with
  | Some parent_id -> tree.current_node_id <- parent_id
  | None -> failwith "Scope.exit_scope: cannot exit root scope"

(* {2 Binding Addition} *)

(* Walk up scope chain to find the hoist target for var-scoped bindings *)
let rec find_hoist_target tree scope_id =
  let node = get_node tree scope_id in
  if is_hoist_target node.kind then scope_id
  else
    match node.parent with
    | Some parent_id -> find_hoist_target tree parent_id
    | None -> scope_id (* shouldn't happen *)

(* Check if there's a with scope between current scope and hoist target *)
let rec has_with_between tree scope_id hoist_id =
  if scope_id = hoist_id then false
  else
    let node = get_node tree scope_id in
    match node.kind with
    | With -> true
    | _ -> (
        match node.parent with
        | Some parent_id -> has_with_between tree parent_id hoist_id
        | None -> false)

(* Add extra_var_names to intermediate scopes between current and hoist target *)
let rec propagate_var_name tree scope_id hoist_id name =
  if scope_id = hoist_id then ()
  else
    let node = get_node tree scope_id in
    Hashtbl.replace node.extra_var_names name ();
    match node.parent with
    | Some parent_id -> propagate_var_name tree parent_id hoist_id name
    | None -> ()

let add_lexically_scoped_binding tree name kind =
  let node = current_node tree in
  (* If already declared in this scope (e.g. by a hoisting pre-pass), return it *)
  match Bindings.find_opt node.bindings name with
  | Some existing -> existing
  | None ->
      let index = node.num_bindings in
      node.num_bindings <- index + 1;
      let binding = make_binding kind ~index in
      (* In Switch scopes, TDZ is always needed (can't analyze across cases) *)
      (match node.kind with
      | Switch -> if has_tdz kind then binding.needs_tdz_check <- true
      | _ -> ());
      (* In Global scope, lexical bindings must be in VM scope *)
      (match node.kind with
      | Global -> binding.force_vm_scope <- true
      | _ -> ());
      Bindings.add node.bindings name binding;
      binding

let add_var_scoped_binding tree name kind =
  let current = tree.current_node_id in
  let hoist_id = find_hoist_target tree current in
  let hoist_node = get_node tree hoist_id in
  let in_with = has_with_between tree current hoist_id in
  (* Propagate name to intermediate scopes for conflict detection *)
  propagate_var_name tree current hoist_id name;
  match Bindings.find_opt hoist_node.bindings name with
  | Some existing ->
      (* Binding already exists at hoist target *)
      if in_with then existing.vm_location <- Some VWithVar;
      existing
  | None ->
      let index = hoist_node.num_bindings in
      hoist_node.num_bindings <- index + 1;
      let binding = make_binding kind ~index in
      (* Assign early VM locations for certain scope kinds *)
      (if in_with then binding.vm_location <- Some VWithVar
       else
         match hoist_node.kind with
         | Global -> (
             match kind with
             | BVar -> ()
             | _ -> binding.vm_location <- Some VGlobal)
         | Eval { is_strict = false; _ } -> binding.vm_location <- Some VEvalVar
         | _ -> ());
      Bindings.add hoist_node.bindings name binding;
      binding

let add_binding tree name kind =
  if is_lexically_scoped kind then add_lexically_scoped_binding tree name kind
  else add_var_scoped_binding tree name kind

(* {2 Binding Resolution} *)

(* Get the function_id of the enclosing function for a scope, or None for global/eval *)
let lookup_enclosing_function tree scope_id =
  let node = get_node tree scope_id in
  let enc = get_node tree node.enclosing_scope in
  match enc.kind with Function { func_id; _ } -> Some func_id | _ -> None

let resolve_use tree use_scope_id name (loc : Location.t) =
  let use_func = lookup_enclosing_function tree use_scope_id in
  let rec walk scope_id =
    let node = get_node tree scope_id in
    (* Check for lazy implicit bindings *)
    let _maybe_add_implicit () =
      if String.equal name arguments_name then
        match node.kind with
        | Function { is_arrow = false; _ } ->
            if not (Bindings.mem node.bindings arguments_name) then (
              let index = node.num_bindings in
              node.num_bindings <- index + 1;
              let b = make_binding BImplicitArguments ~index in
              Bindings.add node.bindings arguments_name b)
        | _ -> ()
      else if String.equal name new_target_name then
        match node.kind with
        | Function { is_arrow = false; _ } ->
            if not (Bindings.mem node.bindings new_target_name) then (
              let index = node.num_bindings in
              node.num_bindings <- index + 1;
              let b = make_binding BImplicitNewTarget ~index in
              Bindings.add node.bindings new_target_name b)
        | _ -> ()
    in
    _maybe_add_implicit ();
    match Bindings.find_opt node.bindings name with
    | Some binding ->
        (* Found the binding - check for capture *)
        let def_func = lookup_enclosing_function tree node.id in
        let is_capture =
          match (def_func, use_func) with
          | Some d, Some u -> d <> u
          | None, Some _ -> true (* global def, function use = capture *)
          | _ -> false
        in
        if is_capture then binding.is_captured <- true;
        (* TDZ check: same function, use before init *)
        (if has_tdz binding.kind && binding.init_pos >= 0 then
           let use_pos = (loc.start.line * 10000) + loc.start.column in
           if use_pos < binding.init_pos then binding.needs_tdz_check <- true);
        (* Force VM scope for class body name and home object *)
        (match binding.kind with
        | BClass { in_body_scope = true } -> binding.force_vm_scope <- true
        | BHomeObject -> binding.force_vm_scope <- true
        | _ -> ());
        Resolved { scope_id = node.id; binding; is_capture }
    | None -> (
        if
          (* Not found in this scope *)
          node.supports_dynamic_bindings && not (String.equal name this_name)
        then UnresolvedDynamic
        else
          match node.parent with
          | Some parent_id -> walk parent_id
          | None -> (
              (* Reached root without finding binding *)
              match node.kind with
              | Eval _ -> UnresolvedDynamic
              | _ -> UnresolvedGlobal))
  in
  walk use_scope_id

(* {2 Dynamic Access} *)

let support_dynamic_access tree scope_id =
  let rec walk id =
    let node = get_node tree id in
    if node.supports_dynamic_access then () (* already propagated *)
    else (
      node.supports_dynamic_access <- true;
      (* Lazily add implicit bindings in function scopes *)
      (match node.kind with
      | Function { is_arrow = false; _ } ->
          if not (Bindings.mem node.bindings arguments_name) then (
            let index = node.num_bindings in
            node.num_bindings <- index + 1;
            let b = make_binding BImplicitArguments ~index in
            Bindings.add node.bindings arguments_name b);
          if not (Bindings.mem node.bindings new_target_name) then (
            let index = node.num_bindings in
            node.num_bindings <- index + 1;
            let b = make_binding BImplicitNewTarget ~index in
            Bindings.add node.bindings new_target_name b)
      | _ -> ());
      match node.parent with Some parent_id -> walk parent_id | None -> ())
  in
  walk scope_id

let mark_sloppy_direct_eval tree scope_id =
  let hoist_id = find_hoist_target tree scope_id in
  let hoist_node = get_node tree hoist_id in
  hoist_node.supports_dynamic_bindings <- true

(* {2 VM Scope Construction} *)

let finish_vm_scope_node tree node_id num_extra_slots =
  let node = get_node tree node_id in
  (* Collect bindings that need to go into a VM scope *)
  let vm_binding_names = ref [] in
  let vm_slot_count = ref 0 in
  (* Add realm/module slot as first slot for global/module scopes *)
  (match node.kind with
  | Global ->
      vm_binding_names := [ realm_slot_name ];
      vm_slot_count := 1
  | Module ->
      vm_binding_names := [ module_slot_name ];
      vm_slot_count := 1
  | _ -> ());
  (* Add extra slots (for mapped arguments or class fields) *)
  for _ = 1 to num_extra_slots do
    vm_binding_names := shadowed_slot_name :: !vm_binding_names;
    incr vm_slot_count
  done;
  let needs_vm_node = ref false in
  Bindings.iter
    (fun (name, binding) ->
      let needs_vm_scope =
        (binding.is_captured || binding.force_vm_scope
        || (match binding.kind with BPrivateName -> true | _ -> false)
        || (match binding.kind with BImport _ -> true | _ -> false)
           (* Imports ALWAYS need VM scope — they are live bindings
              resolved through the module environment, not local values *)
        || (match node.kind with
           | Module ->
               binding.is_exported
               (* Exports ALWAYS need VM scope — their values must persist
                 after module execution for importers to access them *)
           | _ -> false)
        || node.supports_dynamic_access
           && not
                (String.equal name this_name
                && match node.kind with Global | Module -> true | _ -> false))
        &&
        match binding.vm_location with
        | Some VEvalVar | Some VWithVar | Some VGlobal -> false
        | _ -> true
      in
      if needs_vm_scope then (
        needs_vm_node := true;
        let index = !vm_slot_count in
        vm_slot_count := index + 1;
        vm_binding_names := name :: !vm_binding_names;
        (* Determine scope vs module scope. ALL bindings in a Module scope
           use VModuleScope so they go through shared mutable cells for live
           binding semantics. *)
        let loc =
          match node.kind with
          | Module ->
              VModuleScope { scope_id = 0 (* placeholder, set below *); index }
          | _ -> VScope { scope_id = 0 (* placeholder, set below *); index }
        in
        binding.vm_location <- Some loc;
        (* Bindings in VM scope with TDZ get conservative TDZ checks *)
        if has_tdz binding.kind then
          match binding.kind with
          | BFunctionParameter _ -> () (* always initialized *)
          | _ -> binding.needs_tdz_check <- true))
    node.bindings;
  (* Global scope bindings also get TDZ checks *)
  (match node.kind with
  | Global ->
      Bindings.iter
        (fun (_name, binding) ->
          if has_tdz binding.kind then binding.needs_tdz_check <- true)
        node.bindings
  | _ -> ());
  (* Create VM scope node if needed *)
  let should_create =
    !needs_vm_node || num_extra_slots > 0 || node.supports_dynamic_bindings
    || node.allow_empty_vm_node
  in
  if should_create then (
    let names = Array.of_list (List.rev !vm_binding_names) in
    let vm_id = add_vm_node tree { vm_bindings = names } in
    node.vm_scope <- Some vm_id;
    (* Fix up the placeholder scope_ids in bindings.
       Use the scope_node_id (not vm_id) so the bytecode generator can
       find the correct scope depth via the scope_node hierarchy. *)
    Bindings.iter
      (fun (_name, binding) ->
        match binding.vm_location with
        | Some (VScope { scope_id = 0; index }) ->
            binding.vm_location <- Some (VScope { scope_id = node_id; index })
        | Some (VModuleScope { scope_id = 0; index }) ->
            binding.vm_location <-
              Some (VModuleScope { scope_id = node_id; index })
        | _ -> ())
      node.bindings);
  (* Register this scope in the enclosing function/global's enclosed_scopes *)
  let enc = get_node tree node.enclosing_scope in
  enc.enclosed_scopes := node_id :: !(enc.enclosed_scopes)

let finish_vm_scope_tree tree =
  (* For each function/global/eval scope, assign LocalRegister to all
     remaining unlocated bindings *)
  for i = 0 to tree.num_nodes - 1 do
    let node = !(tree.nodes).(i) in
    match node.kind with
    | Global | Module | Function _ | Eval _ | StaticInitializer ->
        let register_count = ref 0 in
        (* Iterate enclosed scopes in reverse (order they were pushed) *)
        let enclosed = List.rev !(node.enclosed_scopes) in
        List.iter
          (fun scope_id ->
            let scope = get_node tree scope_id in
            Bindings.iter
              (fun (_name, binding) ->
                match binding.vm_location with
                | None ->
                    (* Skip bindings that don't need registers *)
                    let skip =
                      match binding.kind with
                      | BImplicitThis _ | BHomeObject
                      | BClass { in_body_scope = true } ->
                          true
                      | _ -> false
                    in
                    if not skip then (
                      binding.vm_location <-
                        Some (VLocalRegister !register_count);
                      incr register_count)
                | Some _ -> () (* already has a location *))
              scope.bindings)
          enclosed;
        node.num_local_registers <- !register_count
    | _ -> ()
  done
