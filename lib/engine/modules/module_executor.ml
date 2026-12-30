(** Module executor — implements ES2024 16.2.1.5.2 InnerModuleEvaluation.

    Uses Tarjan's SCC algorithm (same pattern as linking) to evaluate modules in
    the correct dependency order. Handles circular dependencies by detecting
    SCCs and evaluating the cycle root first. *)

open Base
open Engine_value
open Engine_analyzer
open Module_record

type executor_state = { mutable stack : source_text_module list }
(** Executor state for Tarjan's SCC algorithm *)

(** Execute a single module's bytecode in its module environment. This is
    analogous to VM.execute_program but uses the module's own environment
    instead of the global environment. *)

(** Allocate de_slots and me_module_cells for the module env based on the scope
    analysis. Each slot gets a shared mutable cell (Value.t ref). *)
let allocate_module_slots (m : source_text_module) =
  let scope_tree = m.analysis.scope_tree in
  let root_id = Scope.root_id scope_tree in
  let num_slots = Scope.vm_scope_num_slots scope_tree root_id in
  if num_slots > 0 then
    match m.module_env with
    | Some (Env_module me) -> (
        (* Allocate de_slots (still needed for scope chain traversal) *)
        me.me_declarative.de_slots <-
          Array.create ~len:num_slots Value.Undefined;
        (* Allocate me_module_cells — one shared ref cell per slot *)
        let cells = Array.init num_slots ~f:(fun _i -> ref Value.Undefined) in
        me.me_module_cells <- cells;
        (* For local exports, wire up the export_cells table to point to the
           same ref cells. This way resolve_export can hand out references
           that alias the runtime slot. *)
        let root_node = Scope.get_node scope_tree root_id in
        match root_node.vm_scope with
        | Some vm_scope_id ->
            let vm_node = Scope.get_vm_node scope_tree vm_scope_id in
            let slot_names = vm_node.vm_bindings in
            Array.iteri slot_names ~f:(fun i name ->
                if i < num_slots then
                  (* Register this cell in export_cells so importers can
                     alias it *)
                  Hashtbl.set m.export_cells ~key:name ~data:cells.(i))
        | None -> ())
    | _ -> ()

let execute_module_body ctx (m : source_text_module) =
  let env =
    match m.module_env with
    | Some e -> e
    | None -> failwith "Module environment not set"
  in
  (* Execute the module's bytecode in the module env *)
  let vm_ctx : Engine_vm.Vm.context = ctx in
  Engine_vm.Vm.execute_module_function vm_ctx m.bytecode ~scope:env

(** Create a module namespace object. The namespace object has a null prototype,
    is non-extensible, and contains all exported bindings as read-only
    properties. *)
let rec create_namespace ctx (m : source_text_module) =
  match m.namespace_obj with
  | Some ns -> ns
  | None ->
      let ns = Js_object.create () in
      (* Collect all exported names *)
      let names = get_exported_names m in
      List.iter names ~f:(fun name ->
          (* Resolve the export to get the actual value *)
          let resolved = Module_linker.resolve_export m name ~resolve_set:[] in
          match resolved with
          | ResolvedLocal { live_cell; _ } ->
              (* Read the live cell value — always current *)
              Js_object.set_property ns name !live_cell
          | ResolvedNamespace dep ->
              let dep_ns = create_namespace ctx dep in
              Js_object.set_property ns name (Value.Object dep_ns)
          | _ -> ());
      (* Set @@toStringTag *)
      Js_object.set_property ns "@@toStringTag"
        (Value.String (Js_string.of_string "Module"));
      m.namespace_obj <- Some ns;
      ns

(** Set up namespace imports — called after all modules are evaluated. For
    `import * as ns from '...'`, creates the namespace object and stores it in
    the importing module's environment. *)
let wire_namespace_imports ctx (m : source_text_module) =
  Array.iter m.import_entries ~f:(fun ie ->
      match ie.ie_import_name with
      | ImportNamespace -> (
          match find_request_index m ie.ie_module_request with
          | Some idx -> (
              match m.loaded_modules.(idx) with
              | Some dep -> (
                  let ns = create_namespace ctx dep in
                  (* Store namespace in the module's environment *)
                  match m.module_env with
                  | Some (Env_module me) ->
                      (* Add as a declarative binding *)
                      Stdlib.Hashtbl.replace me.me_declarative.de_bindings
                        ie.ie_local_name
                        {
                          bd_value = Value.Object ns;
                          bd_initialized = true;
                          bd_mutable = false;
                        }
                  | _ -> ())
              | None -> ())
          | None -> ())
      | _ -> ())

(** Copy values from me_module_cells back to de_bindings (hash table) so that
    other modules can read them via Environment.get_binding (name-based). Also
    syncs de_slots from cells for consistency. *)
let sync_cells_to_bindings (m : source_text_module) =
  let scope_tree = m.analysis.scope_tree in
  let root_id = Scope.root_id scope_tree in
  let root_node = Scope.get_node scope_tree root_id in
  match (m.module_env, root_node.vm_scope) with
  | Some (Env_module me), Some vm_scope_id ->
      let vm_node = Scope.get_vm_node scope_tree vm_scope_id in
      let slot_names = vm_node.vm_bindings in
      Array.iteri slot_names ~f:(fun i name ->
          if i < Array.length me.me_module_cells then (
            let v = !(me.me_module_cells.(i)) in
            (* Keep de_slots in sync *)
            if i < Array.length me.me_declarative.de_slots then
              me.me_declarative.de_slots.(i) <- v;
            (* Skip special internal names *)
            if not (String.is_prefix name ~prefix:"%") then
              Stdlib.Hashtbl.replace me.me_declarative.de_bindings name
                { bd_value = v; bd_initialized = true; bd_mutable = true }))
  | _ -> ()

(** Populate the me_module_cells for import bindings by aliasing them to the
    exporter's cells. This is the key to live binding semantics — both importer
    and exporter share the same Value.t ref, so mutations are visible across
    modules. For namespace imports, we create a fresh cell holding the namespace
    object. *)
let populate_import_cells ctx (m : source_text_module) =
  let scope_tree = m.analysis.scope_tree in
  let root_id = Scope.root_id scope_tree in
  let root_node = Scope.get_node scope_tree root_id in
  match (m.module_env, root_node.vm_scope) with
  | Some (Env_module me), Some vm_scope_id ->
      let vm_node = Scope.get_vm_node scope_tree vm_scope_id in
      let slot_names = vm_node.vm_bindings in
      (* For each import entry, find the corresponding slot and alias the cell *)
      Array.iter m.import_entries ~f:(fun ie ->
          (* Find the slot index for this import's local name *)
          let slot_idx =
            Array.findi slot_names ~f:(fun _i name ->
                String.equal name ie.ie_local_name)
          in
          match slot_idx with
          | Some (idx, _) when idx < Array.length me.me_module_cells -> (
              match ie.ie_import_name with
              | ImportNamespace -> (
                  match
                    Module_record.find_request_index m ie.ie_module_request
                  with
                  | Some req_idx -> (
                      match m.loaded_modules.(req_idx) with
                      | Some dep ->
                          let ns = create_namespace ctx dep in
                          (* Namespace imports get their own cell *)
                          me.me_module_cells.(idx) <- ref (Value.Object ns)
                      | None -> ())
                  | None -> ())
              | ImportDefault -> (
                  match
                    Module_record.find_request_index m ie.ie_module_request
                  with
                  | Some req_idx -> (
                      match m.loaded_modules.(req_idx) with
                      | Some dep -> (
                          let resolved =
                            Module_linker.resolve_export dep "default"
                              ~resolve_set:[]
                          in
                          match resolved with
                          | ResolvedLocal { live_cell; _ } ->
                              (* Alias the cell — this is the live binding! *)
                              me.me_module_cells.(idx) <- live_cell
                          | _ -> ())
                      | None -> ())
                  | None -> ())
              | ImportNamed import_name -> (
                  match
                    Module_record.find_request_index m ie.ie_module_request
                  with
                  | Some req_idx -> (
                      match m.loaded_modules.(req_idx) with
                      | Some dep -> (
                          let resolved =
                            Module_linker.resolve_export dep import_name
                              ~resolve_set:[]
                          in
                          match resolved with
                          | ResolvedLocal { live_cell; _ } ->
                              (* Alias the cell — this is the live binding! *)
                              me.me_module_cells.(idx) <- live_cell
                          | _ -> ())
                      | None -> ())
                  | None -> ()))
          | _ ->
              (* Import isn't in VM scope — resolved through me_imports *)
              ())
  | _ -> ()

(** Inner module evaluation — Tarjan's SCC DFS. Returns the next available DFS
    index. *)
let rec inner_evaluate ctx (es : executor_state) m index =
  match m.state with
  | Evaluating | Evaluated -> index
  | Linked ->
      m.state <- Evaluating;
      m.dfs_index <- index;
      m.dfs_ancestor_index <- index;
      let index = index + 1 in
      es.stack <- m :: es.stack;

      (* Recursively evaluate dependencies first *)
      let index =
        Array.foldi m.loaded_modules ~init:index ~f:(fun _i idx dep_opt ->
            match dep_opt with
            | Some dep ->
                let idx = inner_evaluate ctx es dep idx in
                (* Tarjan lowlink update *)
                (match dep.state with
                | Evaluating ->
                    m.dfs_ancestor_index <-
                      Int.min m.dfs_ancestor_index dep.dfs_ancestor_index
                | _ -> ());
                (* Check if dependency had an evaluation error *)
                (match dep.evaluation_error with
                | Some _ ->
                    if Option.is_none m.evaluation_error then
                      m.evaluation_error <- dep.evaluation_error
                | None -> ());
                idx
            | None -> idx)
      in

      (* Allocate de_slots for the module env, then populate import binding
         slots before executing the module body. Dependencies have been
         evaluated at this point, so their export values are available. *)
      if Option.is_none m.evaluation_error then (
        allocate_module_slots m;
        populate_import_cells ctx m);

      (* Execute this module's body (synchronous, no top-level await) *)
      (if Option.is_none m.evaluation_error then
         match execute_module_body ctx m with
         | Ok _v ->
             (* Copy export values from me_module_cells to de_bindings so
                they're accessible by name for importers using get_binding *)
             sync_cells_to_bindings m;
             (* Wire up namespace imports after execution *)
             wire_namespace_imports ctx m
         | Error exn_val -> m.evaluation_error <- Some exn_val);

      (* SCC root detection *)
      (if m.dfs_index = m.dfs_ancestor_index then
         let rec pop_stack () =
           match es.stack with
           | [] -> ()
           | top :: rest ->
               es.stack <- rest;
               top.state <- Evaluated;
               if not (top.id = m.id) then pop_stack ()
         in
         pop_stack ());
      index
  | _ ->
      failwith
        (Stdlib.Printf.sprintf "Cannot evaluate module in state %s"
           (match m.state with
           | New -> "New"
           | Unlinked -> "Unlinked"
           | Linking -> "Linking"
           | _ -> "Unknown"))

(** Evaluate a module and all its dependencies. Returns Ok(namespace_value) or
    Error(exception_value). *)
let evaluate ctx m =
  let es = { stack = [] } in
  let (_ : int) = inner_evaluate ctx es m 0 in
  assert (List.is_empty es.stack);
  match m.evaluation_error with
  | Some err -> Error err
  | None -> Ok (Value.Object (create_namespace ctx m))

(** Dynamic import handler — synchronously loads, links, evaluates a module and
    returns its namespace object. Registered on the VM context so import()
    expressions work inside module code. *)
let make_dynamic_import_handler loader ctx ~referrer ~specifier =
  match Module_linker.resolve_specifier ~referrer ~specifier with
  | Error e -> Error (Value.String (Js_string.of_string e))
  | Ok resolved_path -> (
      match Module_loader.load loader ~entry_path:resolved_path with
      | Error e -> Error (Value.String (Js_string.of_string e))
      | Ok m -> (
          match m.state with
          | Evaluated ->
              (* Already evaluated — just return the namespace *)
              Ok (Value.Object (create_namespace ctx m))
          | _ -> (
              match Module_linker.link m with
              | Error e -> Error (Value.String (Js_string.of_string e))
              | Ok () -> evaluate ctx m)))

(** Full module pipeline: load, link, evaluate. *)
let run_module ctx loader ~entry_path =
  (* Register dynamic import handler so import() works inside modules *)
  Engine_vm.Vm.set_dynamic_import_handler ctx
    (make_dynamic_import_handler loader);
  match Module_loader.load loader ~entry_path with
  | Error e -> Error (Value.String (Js_string.of_string e))
  | Ok m -> (
      match Module_linker.link m with
      | Error e -> Error (Value.String (Js_string.of_string e))
      | Ok () -> evaluate ctx m)
