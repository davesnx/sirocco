(** Module linker — implements ES2024 16.2.1.5.1 InnerModuleLinking.

    Uses Tarjan's SCC algorithm for cycle detection. Wires up live bindings
    between importer and exporter module environments. *)

open Base
open Engine_value
open Module_record

(** Normalize a file path by resolving . and .. components. *)
let normalize_path path =
  let parts = String.split path ~on:'/' in
  let rec simplify acc = function
    | [] -> List.rev acc
    | "." :: rest -> simplify acc rest
    | ".." :: rest -> (
        match acc with
        | [] -> simplify acc rest
        | _ :: acc' -> simplify acc' rest)
    | "" :: rest when not (List.is_empty acc) ->
        simplify acc rest (* skip empty segments from double slashes *)
    | part :: rest -> simplify (part :: acc) rest
  in
  let simplified = simplify [] parts in
  let result = String.concat ~sep:"/" simplified in
  if String.is_prefix path ~prefix:"/" then "/" ^ result else result

(** Resolve a module specifier relative to a referrer path. Handles relative
    paths (./foo, ../bar) and absolute paths. *)
let resolve_specifier ~referrer ~specifier =
  if
    String.is_prefix specifier ~prefix:"./"
    || String.is_prefix specifier ~prefix:"../"
  then
    (* Relative path *)
    let dir = Stdlib.Filename.dirname referrer in
    let combined = normalize_path (Stdlib.Filename.concat dir specifier) in
    (* Normalize the path — try with extensions *)
    let try_paths =
      [
        combined;
        combined ^ ".mjs";
        combined ^ ".js";
        combined ^ ".json";
        Stdlib.Filename.concat combined "index.mjs";
        Stdlib.Filename.concat combined "index.js";
      ]
    in
    let found = List.find try_paths ~f:(fun p -> Stdlib.Sys.file_exists p) in
    match found with
    | Some p -> Ok p
    | None ->
        Error
          (Stdlib.Printf.sprintf "Cannot find module '%s' from '%s'" specifier
             referrer)
  else if String.is_prefix specifier ~prefix:"/" then Ok specifier
  else
    (* Bare specifier — for now just error, node_modules lookup is future work *)
    Error
      (Stdlib.Printf.sprintf
         "Cannot resolve bare specifier '%s' (node_modules not yet supported)"
         specifier)

(** Resolve an export name from a module. Implements ES2024 16.2.1.4.4
    ResolveExport. The resolve_set tracks (module_id, export_name) pairs to
    detect circularity. *)
let rec resolve_export m export_name ~(resolve_set : (int * string) list) :
    resolved_binding =
  (* Check for circularity *)
  if
    List.exists resolve_set ~f:(fun (mid, en) ->
        mid = m.id && String.equal en export_name)
  then ResolvedCircular
  else
    let resolve_set = (m.id, export_name) :: resolve_set in
    (* 1. Check local exports *)
    let local =
      Array.find m.local_export_entries ~f:(fun le ->
          String.equal le.le_export_name export_name)
    in
    match local with
    | Some le ->
        (* Get or create the live binding cell *)
        let cell =
          Hashtbl.find_or_add m.export_cells le.le_local_name
            ~default:(fun () -> ref Value.Undefined)
        in
        ResolvedLocal
          {
            source_module = m;
            binding_name = le.le_local_name;
            live_cell = cell;
          }
    | None -> (
        (* 2. Check indirect exports *)
        let indirect =
          Array.find m.indirect_export_entries ~f:(fun ine ->
              String.equal ine.ine_export_name export_name)
        in
        match indirect with
        | Some ine -> (
            if String.equal ine.ine_import_name "*" then
              (* export * as ns from '...' — resolve to namespace *)
              match find_request_index m ine.ine_module_request with
              | Some idx -> (
                  match m.loaded_modules.(idx) with
                  | Some dep -> ResolvedNamespace dep
                  | None -> ResolvedNotFound)
              | None -> ResolvedNotFound
            else
              match find_request_index m ine.ine_module_request with
              | Some idx -> (
                  match m.loaded_modules.(idx) with
                  | Some dep ->
                      resolve_export dep ine.ine_import_name ~resolve_set
                  | None -> ResolvedNotFound)
              | None -> ResolvedNotFound)
        | None ->
            (* 3. Check star exports *)
            if String.equal export_name "default" then
              (* export * does NOT re-export default *)
              ResolvedNotFound
            else
              let star_result = ref ResolvedNotFound in
              let ambiguous = ref false in
              Array.iter m.star_export_entries ~f:(fun se ->
                  if not !ambiguous then
                    match find_request_index m se.se_module_request with
                    | Some idx -> (
                        match m.loaded_modules.(idx) with
                        | Some dep -> (
                            let res =
                              resolve_export dep export_name ~resolve_set
                            in
                            match (res, !star_result) with
                            | ResolvedNotFound, _ -> ()
                            | ResolvedCircular, _ -> ()
                            | _, ResolvedNotFound -> star_result := res
                            | ( ResolvedLocal
                                  { source_module = m1; binding_name = n1; _ },
                                ResolvedLocal
                                  { source_module = m2; binding_name = n2; _ } )
                              ->
                                if not (m1.id = m2.id && String.equal n1 n2)
                                then ambiguous := true
                            | _ -> ambiguous := true)
                        | None -> ())
                    | None -> ());
              if !ambiguous then ResolvedAmbiguous else !star_result)

type linker_state = { mutable stack : source_text_module list }
(** Linker state for Tarjan's SCC algorithm *)

(** Initialize the module environment — wire up import bindings. This is called
    during linking after the module's scope is set up. *)
let initialize_environment m =
  let env =
    match m.module_env with
    | Some e -> e
    | None -> failwith "Module environment not created"
  in
  let me =
    match env with
    | Env_module me -> me
    | _ -> failwith "Expected module environment"
  in
  (* For each import entry, resolve the export from the source module
     and wire up the live binding *)
  Array.iter m.import_entries ~f:(fun ie ->
      match find_request_index m ie.ie_module_request with
      | Some idx -> (
          match m.loaded_modules.(idx) with
          | Some dep -> (
              match ie.ie_import_name with
              | ImportNamespace ->
                  (* import * as ns — namespace object will be created later *)
                  ()
              | ImportDefault -> (
                  let resolved = resolve_export dep "default" ~resolve_set:[] in
                  match resolved with
                  | ResolvedLocal
                      { source_module = _; binding_name; live_cell = _ } ->
                      (* Wire up as import binding pointing to the source module *)
                      let dep_env =
                        match dep.module_env with
                        | Some e -> e
                        | None ->
                            failwith "Dependency module environment not created"
                      in
                      Stdlib.Hashtbl.replace me.me_imports ie.ie_local_name
                        { ib_module_env = dep_env; ib_name = binding_name }
                  | _ ->
                      failwith
                        (Stdlib.Printf.sprintf
                           "Cannot resolve default export from '%s'"
                           ie.ie_module_request))
              | ImportNamed import_name -> (
                  let resolved =
                    resolve_export dep import_name ~resolve_set:[]
                  in
                  match resolved with
                  | ResolvedLocal
                      { source_module = src_mod; binding_name; live_cell = _ }
                    ->
                      let src_env =
                        match src_mod.module_env with
                        | Some e -> e
                        | None ->
                            failwith "Source module environment not created"
                      in
                      Stdlib.Hashtbl.replace me.me_imports ie.ie_local_name
                        { ib_module_env = src_env; ib_name = binding_name }
                  | ResolvedNamespace _dep_ns ->
                      (* This occurs for `import { ns } from '...'` where ns
                         is actually a namespace re-export *)
                      ()
                  | _ ->
                      failwith
                        (Stdlib.Printf.sprintf
                           "Cannot resolve import '%s' from '%s'" import_name
                           ie.ie_module_request)))
          | None -> failwith "Dependency not loaded")
      | None -> failwith "Module request not found");
  (* Also verify indirect exports are resolvable *)
  Array.iter m.indirect_export_entries ~f:(fun ine ->
      match find_request_index m ine.ine_module_request with
      | Some idx -> (
          match m.loaded_modules.(idx) with
          | Some dep -> (
              let resolved =
                resolve_export dep ine.ine_import_name ~resolve_set:[]
              in
              match resolved with
              | ResolvedNotFound ->
                  failwith
                    (Stdlib.Printf.sprintf
                       "Cannot resolve re-export '%s' from '%s'"
                       ine.ine_import_name ine.ine_module_request)
              | _ -> ())
          | None -> failwith "Dependency not loaded for re-export")
      | None -> failwith "Module request not found for re-export")

(** Inner module linking — Tarjan's SCC DFS. Returns the next available DFS
    index. *)
let rec inner_link (ls : linker_state) m index =
  match m.state with
  | Linking | Linked | Evaluated -> index
  | Unlinked ->
      m.state <- Linking;
      m.dfs_index <- index;
      m.dfs_ancestor_index <- index;
      let index = index + 1 in
      ls.stack <- m :: ls.stack;

      (* Create module environment *)
      let env = Environment.create_module_env ~specifier:m.specifier None in
      m.module_env <- Some env;

      (* Recursively link dependencies *)
      let index =
        Array.foldi m.loaded_modules ~init:index ~f:(fun _i idx dep_opt ->
            match dep_opt with
            | Some dep ->
                let idx = inner_link ls dep idx in
                (* Tarjan lowlink update *)
                (match dep.state with
                | Linking ->
                    m.dfs_ancestor_index <-
                      Int.min m.dfs_ancestor_index dep.dfs_ancestor_index
                | _ -> ());
                idx
            | None -> idx)
      in

      (* Initialize import bindings *)
      initialize_environment m;

      (* SCC root detection *)
      (if m.dfs_index = m.dfs_ancestor_index then
         let rec pop_stack () =
           match ls.stack with
           | [] -> ()
           | top :: rest ->
               ls.stack <- rest;
               top.state <- Linked;
               if not (top.id = m.id) then pop_stack ()
         in
         pop_stack ());
      index
  | _ ->
      failwith
        (Stdlib.Printf.sprintf "Cannot link module in state %s"
           (match m.state with
           | New -> "New"
           | Evaluating -> "Evaluating"
           | _ -> "Unknown"))

(** Link a module and all its dependencies. On failure, resets all stack modules
    to Unlinked. *)
let link m =
  let ls = { stack = [] } in
  match
    let (_ : int) = inner_link ls m 0 in
    ()
  with
  | () ->
      assert (List.is_empty ls.stack);
      Ok ()
  | exception exn ->
      (* Reset all modules on the stack to Unlinked *)
      List.iter ls.stack ~f:(fun sm -> sm.state <- Unlinked);
      Error (Stdlib.Printexc.to_string exn)
