(** Module record types for ES2024 Source Text Modules.

    Implements the module lifecycle: New -> Unlinked -> Linking -> Linked ->
    Evaluating -> Evaluated, with import/export entry tracking and live binding
    support via shared mutable cells. *)

open Engine_ast
open Engine_value
open Engine_bytecode
open Engine_analyzer

(** Module lifecycle state (ES2024 16.2.1.4) *)
type module_state =
  | New  (** Freshly created, not yet loaded *)
  | Unlinked  (** Dependencies loaded, not yet linked *)
  | Linking  (** Currently in the DFS linking pass *)
  | Linked  (** Linking complete, ready for evaluation *)
  | Evaluating  (** Currently in the DFS evaluation pass *)
  | Evaluated  (** Terminal state (may hold an error) *)

type live_binding = Value.t ref
(** A live binding cell — the crucial indirection for ES module semantics. Both
    importer and exporter share the same cell so that imports always see the
    latest value of the corresponding export. *)

type import_entry = {
  ie_module_request : string;  (** The module specifier (e.g. './math.mjs') *)
  ie_import_name : import_name;  (** What to import from the source module *)
  ie_local_name : string;  (** The local binding name *)
}
(** Import entry: records how a local binding maps to an export from another
    module. *)

and import_name =
  | ImportNamed of string  (** Named import: import [{ x }] from ... *)
  | ImportDefault  (** Default import: import x from ... *)
  | ImportNamespace  (** Namespace import: import * as ns from ... *)

type local_export_entry = {
  le_export_name : string;  (** The exported name *)
  le_local_name : string;  (** The local binding name *)
}
(** Local export entry: a binding exported directly from this module. *)

type indirect_export_entry = {
  ine_export_name : string;  (** The exported name *)
  ine_module_request : string;  (** The source module specifier *)
  ine_import_name : string;  (** The name in the source module *)
}
(** Indirect export entry: re-export from another module. e.g. export [{ x }]
    from './other.mjs' *)

type star_export_entry = {
  se_module_request : string;  (** The source module specifier *)
}
(** Star export entry: export * from another module. *)

(** Export resolution result *)
type resolved_binding =
  | ResolvedLocal of {
      source_module : source_text_module;
      binding_name : string;
      live_cell : live_binding;
    }
  | ResolvedNamespace of source_text_module
  | ResolvedAmbiguous
  | ResolvedCircular
  | ResolvedNotFound

and source_text_module = {
  id : int;  (** Unique module ID *)
  specifier : string;  (** Resolved canonical path *)
  source : string;  (** Raw source text *)
  (* Compiled form *)
  bytecode : Bytecode_function.program;  (** Compiled module body *)
  analysis : Scope.analysis_result;  (** Scope analysis result *)
  (* Environment *)
  mutable module_env : Value.environment option;
      (** Module environment record *)
  mutable namespace_obj : Value.obj option;  (** Module namespace object *)
  mutable import_meta : Value.obj option;  (** import.meta object *)
  (* Import/export bookkeeping — populated during parsing *)
  requested_modules : string array;  (** All import specifiers *)
  import_entries : import_entry array;
  local_export_entries : local_export_entry array;
  indirect_export_entries : indirect_export_entry array;
  star_export_entries : star_export_entry array;
  (* Live binding cells — one per local export, keyed by local name.
     Created during linking and shared between importer/exporter. *)
  export_cells : (string, live_binding) Hashtbl.t;
  (* Loaded dependencies — parallel array with requested_modules *)
  loaded_modules : source_text_module option array;
  (* Lifecycle state *)
  mutable state : module_state;
  (* Tarjan SCC algorithm indices (used in both linking and evaluation) *)
  mutable dfs_index : int;
  mutable dfs_ancestor_index : int;
  (* Evaluation error, if any *)
  mutable evaluation_error : Value.t option;
}
(** Source text module record (ES2024 16.2.1.4). All mutable fields support the
    DFS linking and evaluation algorithms. *)

(** Global module ID counter *)
let next_module_id = ref 0

let fresh_module_id () =
  let id = !next_module_id in
  Int.incr next_module_id;
  id

(** Extract import/export entries from the parsed AST. *)
let extract_entries (program : Js_ast.program) =
  let requested = Hashtbl.create (module String) in
  let imports = ref [] in
  let local_exports = ref [] in
  let indirect_exports = ref [] in
  let star_exports = ref [] in

  let add_request spec =
    if not (Hashtbl.mem requested spec) then
      Hashtbl.set requested ~key:spec ~data:()
  in

  List.iter program.body ~f:(fun stmt ->
      match stmt with
      | Js_ast.ImportDeclaration { specifiers; source; _ } ->
          let src = source.value in
          add_request src;
          List.iter specifiers ~f:(fun spec ->
              match spec with
              | Js_ast.ImportDefault { local; _ } ->
                  imports :=
                    {
                      ie_module_request = src;
                      ie_import_name = ImportDefault;
                      ie_local_name = local.name;
                    }
                    :: !imports
              | Js_ast.ImportNamed { local; imported; _ } ->
                  let import_name =
                    match imported with
                    | Some id -> id.name
                    | None -> local.name
                  in
                  imports :=
                    {
                      ie_module_request = src;
                      ie_import_name = ImportNamed import_name;
                      ie_local_name = local.name;
                    }
                    :: !imports
              | Js_ast.ImportNamespace { local; _ } ->
                  imports :=
                    {
                      ie_module_request = src;
                      ie_import_name = ImportNamespace;
                      ie_local_name = local.name;
                    }
                    :: !imports)
      | Js_ast.ExportNamedDeclaration { declaration; specifiers; source; _ }
        -> (
          (* Re-export with source *)
          match source with
          | Some src ->
              add_request src.value;
              List.iter specifiers ~f:(fun (spec : Js_ast.export_specifier) ->
                  let export_name =
                    match spec.exported with
                    | Some id -> id.name
                    | None -> spec.local.name
                  in
                  indirect_exports :=
                    {
                      ine_export_name = export_name;
                      ine_module_request = src.value;
                      ine_import_name = spec.local.name;
                    }
                    :: !indirect_exports)
          | None -> (
              (* Local export: export { x, y as z } or export const x = ... *)
              List.iter specifiers ~f:(fun (spec : Js_ast.export_specifier) ->
                  let export_name =
                    match spec.exported with
                    | Some id -> id.name
                    | None -> spec.local.name
                  in
                  local_exports :=
                    {
                      le_export_name = export_name;
                      le_local_name = spec.local.name;
                    }
                    :: !local_exports);
              (* For export with declaration, extract declared names *)
              match declaration with
              | Some (Js_ast.VariableDeclaration { declarations; _ }) ->
                  let rec extract_pattern_names (pat : Js_ast.pattern) =
                    match pat with
                    | IdentifierPattern id -> [ id.name ]
                    | ArrayPattern { elements; _ } ->
                        List.concat_map elements
                          ~f:(fun (el : Js_ast.array_pattern_element) ->
                            match el with
                            | PatternElement { pattern; _ } ->
                                extract_pattern_names pattern
                            | PatternRestElement { argument; _ } ->
                                extract_pattern_names argument
                            | PatternHole -> [])
                    | ObjectPattern { properties; _ } ->
                        List.concat_map properties
                          ~f:(fun (prop : Js_ast.object_pattern_property) ->
                            match prop with
                            | PatternProperty { value; _ } ->
                                extract_pattern_names value
                            | PatternRestProperty { argument; _ } ->
                                extract_pattern_names argument)
                    | AssignmentPattern { left; _ } ->
                        extract_pattern_names left
                    | MemberPattern _ | ExpressionPattern _ -> []
                  in
                  List.iter declarations ~f:(fun (d : Js_ast.declarator) ->
                      let names = extract_pattern_names d.id in
                      List.iter names ~f:(fun name ->
                          local_exports :=
                            { le_export_name = name; le_local_name = name }
                            :: !local_exports))
              | Some (Js_ast.FunctionDeclaration { id = Some id; _ })
              | Some (Js_ast.ClassDeclaration { id = Some id; _ }) ->
                  local_exports :=
                    { le_export_name = id.name; le_local_name = id.name }
                    :: !local_exports
              | _ -> ()))
      | Js_ast.ExportDefaultDeclaration { declaration; _ } ->
          (* Default export: export default expr/function/class *)
          let local_name =
            match declaration with
            | Js_ast.ExportDefaultFunction { id = Some id; _ } -> id.name
            | Js_ast.ExportDefaultClass { id = Some id; _ } -> id.name
            | _ -> "*default*"
          in
          local_exports :=
            { le_export_name = "default"; le_local_name = local_name }
            :: !local_exports
      | Js_ast.ExportAllDeclaration { source; exported; _ } -> (
          add_request source.value;
          match exported with
          | Some id ->
              (* export * as name from '...' — treated as indirect *)
              indirect_exports :=
                {
                  ine_export_name = id.name;
                  ine_module_request = source.value;
                  ine_import_name = "*";
                }
                :: !indirect_exports
          | None ->
              star_exports :=
                { se_module_request = source.value } :: !star_exports)
      | _ -> ());

  let requested_list = Hashtbl.keys requested in
  ( List.to_array requested_list,
    Array.of_list (List.rev !imports),
    Array.of_list (List.rev !local_exports),
    Array.of_list (List.rev !indirect_exports),
    Array.of_list (List.rev !star_exports) )

(** Create a new source text module from parsed and compiled code. *)
let create ~specifier ~source ~bytecode ~analysis ~program =
  let ( requested_modules,
        import_entries,
        local_export_entries,
        indirect_export_entries,
        star_export_entries ) =
    extract_entries program
  in
  {
    id = fresh_module_id ();
    specifier;
    source;
    bytecode;
    analysis;
    module_env = None;
    namespace_obj = None;
    import_meta = None;
    requested_modules;
    import_entries;
    local_export_entries;
    indirect_export_entries;
    star_export_entries;
    export_cells = Hashtbl.create (module String);
    loaded_modules = Array.create ~len:(Array.length requested_modules) None;
    state = New;
    dfs_index = -1;
    dfs_ancestor_index = -1;
    evaluation_error = None;
  }

(** Get the index of a requested module specifier. *)
let find_request_index m specifier =
  Array.findi m.requested_modules ~f:(fun _i s -> String.equal s specifier)
  |> Option.map ~f:fst

(** Get all exported names from this module (for namespace objects). Follows
    star exports but uses a visited set to handle cycles. *)
let rec get_exported_names ?(visited = Hashtbl.create (module Int)) m =
  if Hashtbl.mem visited m.id then []
  else (
    Hashtbl.set visited ~key:m.id ~data:();
    let names = ref [] in
    (* Local exports *)
    Array.iter m.local_export_entries ~f:(fun le ->
        names := le.le_export_name :: !names);
    (* Indirect exports *)
    Array.iter m.indirect_export_entries ~f:(fun ine ->
        names := ine.ine_export_name :: !names);
    (* Star exports — recursively collect from re-exported modules *)
    Array.iteri m.star_export_entries ~f:(fun _i se ->
        match find_request_index m se.se_module_request with
        | Some idx -> (
            match m.loaded_modules.(idx) with
            | Some dep ->
                let dep_names = get_exported_names ~visited dep in
                List.iter dep_names ~f:(fun name ->
                    (* export * does NOT re-export 'default' *)
                    if not (String.equal name "default") then
                      names := name :: !names)
            | None -> ())
        | None -> ());
    (* Deduplicate *)
    let seen = Hashtbl.create (module String) in
    List.filter (List.rev !names) ~f:(fun name ->
        if Hashtbl.mem seen name then false
        else (
          Hashtbl.set seen ~key:name ~data:();
          true)))
