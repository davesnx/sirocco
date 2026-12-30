(** Module loader — loads modules from the filesystem, parsing and compiling
    them.

    Implements the module graph loading algorithm with caching. *)

open Base
open Engine_bytecode
open Module_record

type loader = {
  module_cache : (string, source_text_module) Hashtbl.t;
  mutable base_path : string;
}

let create ~base_path =
  { module_cache = Hashtbl.create (module String); base_path }

(** Read a file's contents. *)
let read_file path =
  try Ok (Stdlib.In_channel.with_open_text path Stdlib.In_channel.input_all)
  with exn -> Error (Stdlib.Printexc.to_string exn)

(** Parse and compile a module source file. *)
let parse_and_compile ~specifier ~source =
  let options = Engine_parser.Parse.{ module_ = true } in
  match Engine_parser.Parse.parse_string ~options source with
  | Error errs ->
      let msgs =
        List.map errs ~f:(fun (e : Engine_parser.Flow_bridge.parse_error) ->
            Stdlib.Printf.sprintf "%d:%d: %s" e.loc.start.line
              e.loc.start.column e.message)
      in
      Error (String.concat ~sep:"\n" msgs)
  | Ok ast ->
      let analysis = Engine_analyzer.Analyze.analyze ~module_:true ast in
      let program = Generator.compile_program ast analysis in
      Ok
        (Module_record.create ~specifier ~source ~bytecode:program ~analysis
           ~program:ast)

(** Create a synthetic module from a JSON file. Wraps the JSON content as
    [export default <json>;] so the module system treats it as a module with a
    default export. *)
let parse_and_compile_json ~specifier ~source =
  (* Wrap JSON as a module with a default export *)
  let module_source = Stdlib.Printf.sprintf "export default %s;" source in
  parse_and_compile ~specifier ~source:module_source

(** Load a single module — read from filesystem, parse, compile, cache. Returns
    a cached module if already loaded. Handles .json files specially by wrapping
    them as modules with a default export. *)
let load_single loader resolved_path =
  match Hashtbl.find loader.module_cache resolved_path with
  | Some m -> Ok m
  | None -> (
      match read_file resolved_path with
      | Error e ->
          Error
            (Stdlib.Printf.sprintf "Failed to read module '%s': %s"
               resolved_path e)
      | Ok source -> (
          let compile =
            if String.is_suffix resolved_path ~suffix:".json" then
              parse_and_compile_json
            else parse_and_compile
          in
          match compile ~specifier:resolved_path ~source with
          | Error e ->
              Error
                (Stdlib.Printf.sprintf "Failed to compile module '%s': %s"
                   resolved_path e)
          | Ok m ->
              Hashtbl.set loader.module_cache ~key:resolved_path ~data:m;
              Ok m))

(** Load a module and all its transitive dependencies. Uses a visited set to
    avoid re-processing. *)
let rec load_graph loader m ~visited =
  if Hashtbl.mem visited m.id then Ok ()
  else (
    Hashtbl.set visited ~key:m.id ~data:();
    m.state <- Unlinked;
    (* Load each requested module *)
    let result = ref (Ok ()) in
    Array.iteri m.requested_modules ~f:(fun i specifier ->
        match !result with
        | Error _ -> ()
        | Ok () -> (
            match
              Module_linker.resolve_specifier ~referrer:m.specifier ~specifier
            with
            | Error e -> result := Error e
            | Ok resolved_path -> (
                match load_single loader resolved_path with
                | Error e -> result := Error e
                | Ok dep -> (
                    m.loaded_modules.(i) <- Some dep;
                    match load_graph loader dep ~visited with
                    | Error e -> result := Error e
                    | Ok () -> ()))));
    !result)

(** Load a module and all its dependencies from a file path. This is the main
    entry point for loading module graphs. *)
let load loader ~entry_path =
  match load_single loader entry_path with
  | Error e -> Error e
  | Ok m -> (
      let visited = Hashtbl.create (module Int) in
      match load_graph loader m ~visited with
      | Error e -> Error e
      | Ok () -> Ok m)
