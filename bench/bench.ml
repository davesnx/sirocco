type config = {
  warmup : bool;
  iterations : int;
  filter : string option;
  directory : string;
}

let default_config =
  { warmup = false; iterations = 10; filter = None; directory = "test" }

let parse_args () =
  let config = ref default_config in
  let args = Sys.get_argv () |> Array.to_list |> List.tl_exn in
  let rec parse = function
    | [] -> ()
    | "--warmup" :: rest ->
        config := { !config with warmup = true };
        parse rest
    | "--iterations" :: n :: rest ->
        config := { !config with iterations = Int.of_string n };
        parse rest
    | "--filter" :: pattern :: rest ->
        config := { !config with filter = Some pattern };
        parse rest
    | "--dir" :: directory :: rest ->
        config := { !config with directory };
        parse rest
    | "--help" :: _ ->
        Stdio.print_endline "Usage: bench [OPTIONS]";
        Stdio.print_endline "";
        Stdio.print_endline "Options:";
        Stdio.print_endline
          "  --warmup          Enable warmup run before measuring (default: \
           disabled)";
        Stdio.print_endline
          "  --iterations N    Number of measured iterations (default: 10)";
        Stdio.print_endline
          "  --filter PATTERN  Only run examples matching pattern";
        Stdio.print_endline
          "  --dir DIR         Directory containing tests (default: test)";
        Stdio.print_endline "  --help            Show this help message";
        Stdlib.exit 0
    | unknown :: _ ->
        Stdio.eprintf "Unknown argument: %s\n" unknown;
        Stdlib.exit 1
  in
  parse args;
  !config

let discover_files_to_run dir filter =
  if not (Stdlib.Sys.file_exists dir && Stdlib.Sys.is_directory dir) then (
    Stdio.eprintf "Test directory not found: %s\n" dir;
    [])
  else
    let files = ref [] in
    let rec scan_dir current_dir =
      Array.iter (Stdlib.Sys.readdir current_dir) ~f:(fun entry ->
        let full_path = Stdlib.Filename.concat current_dir entry in
        if Stdlib.Sys.is_directory full_path then
          scan_dir full_path
        else if String.is_suffix entry ~suffix:".js" then
          let matches_filter =
            match filter with
            | None -> true
            | Some pattern -> String.is_substring entry ~substring:pattern
          in
          if matches_filter then files := full_path :: !files
      )
    in
    scan_dir dir;
    List.sort !files ~compare:String.compare

let read_file path =
  let ic = Stdlib.open_in path in
  let n = Stdlib.in_channel_length ic in
  let s = Stdlib.really_input_string ic n in
  Stdlib.close_in ic;
  s

(* Run a single iteration using an existing context.
   Wrap in IIFE to create fresh scope for each iteration. *)
let run_script_in_ctx ctx content name =
  let wrapped = Printf.sprintf "(function() {\n%s\n})();" content in
  match JSC.eval ctx wrapped with
  | Ok _ ->
      (* Run event loop to complete async operations *)
      Event_loop.run ()
  | Error exn ->
      Stdio.eprintf "Error in %s: %s\n" name (JSC.Exception.to_string exn)

let benchmark_example config path =
  let name = Stdlib.Filename.basename path in
  Stdio.printf "  Running %s...\n%!" name;
  let content = read_file path in
  (* Create ONE context for all iterations of this file *)
  Event_loop.init ();
  let ctx = JSC.Context.create () in
  Apis.Main.register_all ctx;
  let stats =
    Runner.run_benchmark ~warmup:config.warmup ~iterations:config.iterations
      (fun () -> run_script_in_ctx ctx content name)
  in
  (* Release context after all iterations complete *)
  JSC.Context.release ctx;
  { Reporter.name; stats }

let () =
  let config = parse_args () in
  Stdio.printf "Benchmark\n";
  Stdio.printf "=================\n";
  Stdio.printf "Iterations: %d, Warmup: %b\n\n" config.iterations config.warmup;
  let files = discover_files_to_run config.directory config.filter in
  if List.is_empty files then (
    Stdio.print_endline "No files found to benchmark.";
    Stdlib.exit 1);
  Stdio.printf "Loaded %d files to benchmark:\n" (List.length files);
  let results = List.map files ~f:(benchmark_example config) in
  Reporter.print_results results;
  Reporter.print_summary results
