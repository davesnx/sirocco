(** Engine benchmark harness — runs JS benchmarks through the bytecode engine.

    Usage: engine_bench [OPTIONS]

    Options: --warmup N Warmup iterations (default: 3) --iterations N Measured
    iterations (default: 20) --filter PATTERN Only run benchmarks matching
    pattern --benchmarks NAMES Only run the comma-separated benchmark names
    --dir DIR Benchmark directory (default: bench/engine) --json Output JSON to
    stdout --json-file FILE Write JSON to file --markdown Output Markdown to
    stdout --markdown-file F Write Markdown to file --save-baseline Save results
    as baseline --compare-baseline Compare against latest baseline
    --compare-file F Compare against specific baseline file --commit HASH Commit
    hash for baseline tagging --quiet Suppress per-benchmark terminal output
    --help Show this help *)

open Engine_runner

type config = {
  warmup_iterations : int;
  measured_iterations : int;
  filter : string option;
  benchmarks : string list option;
  directory : string;
  json_output : bool;
  json_file : string option;
  markdown_output : bool;
  markdown_file : string option;
  save_baseline : bool;
  compare_baseline : bool;
  compare_file : string option;
  commit : string;
  quiet : bool;
}

let default_config =
  {
    warmup_iterations = 3;
    measured_iterations = 20;
    filter = None;
    benchmarks = None;
    directory = "bench/engine";
    json_output = false;
    json_file = None;
    markdown_output = false;
    markdown_file = None;
    save_baseline = false;
    compare_baseline = false;
    compare_file = None;
    commit = "unknown";
    quiet = false;
  }

let usage =
  {|Engine Benchmark Harness

Usage: engine_bench [OPTIONS]

Options:
  --warmup N          Warmup iterations (default: 3)
  --iterations N      Measured iterations (default: 20)
  --filter PATTERN    Only run benchmarks matching pattern
  --benchmarks NAMES  Only run comma-separated benchmark names
  --dir DIR           Benchmark directory (default: bench/engine)
  --json              Output JSON to stdout
  --json-file FILE    Write JSON report to file
  --markdown          Output Markdown to stdout
  --markdown-file F   Write Markdown report to file
  --save-baseline     Save results as baseline for future comparison
  --compare-baseline  Compare against latest saved baseline
  --compare-file F    Compare against specific baseline file
  --commit HASH       Commit hash for baseline tagging (default: "unknown")
  --quiet             Suppress per-benchmark terminal output
  --list-baselines    List all saved baselines
  --help              Show this help
|}

let parse_args () =
  let config = ref default_config in
  let args = Sys.get_argv () |> Array.to_list |> List.tl_exn in
  let parse_benchmarks names =
    String.split names ~on:',' |> List.map ~f:String.strip
    |> List.filter ~f:(fun name -> not (String.is_empty name))
  in
  let rec parse = function
    | [] -> ()
    | "--warmup" :: n :: rest ->
        config := { !config with warmup_iterations = Int.of_string n };
        parse rest
    | "--iterations" :: n :: rest ->
        config := { !config with measured_iterations = Int.of_string n };
        parse rest
    | "--filter" :: pattern :: rest ->
        config := { !config with filter = Some pattern };
        parse rest
    | "--benchmarks" :: names :: rest ->
        config := { !config with benchmarks = Some (parse_benchmarks names) };
        parse rest
    | "--dir" :: dir :: rest ->
        config := { !config with directory = dir };
        parse rest
    | "--json" :: rest ->
        config := { !config with json_output = true };
        parse rest
    | "--json-file" :: f :: rest ->
        config := { !config with json_file = Some f };
        parse rest
    | "--markdown" :: rest ->
        config := { !config with markdown_output = true };
        parse rest
    | "--markdown-file" :: f :: rest ->
        config := { !config with markdown_file = Some f };
        parse rest
    | "--save-baseline" :: rest ->
        config := { !config with save_baseline = true };
        parse rest
    | "--compare-baseline" :: rest ->
        config := { !config with compare_baseline = true };
        parse rest
    | "--compare-file" :: f :: rest ->
        config := { !config with compare_file = Some f };
        parse rest
    | "--commit" :: hash :: rest ->
        config := { !config with commit = hash };
        parse rest
    | "--quiet" :: rest ->
        config := { !config with quiet = true };
        parse rest
    | "--list-baselines" :: _ ->
        let baselines = Engine_baseline.list_baselines () in
        if List.is_empty baselines then
          Stdio.print_endline "No baselines found."
        else (
          Stdio.print_endline "Saved baselines:";
          List.iter baselines ~f:(fun b -> Stdio.printf "  %s\n" b));
        Stdlib.exit 0
    | "--help" :: _ | "-h" :: _ ->
        Stdio.print_string usage;
        Stdlib.exit 0
    | unknown :: _ ->
        Stdio.eprintf "Unknown argument: %s\n" unknown;
        Stdlib.exit 1
  in
  parse args;
  !config

(* ── Discover benchmark files ─────────────────────────────────────────── *)

let discover_files dir filter benchmarks =
  if not (Stdlib.Sys.file_exists dir && Stdlib.Sys.is_directory dir) then (
    Stdio.eprintf "Benchmark directory not found: %s\n" dir;
    [])
  else
    let files = ref [] in
    let rec scan current_dir =
      Array.iter (Stdlib.Sys.readdir current_dir) ~f:(fun entry ->
          let full_path = Stdlib.Filename.concat current_dir entry in
          if Stdlib.Sys.is_directory full_path then scan full_path
          else if String.is_suffix entry ~suffix:".js" then
            let name = Stdlib.Filename.remove_extension entry in
            let matches =
              let filter_match =
                match filter with
                | None -> true
                | Some p -> String.is_substring entry ~substring:p
              in
              let benchmark_match =
                match benchmarks with
                | None -> true
                | Some names -> List.mem names name ~equal:String.equal
              in
              filter_match && benchmark_match
            in
            if matches then files := full_path :: !files)
    in
    scan dir;
    List.sort !files ~compare:String.compare

(* ── Engine execution with phase timing ───────────────────────────────── *)

(** Create a benchmark-ready engine context with console.log silenced. *)
let create_bench_context () =
  let open Engine_value in
  let ctx = Engine_vm.Vm.create_context () in
  (* Silent console.log for benchmarks *)
  let console_obj = Js_object.create () in
  Engine_vm.Vm.register_on_object ctx console_obj "log"
    (fun _ctx ~this:_ ~args:_ -> Ok Value.Undefined);
  Engine_vm.Vm.register_on_object ctx console_obj "error"
    (fun _ctx ~this:_ ~args:_ -> Ok Value.Undefined);
  Engine_vm.Vm.register_on_object ctx console_obj "warn"
    (fun _ctx ~this:_ ~args:_ -> Ok Value.Undefined);
  Js_object.set_property
    (Engine_vm.Vm.global_object ctx)
    "console" (Value.Object console_obj);
  Engine_vm.Vm.register_global ctx "print" (fun _ctx ~this:_ ~args:_ ->
      Ok Value.Undefined);
  ctx

(** Parse + analyze + compile + execute, returning phase timings. *)
let run_with_phases ctx source =
  let t0 = Unix.gettimeofday () in
  let ast =
    match Engine_parser.Parse.parse_string source with
    | Ok ast -> ast
    | Error errs ->
        let msg =
          List.map errs ~f:(fun (e : Engine_parser.Flow_bridge.parse_error) ->
              Printf.sprintf "%d:%d: %s" e.loc.start.line e.loc.start.column
                e.message)
          |> String.concat ~sep:"\n"
        in
        failwith ("Parse error:\n" ^ msg)
  in
  let t1 = Unix.gettimeofday () in
  let analysis = Engine_analyzer.Analyze.analyze ast in
  let t2 = Unix.gettimeofday () in
  let program = Engine_bytecode.Generator.compile_program ast analysis in
  let t3 = Unix.gettimeofday () in
  let _result = Engine_vm.Vm.execute_program ctx program in
  let t4 = Unix.gettimeofday () in
  let to_ns dt = dt *. 1_000_000_000.0 in
  {
    parse_ns = to_ns (t1 -. t0);
    analyze_ns = to_ns (t2 -. t1);
    compile_ns = to_ns (t3 -. t2);
    execute_ns = to_ns (t4 -. t3);
    total_ns = to_ns (t4 -. t0);
  }

(** Benchmark a single JS file. *)
let benchmark_file config path =
  let name =
    Stdlib.Filename.basename path |> Stdlib.Filename.remove_extension
  in
  let source = Stdio.In_channel.read_all path in
  if not config.quiet then Stdio.printf "  Benchmarking %s...\n%!" name;
  (* Verify the benchmark runs without error before measuring *)
  let test_ctx = create_bench_context () in
  let skip =
    match Engine_vm.Vm.eval_source test_ctx source with
    | Ok _ -> false
    | Error msg ->
        Stdio.eprintf "  SKIP %s (engine error: %s)\n" name msg;
        true
  in
  if skip then None
  else
    (* Collect phase timing from a single representative run *)
    let phase_ctx = create_bench_context () in
    let phase_timing =
      try run_with_phases phase_ctx source
      with _e ->
        {
          parse_ns = 0.0;
          analyze_ns = 0.0;
          compile_ns = 0.0;
          execute_ns = 0.0;
          total_ns = 0.0;
        }
    in
    (* Now run the statistical measurement.
       Each iteration creates a fresh context to isolate runs. *)
    let stats =
      Engine_runner.run ~warmup_iterations:config.warmup_iterations
        ~measured_iterations:config.measured_iterations (fun () ->
          let ctx = create_bench_context () in
          match Engine_vm.Vm.eval_source ctx source with
          | Ok _ -> ()
          | Error _msg -> ())
    in
    Some { name; file = path; stats; phase_timing }

(* ── Main ─────────────────────────────────────────────────────────────── *)

let () =
  let config = parse_args () in
  (* Header *)
  if not config.quiet then (
    Stdio.printf "\n";
    Stdio.printf "Engine Benchmark Suite\n";
    Stdio.printf "======================\n";
    Stdio.printf "Warmup: %d  Iterations: %d  Commit: %s\n\n"
      config.warmup_iterations config.measured_iterations config.commit);
  (* Discover files *)
  let files = discover_files config.directory config.filter config.benchmarks in
  if List.is_empty files then (
    Stdio.eprintf "No benchmark files found in %s\n" config.directory;
    Stdlib.exit 1);
  if not config.quiet then
    Stdio.printf "Found %d benchmark(s):\n" (List.length files);
  (* Run benchmarks — skip ones that fail *)
  let results =
    List.filter_map files ~f:(fun path ->
        try benchmark_file config path
        with exn ->
          let name = Stdlib.Filename.basename path in
          Stdio.eprintf "  SKIP %s (exception: %s)\n" name (Exn.to_string exn);
          None)
  in
  (* Terminal output *)
  if not config.quiet then (
    List.iter results ~f:Engine_reporter.print_result;
    Engine_reporter.print_summary results);
  (* Build metadata for reports *)
  let metadata =
    [
      ("commit", config.commit);
      ("warmup", Int.to_string config.warmup_iterations);
      ("iterations", Int.to_string config.measured_iterations);
      ( "benchmarks",
        match config.benchmarks with
        | None -> "all"
        | Some names -> String.concat ~sep:"," names );
      ( "date",
        let t = Unix.localtime (Unix.gettimeofday ()) in
        Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d" (t.tm_year + 1900)
          (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec );
    ]
  in
  (* JSON output *)
  let json_str = lazy (Engine_reporter.to_json ~metadata results) in
  if config.json_output then Stdio.print_string (Lazy.force json_str);
  Option.iter config.json_file ~f:(fun path ->
      Stdio.Out_channel.write_all path ~data:(Lazy.force json_str);
      if not config.quiet then
        Stdio.printf "\nJSON report written to: %s\n" path);
  (* Markdown output *)
  let md_str = lazy (Engine_reporter.to_markdown ~metadata results) in
  if config.markdown_output then Stdio.print_string (Lazy.force md_str);
  Option.iter config.markdown_file ~f:(fun path ->
      Stdio.Out_channel.write_all path ~data:(Lazy.force md_str);
      if not config.quiet then
        Stdio.printf "Markdown report written to: %s\n" path);
  (* Save baseline *)
  (if config.save_baseline then
     let _path = Engine_baseline.save ~commit:config.commit ~metadata results in
     ());
  (* Compare against baseline *)
  let baseline_entries =
    match config.compare_file with
    | Some f -> Some (Engine_baseline.load f)
    | None ->
        if config.compare_baseline then Engine_baseline.load_latest () else None
  in
  Option.iter baseline_entries ~f:(fun baseline ->
      match
        Engine_baseline.validate_benchmark_metadata ~current_metadata:metadata
          baseline
      with
      | Error msg ->
          Stdio.eprintf "\nBenchmark metadata mismatch: %s\n" msg;
          Stdlib.exit 1
      | Ok () ->
          let comparisons =
            Engine_baseline.compare_with_baseline ~baseline:baseline.entries
              results
          in
          if not config.quiet then Engine_reporter.print_comparison comparisons;
          (* Also output comparison JSON/markdown if requested *)
          if config.json_output then
            Stdio.print_string (Engine_reporter.comparison_to_json comparisons);
          if config.markdown_output then
            Stdio.print_string
              (Engine_reporter.comparison_to_markdown comparisons);
          (* Exit with error code if regressions detected *)
          let has_regression =
            List.exists comparisons ~f:(fun c -> c.regression)
          in
          if has_regression then (
            Stdio.eprintf "\nBenchmark regressions detected!\n";
            Stdlib.exit 1));
  ()
