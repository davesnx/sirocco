(** Benchmark reporter — generates terminal output, JSON, and Markdown reports.

    Designed for both human consumption and LLM analysis:
    - JSON output includes raw samples for statistical reanalysis
    - Markdown includes decision-ready regression/improvement flags
    - Terminal output uses color and sparklines for quick visual scan *)

open Engine_runner

(* ── Terminal output ──────────────────────────────────────────────────── *)

let color_red s = "\027[31m" ^ s ^ "\027[0m"
let color_green s = "\027[32m" ^ s ^ "\027[0m"
let color_yellow s = "\027[33m" ^ s ^ "\027[0m"
let color_blue s = "\027[34m" ^ s ^ "\027[0m"
let color_bold s = "\027[1m" ^ s ^ "\027[0m"
let color_dim s = "\027[2m" ^ s ^ "\027[0m"

let cv_indicator cv =
  if Float.(cv < 0.02) then color_green "stable"
  else if Float.(cv < 0.05) then color_yellow "noisy"
  else color_red "unstable"

let sparkline values =
  let blocks =
    [|
      "\xe2\x96\x81";
      "\xe2\x96\x82";
      "\xe2\x96\x83";
      "\xe2\x96\x84";
      "\xe2\x96\x85";
      "\xe2\x96\x86";
      "\xe2\x96\x87";
      "\xe2\x96\x88";
    |]
  in
  let arr = Array.of_list values in
  if Array.length arr = 0 then ""
  else
    let mn = Array.fold arr ~init:Float.max_value ~f:Float.min in
    let mx = Array.fold arr ~init:Float.min_value ~f:Float.max in
    let range = mx -. mn in
    Array.to_list arr
    |> List.map ~f:(fun v ->
           let idx =
             if Float.(range < 1e-10) then 4
             else Int.min 7 (Int.of_float ((v -. mn) /. range *. 7.0))
           in
           blocks.(idx))
    |> String.concat ~sep:""

(** Print a single benchmark result to terminal. *)
let print_result (r : benchmark_result) =
  let s = r.stats in
  Stdio.printf "\n%s\n" (color_bold r.name);
  Stdio.printf "  %-12s %s  (median: %s)\n" "Time:"
    (color_blue (format_ns s.mean_ns))
    (format_ns s.median_ns);
  Stdio.printf "  %-12s %s  [%s]\n" "Spread:"
    (Printf.sprintf "+/-%s  (%.1f%%)" (format_ns s.stddev_ns) (s.cv *. 100.0))
    (cv_indicator s.cv);
  Stdio.printf "  %-12s %s - %s\n" "Range:" (format_ns s.min_ns)
    (format_ns s.max_ns);
  Stdio.printf "  %-12s %s - %s\n" "CI 95%:" (format_ns s.ci_lower_ns)
    (format_ns s.ci_upper_ns);
  Stdio.printf "  %-12s %s\n" "Samples:" (sparkline (Array.to_list s.samples));
  Stdio.printf "  %-12s minor=%s  major=%s\n" "GC alloc:"
    (format_words s.avg_minor_words)
    (format_words s.avg_major_words);
  Stdio.printf "  %-12s minor=%.1f  major=%.1f\n" "GC cycles:"
    s.avg_minor_collections s.avg_major_collections;
  if s.outliers_removed > 0 then
    Stdio.printf "  %s\n"
      (color_dim
         (Printf.sprintf "(%d outlier%s removed)" s.outliers_removed
            (if s.outliers_removed > 1 then "s" else "")));
  (* Phase timing *)
  let pt = r.phase_timing in
  if Float.(pt.total_ns > 0.0) then
    Stdio.printf "  %-12s parse=%s  analyze=%s  compile=%s  execute=%s\n"
      "Phases:" (format_ns pt.parse_ns) (format_ns pt.analyze_ns)
      (format_ns pt.compile_ns) (format_ns pt.execute_ns)

(** Print the summary table. *)
let print_summary (results : benchmark_result list) =
  Stdio.printf "\n%s\n\n" (color_bold "Summary");
  Stdio.printf "%-25s %12s %12s %8s %10s %10s\n" "Benchmark" "Mean" "Median"
    "CV" "GC minor" "GC major";
  Stdio.printf "%s\n" (String.make 85 '-');
  List.iter results ~f:(fun r ->
      let s = r.stats in
      Stdio.printf "%-25s %12s %12s %7.1f%% %10s %10s\n" r.name
        (format_ns s.mean_ns) (format_ns s.median_ns) (s.cv *. 100.0)
        (format_words s.avg_minor_words)
        (format_words s.avg_major_words));
  Stdio.printf "%s\n" (String.make 85 '-')

(** Print comparison results with regression/improvement flags. *)
let print_comparison (comparisons : comparison_result list) =
  Stdio.printf "\n%s\n\n" (color_bold "Comparison: before vs after");
  Stdio.printf "%-25s %12s %12s %10s %8s %s\n" "Benchmark" "Before" "After"
    "Speedup" "p-value" "Status";
  Stdio.printf "%s\n" (String.make 90 '-');
  let regressions = ref 0 in
  let improvements = ref 0 in
  List.iter comparisons ~f:(fun c ->
      let speedup_str =
        if Float.(c.speedup >= 1.0) then
          color_green (Printf.sprintf "%.2fx" c.speedup)
        else color_red (Printf.sprintf "%.2fx" c.speedup)
      in
      let status =
        if c.regression then (
          Int.incr regressions;
          color_red "REGRESSION")
        else if c.significant && Float.(c.speedup > 1.0) then (
          Int.incr improvements;
          color_green "IMPROVED")
        else color_dim "no change"
      in
      Stdio.printf "%-25s %12s %12s %10s %8.4f %s\n" c.benchmark
        (format_ns c.before.mean_ns)
        (format_ns c.after.mean_ns)
        speedup_str c.p_value status);
  Stdio.printf "%s\n" (String.make 90 '-');
  Stdio.printf "\n%s: %d  %s: %d\n"
    (color_green "Improvements")
    !improvements (color_red "Regressions") !regressions;
  if !regressions > 0 then
    Stdio.printf "\n%s\n"
      (color_red "WARNING: Performance regressions detected!")

(* ── JSON output ──────────────────────────────────────────────────────── *)

(** Escape a string for JSON output. *)
let json_escape s =
  let buf = Buffer.create (String.length s) in
  String.iter s ~f:(fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c);
  Buffer.contents buf

let json_float f =
  if Float.is_nan f then "null"
  else if Float.is_inf f then "null"
  else Printf.sprintf "%.2f" f

(** Generate JSON for a single benchmark result. *)
let result_to_json (r : benchmark_result) =
  let s = r.stats in
  let samples_json =
    Array.to_list s.samples
    |> List.map ~f:(Printf.sprintf "%.2f")
    |> String.concat ~sep:","
  in
  Printf.sprintf
    {|{
  "name": "%s",
  "file": "%s",
  "stats": {
    "mean_ns": %s,
    "median_ns": %s,
    "stddev_ns": %s,
    "min_ns": %s,
    "max_ns": %s,
    "p5_ns": %s,
    "p95_ns": %s,
    "cv": %s,
    "ci_lower_ns": %s,
    "ci_upper_ns": %s,
    "count": %d,
    "outliers_removed": %d,
    "samples_ns": [%s],
    "gc": {
      "avg_minor_words": %s,
      "avg_major_words": %s,
      "avg_minor_collections": %s,
      "avg_major_collections": %s
    }
  },
  "phases": {
    "parse_ns": %s,
    "analyze_ns": %s,
    "compile_ns": %s,
    "execute_ns": %s,
    "total_ns": %s
  }
}|}
    (json_escape r.name) (json_escape r.file) (json_float s.mean_ns)
    (json_float s.median_ns) (json_float s.stddev_ns) (json_float s.min_ns)
    (json_float s.max_ns) (json_float s.p5_ns) (json_float s.p95_ns)
    (json_float s.cv) (json_float s.ci_lower_ns) (json_float s.ci_upper_ns)
    s.count s.outliers_removed samples_json
    (json_float s.avg_minor_words)
    (json_float s.avg_major_words)
    (json_float s.avg_minor_collections)
    (json_float s.avg_major_collections)
    (json_float r.phase_timing.parse_ns)
    (json_float r.phase_timing.analyze_ns)
    (json_float r.phase_timing.compile_ns)
    (json_float r.phase_timing.execute_ns)
    (json_float r.phase_timing.total_ns)

(** Generate complete JSON report. *)
let to_json ~(metadata : (string * string) list)
    (results : benchmark_result list) =
  let meta_json =
    List.map metadata ~f:(fun (k, v) ->
        Printf.sprintf "    \"%s\": \"%s\"" (json_escape k) (json_escape v))
    |> String.concat ~sep:",\n"
  in
  let results_json =
    List.map results ~f:result_to_json |> String.concat ~sep:",\n"
  in
  Printf.sprintf
    {|{
  "version": 1,
  "metadata": {
%s
  },
  "results": [
%s
  ]
}|}
    meta_json results_json

(** Generate JSON for comparison results. *)
let comparison_to_json (comparisons : comparison_result list) =
  let items =
    List.map comparisons ~f:(fun c ->
        Printf.sprintf
          {|  {
    "benchmark": "%s",
    "before_mean_ns": %s,
    "after_mean_ns": %s,
    "speedup": %s,
    "p_value": %s,
    "significant": %b,
    "regression": %b
  }|}
          (json_escape c.benchmark)
          (json_float c.before.mean_ns)
          (json_float c.after.mean_ns)
          (json_float c.speedup) (json_float c.p_value) c.significant
          c.regression)
    |> String.concat ~sep:",\n"
  in
  Printf.sprintf {|{
  "comparisons": [
%s
  ]
}|} items

(* ── Markdown output ──────────────────────────────────────────────────── *)

(** Generate Markdown report — optimized for LLM consumption. *)
let to_markdown ~(metadata : (string * string) list)
    (results : benchmark_result list) =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf "# Engine Benchmark Report\n\n";
  (* Metadata *)
  List.iter metadata ~f:(fun (k, v) ->
      Buffer.add_string buf (Printf.sprintf "- **%s**: %s\n" k v));
  Buffer.add_string buf "\n";
  (* Summary table *)
  Buffer.add_string buf "## Summary\n\n";
  Buffer.add_string buf
    "| Benchmark | Mean | Median | Stddev | CV | CI 95% | GC Minor | GC Major |\n";
  Buffer.add_string buf
    "|-----------|------|--------|--------|----|--------|----------|----------|\n";
  List.iter results ~f:(fun r ->
      let s = r.stats in
      Buffer.add_string buf
        (Printf.sprintf "| %s | %s | %s | %s | %.1f%% | %s..%s | %s | %s |\n"
           r.name (format_ns s.mean_ns) (format_ns s.median_ns)
           (format_ns s.stddev_ns) (s.cv *. 100.0) (format_ns s.ci_lower_ns)
           (format_ns s.ci_upper_ns)
           (format_words s.avg_minor_words)
           (format_words s.avg_major_words)));
  Buffer.add_string buf "\n";
  (* Phase breakdown *)
  Buffer.add_string buf "## Phase Breakdown\n\n";
  Buffer.add_string buf
    "| Benchmark | Parse | Analyze | Compile | Execute | Execute % |\n";
  Buffer.add_string buf
    "|-----------|-------|---------|---------|---------|----------|\n";
  List.iter results ~f:(fun r ->
      let pt = r.phase_timing in
      let exec_pct =
        if Float.(pt.total_ns > 0.0) then pt.execute_ns /. pt.total_ns *. 100.0
        else 0.0
      in
      Buffer.add_string buf
        (Printf.sprintf "| %s | %s | %s | %s | %s | %.1f%% |\n" r.name
           (format_ns pt.parse_ns) (format_ns pt.analyze_ns)
           (format_ns pt.compile_ns) (format_ns pt.execute_ns) exec_pct));
  Buffer.add_string buf "\n";
  (* Optimization opportunities section — for LLM analysis *)
  Buffer.add_string buf "## Optimization Opportunities\n\n";
  (* Sort by mean time descending to highlight hotspots *)
  let sorted =
    List.sort results ~compare:(fun a b ->
        Float.compare b.stats.mean_ns a.stats.mean_ns)
  in
  Buffer.add_string buf
    "Benchmarks sorted by execution time (slowest first):\n\n";
  List.iteri sorted ~f:(fun i r ->
      let s = r.stats in
      Buffer.add_string buf
        (Printf.sprintf "%d. **%s**: %s mean (%s median)\n" (i + 1) r.name
           (format_ns s.mean_ns) (format_ns s.median_ns));
      (* Flag high GC pressure *)
      if Float.(s.avg_minor_words > 1_000_000.0) then
        Buffer.add_string buf
          (Printf.sprintf "   - High minor GC allocation: %s words/run\n"
             (format_words s.avg_minor_words));
      if Float.(s.avg_major_collections > 0.0) then
        Buffer.add_string buf
          (Printf.sprintf "   - Major GC triggered: %.1f collections/run\n"
             s.avg_major_collections);
      (* Flag high variance *)
      if Float.(s.cv > 0.05) then
        Buffer.add_string buf
          (Printf.sprintf
             "   - High variance (CV=%.1f%%) — results may be noisy\n"
             (s.cv *. 100.0));
      (* Flag if compile time is significant *)
      let pt = r.phase_timing in
      if Float.(pt.total_ns > 0.0) then
        let compile_pct = pt.compile_ns /. pt.total_ns *. 100.0 in
        if Float.(compile_pct > 10.0) then
          Buffer.add_string buf
            (Printf.sprintf "   - Compilation overhead: %.1f%% of total time\n"
               compile_pct));
  Buffer.contents buf

(** Generate Markdown comparison report. *)
let comparison_to_markdown (comparisons : comparison_result list) =
  let buf = Buffer.create 2048 in
  Buffer.add_string buf "## Comparison: Before vs After\n\n";
  Buffer.add_string buf
    "| Benchmark | Before | After | Speedup | p-value | Status |\n";
  Buffer.add_string buf
    "|-----------|--------|-------|---------|---------|--------|\n";
  let regressions = ref 0 in
  let improvements = ref 0 in
  List.iter comparisons ~f:(fun c ->
      let status =
        if c.regression then (
          Int.incr regressions;
          "REGRESSION")
        else if c.significant && Float.(c.speedup > 1.0) then (
          Int.incr improvements;
          "IMPROVED")
        else "no change"
      in
      Buffer.add_string buf
        (Printf.sprintf "| %s | %s | %s | %.2fx | %.4f | %s |\n" c.benchmark
           (format_ns c.before.mean_ns)
           (format_ns c.after.mean_ns)
           c.speedup c.p_value status));
  Buffer.add_string buf "\n";
  if !regressions > 0 then
    Buffer.add_string buf
      (Printf.sprintf "**WARNING**: %d regression(s) detected with p < 0.05\n\n"
         !regressions);
  if !improvements > 0 then
    Buffer.add_string buf
      (Printf.sprintf "**%d improvement(s)** detected with p < 0.05\n\n"
         !improvements);
  Buffer.contents buf
