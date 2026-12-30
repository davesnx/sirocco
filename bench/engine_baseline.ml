(** Baseline management for engine benchmarks.

    Save/load benchmark results as JSON baselines, compare against them, and
    auto-calculate regression thresholds.

    Baselines are stored in bench/engine/baselines/ as JSON files. The "current"
    baseline is a symlink to the latest saved baseline. *)

open Engine_runner

type baseline_entry = {
  name : string;
  mean_ns : float;
  median_ns : float;
  stddev_ns : float;
  cv : float;
  samples : float array;
  threshold_ns : float;
      (** Auto-calculated threshold: if mean exceeds this, it's a regression.
          Computed as mean + 3*stddev (99.7% confidence band). *)
}

type baseline = {
  timestamp : string;
  commit : string;
  entries : baseline_entry list;
}

type loaded_baseline = {
  metadata : (string * string) list;
  entries : baseline_entry list;
}

let baselines_dir = "bench/engine/baselines"

let metadata_lookup metadata key =
  List.Assoc.find metadata ~equal:String.equal key

let canonicalize_benchmarks value =
  String.split value ~on:',' |> List.map ~f:String.strip
  |> List.filter ~f:(fun item -> not (String.is_empty item))
  |> String.concat ~sep:","

(* ── JSON Parsing (minimal, no deps) ─────────────────────────────────── *)

(** Very basic JSON number/string extraction for our known format. *)
let extract_json_string json key =
  let pattern = Printf.sprintf "\"%s\":" key in
  match String.substr_index json ~pattern with
  | None -> None
  | Some idx ->
      let after = idx + String.length pattern in
      (* Skip whitespace *)
      let rec skip_ws i =
        if i >= String.length json then i
        else
          match String.get json i with
          | ' ' | '\t' | '\n' | '\r' -> skip_ws (i + 1)
          | _ -> i
      in
      let start = skip_ws after in
      if start >= String.length json then None
      else if Char.equal (String.get json start) '"' then
        (* Find closing quote *)
        let rec find_end i =
          if i >= String.length json then i
          else if Char.equal (String.get json i) '\\' then find_end (i + 2)
          else if Char.equal (String.get json i) '"' then i
          else find_end (i + 1)
        in
        let end_idx = find_end (start + 1) in
        Some (String.sub json ~pos:(start + 1) ~len:(end_idx - start - 1))
      else None

let extract_json_float json key =
  let pattern = Printf.sprintf "\"%s\":" key in
  match String.substr_index json ~pattern with
  | None -> None
  | Some idx -> (
      let after = idx + String.length pattern in
      let rec skip_ws i =
        if i >= String.length json then i
        else
          match String.get json i with
          | ' ' | '\t' | '\n' | '\r' -> skip_ws (i + 1)
          | _ -> i
      in
      let start = skip_ws after in
      let rec find_end i =
        if i >= String.length json then i
        else
          match String.get json i with
          | '0' .. '9' | '.' | '-' | 'e' | 'E' | '+' -> find_end (i + 1)
          | _ -> i
      in
      let end_idx = find_end start in
      let num_str = String.sub json ~pos:start ~len:(end_idx - start) in
      try Some (Float.of_string num_str) with _ -> None)

(** Extract a JSON array of floats. Very simple parser for [1.0, 2.0, ...]. *)
let extract_json_float_array json key =
  let pattern = Printf.sprintf "\"%s\":" key in
  match String.substr_index json ~pattern with
  | None -> [||]
  | Some idx -> (
      let after = idx + String.length pattern in
      (* Find opening bracket *)
      let rec find_bracket i =
        if i >= String.length json then None
        else if Char.equal (String.get json i) '[' then Some (i + 1)
        else find_bracket (i + 1)
      in
      match find_bracket after with
      | None -> [||]
      | Some start ->
          (* Find closing bracket *)
          let rec find_close i depth =
            if i >= String.length json then i
            else
              match String.get json i with
              | '[' -> find_close (i + 1) (depth + 1)
              | ']' -> if depth = 0 then i else find_close (i + 1) (depth - 1)
              | _ -> find_close (i + 1) depth
          in
          let end_idx = find_close start 0 in
          let content = String.sub json ~pos:start ~len:(end_idx - start) in
          String.split content ~on:','
          |> List.filter_map ~f:(fun s ->
                 let s = String.strip s in
                 if String.is_empty s then None
                 else try Some (Float.of_string s) with _ -> None)
          |> Array.of_list)

(* ── Split JSON into per-result blocks ────────────────────────────────── *)

(** Split the "results" array into individual JSON object strings. *)
let split_results_array json =
  let pattern = "\"results\":" in
  match String.substr_index json ~pattern with
  | None -> []
  | Some idx -> (
      let after = idx + String.length pattern in
      let rec find_bracket i =
        if i >= String.length json then None
        else if Char.equal (String.get json i) '[' then Some (i + 1)
        else find_bracket (i + 1)
      in
      match find_bracket after with
      | None -> []
      | Some start ->
          (* Find each top-level { ... } block *)
          let rec find_objects i acc =
            if i >= String.length json then List.rev acc
            else
              match String.get json i with
              | ']' -> List.rev acc
              | '{' ->
                  let rec find_close j depth =
                    if j >= String.length json then j
                    else
                      match String.get json j with
                      | '{' -> find_close (j + 1) (depth + 1)
                      | '}' ->
                          if depth = 0 then j + 1
                          else find_close (j + 1) (depth - 1)
                      | '"' ->
                          (* Skip string contents *)
                          let rec skip_str k =
                            if k >= String.length json then k
                            else if Char.equal (String.get json k) '\\' then
                              skip_str (k + 2)
                            else if Char.equal (String.get json k) '"' then
                              k + 1
                            else skip_str (k + 1)
                          in
                          find_close (skip_str (j + 1)) depth
                      | _ -> find_close (j + 1) depth
                  in
                  let end_idx = find_close (i + 1) 0 in
                  let block = String.sub json ~pos:i ~len:(end_idx - i) in
                  find_objects end_idx (block :: acc)
              | _ -> find_objects (i + 1) acc
          in
          find_objects start [])

let extract_metadata json =
  [ "timestamp"; "commit"; "date"; "warmup"; "iterations"; "benchmarks" ]
  |> List.filter_map ~f:(fun key ->
         Option.map (extract_json_string json key) ~f:(fun value ->
             (key, value)))

(* ── Save / Load ──────────────────────────────────────────────────────── *)

(** Calculate regression threshold: mean + 3*stddev. This gives a ~99.7%
    confidence band — only flag as regression if the new mean exceeds this
    threshold. Accounts for natural variance. *)
let calculate_threshold stats = stats.mean_ns +. (3.0 *. stats.stddev_ns)

(** Save benchmark results as a baseline JSON file. *)
let save ~commit ~metadata (results : benchmark_result list) =
  let () =
    if not (Stdlib.Sys.file_exists baselines_dir) then
      Stdlib.Sys.mkdir baselines_dir 0o755
  in
  let timestamp =
    let t = Unix.gettimeofday () in
    let tm = Unix.localtime t in
    Printf.sprintf "%04d-%02d-%02d_%02d-%02d-%02d" (tm.tm_year + 1900)
      (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
  in
  let filename =
    Printf.sprintf "%s/%s_%s.json" baselines_dir timestamp commit
  in
  let metadata =
    ("timestamp", timestamp)
    :: List.filter metadata ~f:(fun (key, _) ->
           not (String.equal key "timestamp"))
  in
  let json = Engine_reporter.to_json ~metadata results in
  Stdio.Out_channel.write_all filename ~data:json;
  (* Update "latest" symlink *)
  let latest = baselines_dir ^ "/latest.json" in
  (try Unix.unlink latest with _ -> ());
  (* Use relative symlink *)
  let basename = Stdlib.Filename.basename filename in
  Unix.symlink basename latest;
  Stdio.printf "Baseline saved: %s\n" filename;
  filename

(** Load a baseline from a JSON file. Returns parsed entries. *)
let load filename : loaded_baseline =
  let json = Stdio.In_channel.read_all filename in
  let blocks = split_results_array json in
  let entries =
    List.filter_map blocks ~f:(fun block ->
        match extract_json_string block "name" with
        | None -> None
        | Some name ->
            let mean_ns =
              extract_json_float block "mean_ns" |> Option.value ~default:0.0
            in
            let median_ns =
              extract_json_float block "median_ns" |> Option.value ~default:0.0
            in
            let stddev_ns =
              extract_json_float block "stddev_ns" |> Option.value ~default:0.0
            in
            let cv =
              extract_json_float block "cv" |> Option.value ~default:0.0
            in
            let samples = extract_json_float_array block "samples_ns" in
            let threshold_ns = mean_ns +. (3.0 *. stddev_ns) in
            Some
              { name; mean_ns; median_ns; stddev_ns; cv; samples; threshold_ns })
  in
  { metadata = extract_metadata json; entries }

(** Load the latest baseline. *)
let load_latest () =
  let latest = baselines_dir ^ "/latest.json" in
  if Stdlib.Sys.file_exists latest then (
    Stdio.printf "Loading baseline: %s\n" latest;
    Some (load latest))
  else (
    Stdio.printf "No baseline found at %s\n" latest;
    None)

let validate_benchmark_metadata ~current_metadata (baseline : loaded_baseline) =
  match metadata_lookup current_metadata "benchmarks" with
  | None -> Error "Current benchmark run is missing benchmark-set metadata."
  | Some current_benchmarks -> (
      match metadata_lookup baseline.metadata "benchmarks" with
      | None ->
          Error
            "Baseline is missing benchmark-set metadata; regenerate it with \
             scripts/bench-engine-protocol.sh save-baseline."
      | Some baseline_benchmarks ->
          let current = canonicalize_benchmarks current_benchmarks in
          let saved = canonicalize_benchmarks baseline_benchmarks in
          if String.equal current saved then Ok ()
          else
            Error
              (Printf.sprintf
                 "Baseline benchmark set (%s) does not match the current run \
                  (%s); regenerate the baseline with \
                  scripts/bench-engine-protocol.sh save-baseline."
                 saved current))

(** Compare current results against a baseline. Returns comparison results with
    regression/improvement flags. *)
let compare_with_baseline ~(baseline : baseline_entry list)
    (results : benchmark_result list) =
  List.filter_map results ~f:(fun r ->
      match List.find baseline ~f:(fun b -> String.equal b.name r.name) with
      | None -> None
      | Some b ->
          let c =
            Engine_runner.compare
              ~before:
                {
                  (* Reconstruct minimal stats from baseline *)
                  samples = b.samples;
                  count = Array.length b.samples;
                  mean_ns = b.mean_ns;
                  median_ns = b.median_ns;
                  stddev_ns = b.stddev_ns;
                  min_ns = 0.0;
                  max_ns = 0.0;
                  p5_ns = 0.0;
                  p95_ns = 0.0;
                  cv = b.cv;
                  ci_lower_ns = 0.0;
                  ci_upper_ns = 0.0;
                  outliers_removed = 0;
                  avg_minor_words = 0.0;
                  avg_major_words = 0.0;
                  avg_minor_collections = 0.0;
                  avg_major_collections = 0.0;
                }
              ~after:r.stats ~name:r.name
          in
          (* Also check threshold-based regression *)
          let threshold_regression = Float.(r.stats.mean_ns > b.threshold_ns) in
          Some { c with regression = c.regression || threshold_regression })

(** List all saved baselines. *)
let list_baselines () =
  if not (Stdlib.Sys.file_exists baselines_dir) then []
  else
    Stdlib.Sys.readdir baselines_dir
    |> Array.to_list
    |> List.filter ~f:(fun f ->
           String.is_suffix f ~suffix:".json"
           && not (String.equal f "latest.json"))
    |> List.sort ~compare:String.compare
