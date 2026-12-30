(** Statistical benchmark runner for the bytecode engine.

    Measures execution time, GC pressure, and computes robust statistics:
    - Median (robust to outliers)
    - Mean, stddev, coefficient of variation
    - IQR-based outlier detection
    - Confidence intervals (95%)
    - Welch's t-test for regression detection *)

type sample = {
  time_ns : float;
  minor_words : float;
  major_words : float;
  minor_collections : int;
  major_collections : int;
}

type stats = {
  samples : float array;  (** Raw time samples in ns *)
  count : int;
  mean_ns : float;
  median_ns : float;
  stddev_ns : float;
  min_ns : float;
  max_ns : float;
  p5_ns : float;  (** 5th percentile *)
  p95_ns : float;  (** 95th percentile *)
  cv : float;  (** Coefficient of variation (stddev/mean) *)
  ci_lower_ns : float;  (** 95% confidence interval lower *)
  ci_upper_ns : float;  (** 95% confidence interval upper *)
  outliers_removed : int;
  avg_minor_words : float;
  avg_major_words : float;
  avg_minor_collections : float;
  avg_major_collections : float;
}

type phase_timing = {
  parse_ns : float;
  analyze_ns : float;
  compile_ns : float;
  execute_ns : float;
  total_ns : float;
}

type benchmark_result = {
  name : string;
  file : string;
  stats : stats;
  phase_timing : phase_timing;
}

type comparison_result = {
  benchmark : string;
  before : stats;
  after : stats;
  speedup : float;  (** >1.0 = faster, <1.0 = slower *)
  p_value : float;  (** Welch's t-test p-value *)
  significant : bool;  (** p < 0.05 *)
  regression : bool;  (** significant AND slower *)
}

(* ── Sorting / Percentiles ────────────────────────────────────────────── *)

let sort_floats arr =
  let a = Array.copy arr in
  Array.sort a ~compare:Float.compare;
  a

let percentile sorted p =
  let n = Array.length sorted in
  if n = 0 then 0.0
  else
    let k = Float.of_int (n - 1) *. p in
    let f = Float.round_down k in
    let c = Float.round_up k in
    if Float.equal f c then sorted.(Int.of_float f)
    else
      let d0 = sorted.(Int.of_float f) *. (c -. k) in
      let d1 = sorted.(Int.of_float c) *. (k -. f) in
      d0 +. d1

let median sorted = percentile sorted 0.5

(* ── Outlier removal (IQR method) ─────────────────────────────────────── *)

let remove_outliers arr =
  let sorted = sort_floats arr in
  let q1 = percentile sorted 0.25 in
  let q3 = percentile sorted 0.75 in
  let iqr = q3 -. q1 in
  let lower = q1 -. (1.5 *. iqr) in
  let upper = q3 +. (1.5 *. iqr) in
  let filtered =
    Array.filter sorted ~f:(fun x -> Float.(x >= lower && x <= upper))
  in
  let removed = Array.length arr - Array.length filtered in
  (filtered, removed)

(* ── Basic statistics ─────────────────────────────────────────────────── *)

let compute_mean arr =
  let n = Array.length arr in
  if n = 0 then 0.0 else Array.fold arr ~init:0.0 ~f:( +. ) /. Float.of_int n

let compute_stddev arr mean =
  let n = Array.length arr in
  if n < 2 then 0.0
  else
    let sum_sq =
      Array.fold arr ~init:0.0 ~f:(fun acc x ->
          let d = x -. mean in
          acc +. (d *. d))
    in
    Float.sqrt (sum_sq /. Float.of_int (n - 1))

(* ── Welch's t-test for comparing two sample sets ─────────────────────── *)

(** Approximate inverse t-distribution (two-tailed) using the normal
    approximation for large df. Good enough for our purposes. *)
let t_critical_95 _df = 1.96 (* Normal approximation for df > 30 *)

(** Welch's t-test: returns (t_statistic, degrees_of_freedom, p_value_approx).
    Approximates p-value using normal distribution for simplicity. *)
let welch_t_test ~before ~after =
  let n1 = Float.of_int (Array.length before) in
  let n2 = Float.of_int (Array.length after) in
  let m1 = compute_mean before in
  let m2 = compute_mean after in
  let s1 = compute_stddev before m1 in
  let s2 = compute_stddev after m2 in
  let se1 = s1 *. s1 /. n1 in
  let se2 = s2 *. s2 /. n2 in
  let se = Float.sqrt (se1 +. se2) in
  if Float.(se < 1e-15) then (0.0, n1 +. n2 -. 2.0, 1.0)
  else
    let t = (m1 -. m2) /. se in
    (* Welch-Satterthwaite degrees of freedom *)
    let df_num = (se1 +. se2) *. (se1 +. se2) in
    let df_den = (se1 *. se1 /. (n1 -. 1.0)) +. (se2 *. se2 /. (n2 -. 1.0)) in
    let df =
      if Float.(df_den < 1e-15) then n1 +. n2 -. 2.0 else df_num /. df_den
    in
    (* Approximate p-value using error function for normal distribution *)
    let abs_t = Float.abs t in
    (* Abramowitz and Stegun approximation 7.1.26 *)
    let p = 0.3275911 in
    let a1 = 0.254829592 in
    let a2 = -0.284496736 in
    let a3 = 1.421413741 in
    let a4 = -1.453152027 in
    let a5 = 1.061405429 in
    let x = abs_t /. Float.sqrt 2.0 in
    let t_erf = 1.0 /. (1.0 +. (p *. x)) in
    let erf =
      1.0
      -. ((((((((a5 *. t_erf) +. a4) *. t_erf) +. a3) *. t_erf) +. a2) *. t_erf)
         +. a1)
         *. t_erf
         *. Float.exp (-.x *. x)
    in
    let p_value = 1.0 -. erf in
    (* two-tailed *)
    (t, df, p_value)

(* ── Measurement ──────────────────────────────────────────────────────── *)

let time_ns () =
  let t = Unix.gettimeofday () in
  t *. 1_000_000_000.0

let measure_once f =
  Stdlib.Gc.full_major ();
  let gc_before = Stdlib.Gc.stat () in
  let start = time_ns () in
  f ();
  let finish = time_ns () in
  let gc_after = Stdlib.Gc.stat () in
  {
    time_ns = finish -. start;
    minor_words = gc_after.minor_words -. gc_before.minor_words;
    major_words = gc_after.major_words -. gc_before.major_words;
    minor_collections = gc_after.minor_collections - gc_before.minor_collections;
    major_collections = gc_after.major_collections - gc_before.major_collections;
  }

(** Run benchmark with warmup, collect raw samples, compute statistics. *)
let run ~warmup_iterations ~measured_iterations f =
  (* Warmup: run the function but discard results *)
  for _ = 1 to warmup_iterations do
    f ();
    Stdlib.Gc.full_major ()
  done;
  (* Collect measured samples *)
  let raw_samples =
    Array.init measured_iterations ~f:(fun _ -> measure_once f)
  in
  let time_samples = Array.map raw_samples ~f:(fun s -> s.time_ns) in
  (* Remove outliers *)
  let clean_times, outliers_removed = remove_outliers time_samples in
  let sorted = sort_floats clean_times in
  let mean = compute_mean clean_times in
  let sd = compute_stddev clean_times mean in
  let n = Float.of_int (Array.length clean_times) in
  let ci_margin = t_critical_95 n *. sd /. Float.sqrt n in
  (* Aggregate GC stats *)
  let nf = Float.of_int measured_iterations in
  let avg_minor =
    Array.fold raw_samples ~init:0.0 ~f:(fun acc s -> acc +. s.minor_words)
    /. nf
  in
  let avg_major =
    Array.fold raw_samples ~init:0.0 ~f:(fun acc s -> acc +. s.major_words)
    /. nf
  in
  let avg_minor_gc =
    Array.fold raw_samples ~init:0 ~f:(fun acc s -> acc + s.minor_collections)
  in
  let avg_major_gc =
    Array.fold raw_samples ~init:0 ~f:(fun acc s -> acc + s.major_collections)
  in
  {
    samples = clean_times;
    count = Array.length clean_times;
    mean_ns = mean;
    median_ns = median sorted;
    stddev_ns = sd;
    min_ns = (if Array.length sorted > 0 then sorted.(0) else 0.0);
    max_ns =
      (if Array.length sorted > 0 then sorted.(Array.length sorted - 1) else 0.0);
    p5_ns = percentile sorted 0.05;
    p95_ns = percentile sorted 0.95;
    cv = (if Float.(mean > 0.0) then sd /. mean else 0.0);
    ci_lower_ns = mean -. ci_margin;
    ci_upper_ns = mean +. ci_margin;
    outliers_removed;
    avg_minor_words = avg_minor;
    avg_major_words = avg_major;
    avg_minor_collections = Float.of_int avg_minor_gc /. nf;
    avg_major_collections = Float.of_int avg_major_gc /. nf;
  }

(** Compare two stats: returns speedup ratio and statistical significance. *)
let compare ~before ~after ~name =
  let speedup = before.mean_ns /. after.mean_ns in
  let _t, _df, p_value =
    welch_t_test ~before:before.samples ~after:after.samples
  in
  let significant = Float.(p_value < 0.05) in
  let regression = significant && Float.(speedup < 1.0) in
  { benchmark = name; before; after; speedup; p_value; significant; regression }

(* ── Formatting helpers ───────────────────────────────────────────────── *)

let format_ns ns =
  if Float.(ns >= 1_000_000_000.0) then
    Printf.sprintf "%.2fs" (ns /. 1_000_000_000.0)
  else if Float.(ns >= 1_000_000.0) then
    Printf.sprintf "%.2fms" (ns /. 1_000_000.0)
  else if Float.(ns >= 1_000.0) then Printf.sprintf "%.2fus" (ns /. 1_000.0)
  else Printf.sprintf "%.0fns" ns

let format_words w =
  if Float.(w >= 1_000_000.0) then Printf.sprintf "%.1fM" (w /. 1_000_000.0)
  else if Float.(w >= 1_000.0) then Printf.sprintf "%.1fK" (w /. 1_000.0)
  else Printf.sprintf "%.0f" w
