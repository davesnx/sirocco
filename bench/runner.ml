type stats = {
  time_ms : float;
  minor_words : float;
  major_words : float;
  minor_collections : int;
  major_collections : int;
}

let empty_stats =
  {
    time_ms = 0.0;
    minor_words = 0.0;
    major_words = 0.0;
    minor_collections = 0;
    major_collections = 0;
  }

let add_stats a b =
  {
    time_ms = a.time_ms +. b.time_ms;
    minor_words = a.minor_words +. b.minor_words;
    major_words = a.major_words +. b.major_words;
    minor_collections = a.minor_collections + b.minor_collections;
    major_collections = a.major_collections + b.major_collections;
  }

let avg_stats stats n =
  let n = Float.of_int n in
  {
    time_ms = stats.time_ms /. n;
    minor_words = stats.minor_words /. n;
    major_words = stats.major_words /. n;
    minor_collections = Int.of_float (Float.of_int stats.minor_collections /. n);
    major_collections = Int.of_float (Float.of_int stats.major_collections /. n);
  }

let measure_once f =
  Stdlib.Gc.full_major ();
  let gc_before = Stdlib.Gc.stat () in
  let start_time = Unix.gettimeofday () in
  f ();
  let end_time = Unix.gettimeofday () in
  let gc_after = Stdlib.Gc.stat () in
  {
    time_ms = (end_time -. start_time) *. 1000.0;
    minor_words = gc_after.minor_words -. gc_before.minor_words;
    major_words = gc_after.major_words -. gc_before.major_words;
    minor_collections = gc_after.minor_collections - gc_before.minor_collections;
    major_collections = gc_after.major_collections - gc_before.major_collections;
  }

let run_benchmark ~warmup ~iterations f =
  (if warmup then
     let _ = f () in
     Stdlib.Gc.full_major ());
  let rec loop acc n =
    if n <= 0 then acc
    else
      let stats = measure_once f in
      loop (add_stats acc stats) (n - 1)
  in
  let total = loop empty_stats iterations in
  avg_stats total iterations
