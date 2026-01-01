type result = { name : string; stats : Runner.stats }

let header_line =
  "Example              | Time (ms) | Minor Words | Major Words | Minor GC | \
   Major GC"

let separator_line =
  "---------------------+-----------+-------------+-------------+----------+---------"

let format_result r =
  Printf.sprintf "%-20s | %9.2f | %11.1f | %11.1f | %8d | %8d" r.name
    r.stats.time_ms r.stats.minor_words r.stats.major_words
    r.stats.minor_collections r.stats.major_collections

let print_header () =
  Stdio.print_endline "";
  Stdio.print_endline "Benchmark Results";
  Stdio.print_endline
    "==================================================================================";
  Stdio.print_endline header_line;
  Stdio.print_endline separator_line

let print_result r = Stdio.print_endline (format_result r)

let print_footer () =
  Stdio.print_endline separator_line;
  Stdio.print_endline ""

let print_results results =
  print_header ();
  List.iter results ~f:print_result;
  print_footer ()

let print_summary results =
  let total_time =
    List.fold results ~init:0.0 ~f:(fun acc r -> acc +. r.stats.time_ms)
  in
  let total_minor =
    List.fold results ~init:0.0 ~f:(fun acc r -> acc +. r.stats.minor_words)
  in
  let total_major =
    List.fold results ~init:0.0 ~f:(fun acc r -> acc +. r.stats.major_words)
  in
  Stdio.printf "Total: %.2f ms, %.1f minor words, %.1f major words\n" total_time
    total_minor total_major
