let usage =
  {|Sirocco - A JavaScript runtime

Usage:
  sirocco <script.js>     Run a JavaScript file
  sirocco --version       Show version
  sirocco --help          Show this help message

Examples:
  sirocco hello.js        Run hello.js
  sirocco app.js arg1     Run app.js with arguments
|}

let version () =
  let v =
    match Build_info.V1.version () with
    | None -> "dev"
    | Some v -> Build_info.V1.Version.to_string v
  in
  Stdio.printf "%s\n" v

let run_script path args =
  let rt = Runtime.create () in
  Apis.Process.set_args (Array.of_list ([ "sirocco"; path ] @ args));
  Apis.Main.register_all (Runtime.context rt);
  match Runtime.run_file rt path with
  | out -> out
  | exception Sys_error msg ->
      Stdio.eprintf "Error: %s\n" msg;
      Stdlib.exit 1
  | exception JSC.Js_exception exn ->
      Stdio.eprintf "Uncaught %s\n" (JSC.Exception.to_string exn);
      Stdlib.exit 1
  | exception exn ->
      Stdio.eprintf "Error: %s\n" (Exn.to_string exn);
      Stdlib.exit 1

let () =
  let args = Array.to_list (Sys.get_argv ()) in
  match args with
  | [] | [ _ ] ->
      Stdio.print_string usage;
      Stdlib.exit 0
  | _ :: "--version" :: _ -> version ()
  | _ :: "--help" :: _ | _ :: "-h" :: _ -> Stdio.print_string usage
  | _ :: script :: rest ->
      if String.length script > 0 && Char.equal (String.get script 0) '-' then (
        Stdio.eprintf "Unknown option: %s\n" script;
        Stdio.print_string usage;
        Stdlib.exit 1)
      else run_script script rest
