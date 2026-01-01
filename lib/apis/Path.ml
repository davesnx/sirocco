let sep = if Stdlib.Sys.win32 then "\\" else "/"
let delimiter = if Stdlib.Sys.win32 then ";" else ":"

let is_absolute path =
  if String.length path = 0 then false
  else if Stdlib.Sys.win32 then
    (String.length path >= 2 && Char.equal (String.get path 1) ':')
    || String.is_prefix path ~prefix:"\\"
  else Char.equal (String.get path 0) '/'

let normalize path =
  if String.length path = 0 then "."
  else
    let is_abs = is_absolute path in
    let parts = String.split path ~on:(Char.of_string sep) in
    let rec process acc = function
      | [] -> List.rev acc
      | "" :: rest -> process acc rest
      | "." :: rest -> process acc rest
      | ".." :: rest -> (
          match acc with
          | [] -> if is_abs then process [] rest else process [ ".." ] rest
          | ".." :: _ -> process (".." :: acc) rest
          | _ :: acc' -> process acc' rest)
      | part :: rest -> process (part :: acc) rest
    in
    let normalized = process [] parts in
    let result = String.concat ~sep normalized in
    if is_abs then sep ^ result
    else if String.length result = 0 then "."
    else result

let join_paths paths =
  let joined = String.concat ~sep paths in
  normalize joined

let resolve_paths paths =
  let cwd = Stdlib.Sys.getcwd () in
  let rec resolve acc = function
    | [] -> acc
    | path :: rest ->
        let new_acc =
          if is_absolute path then path else join_paths [ acc; path ]
        in
        resolve new_acc rest
  in
  normalize (resolve cwd paths)

let dirname path =
  if String.length path = 0 then "."
  else
    match String.rsplit2 path ~on:(Char.of_string sep) with
    | None -> "."
    | Some ("", _) -> sep
    | Some (dir, _) -> dir

let basename path =
  if String.length path = 0 then ""
  else
    let path = String.rstrip path ~drop:(Char.equal (Char.of_string sep)) in
    match String.rsplit2 path ~on:(Char.of_string sep) with
    | None -> path
    | Some (_, base) -> base

let extname path =
  let base = basename path in
  match String.rsplit2 base ~on:'.' with
  | None -> ""
  | Some ("", _) -> ""
  | Some (_, ext) -> "." ^ ext

let parse path =
  let dir = dirname path in
  let base = basename path in
  let ext = extname path in
  let name =
    if String.length ext > 0 then String.chop_suffix_exn base ~suffix:ext
    else base
  in
  let root = if is_absolute path then sep else "" in
  (root, dir, base, name, ext)

let join_callback ctx args =
  let paths = Array.to_list args |> List.map ~f:(JSC.Value.to_string ctx) in
  let result = join_paths paths in
  JSC.Value.make_string ctx result

let resolve_callback ctx args =
  let paths = Array.to_list args |> List.map ~f:(JSC.Value.to_string ctx) in
  let result = resolve_paths paths in
  JSC.Value.make_string ctx result

let dirname_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_string ctx "."
  else
    let path = JSC.Value.to_string ctx args.(0) in
    JSC.Value.make_string ctx (dirname path)

let basename_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_string ctx ""
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let base = basename path in
    let result =
      if Array.length args >= 2 then
        let ext = JSC.Value.to_string ctx args.(1) in
        if String.is_suffix base ~suffix:ext then
          String.chop_suffix_exn base ~suffix:ext
        else base
      else base
    in
    JSC.Value.make_string ctx result

let extname_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_string ctx ""
  else
    let path = JSC.Value.to_string ctx args.(0) in
    JSC.Value.make_string ctx (extname path)

let is_absolute_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_bool ctx false
  else
    let path = JSC.Value.to_string ctx args.(0) in
    JSC.Value.make_bool ctx (is_absolute path)

let normalize_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_string ctx "."
  else
    let path = JSC.Value.to_string ctx args.(0) in
    JSC.Value.make_string ctx (normalize path)

let parse_callback ctx args =
  if Array.length args < 1 then (
    let obj = JSC.Object.make ctx in
    JSC.Object.set_property ctx obj "root" (JSC.Value.make_string ctx "");
    JSC.Object.set_property ctx obj "dir" (JSC.Value.make_string ctx "");
    JSC.Object.set_property ctx obj "base" (JSC.Value.make_string ctx "");
    JSC.Object.set_property ctx obj "name" (JSC.Value.make_string ctx "");
    JSC.Object.set_property ctx obj "ext" (JSC.Value.make_string ctx "");
    obj)
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let root, dir, base, name, ext = parse path in
    let obj = JSC.Object.make ctx in
    JSC.Object.set_property ctx obj "root" (JSC.Value.make_string ctx root);
    JSC.Object.set_property ctx obj "dir" (JSC.Value.make_string ctx dir);
    JSC.Object.set_property ctx obj "base" (JSC.Value.make_string ctx base);
    JSC.Object.set_property ctx obj "name" (JSC.Value.make_string ctx name);
    JSC.Object.set_property ctx obj "ext" (JSC.Value.make_string ctx ext);
    obj

let format_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_string ctx ""
  else
    let obj = args.(0) in
    let get_str prop =
      let v = JSC.Object.get_property ctx obj prop in
      if JSC.Value.is_string ctx v then JSC.Value.to_string ctx v else ""
    in
    let dir = get_str "dir" in
    let base = get_str "base" in
    let name = get_str "name" in
    let ext = get_str "ext" in
    let result =
      if String.length base > 0 then
        if String.length dir > 0 then dir ^ sep ^ base else base
      else
        let filename = name ^ ext in
        if String.length dir > 0 then dir ^ sep ^ filename else filename
    in
    JSC.Value.make_string ctx result

let register ctx =
  let global = JSC.Context.global_object ctx in
  let path_obj = JSC.Object.make ctx in
  let join_fn =
    JSC.Object.make_function_with_callback ctx (Some "join") join_callback
  in
  let resolve_fn =
    JSC.Object.make_function_with_callback ctx (Some "resolve") resolve_callback
  in
  let dirname_fn =
    JSC.Object.make_function_with_callback ctx (Some "dirname") dirname_callback
  in
  let basename_fn =
    JSC.Object.make_function_with_callback ctx (Some "basename")
      basename_callback
  in
  let extname_fn =
    JSC.Object.make_function_with_callback ctx (Some "extname") extname_callback
  in
  let is_absolute_fn =
    JSC.Object.make_function_with_callback ctx (Some "isAbsolute")
      is_absolute_callback
  in
  let normalize_fn =
    JSC.Object.make_function_with_callback ctx (Some "normalize")
      normalize_callback
  in
  let parse_fn =
    JSC.Object.make_function_with_callback ctx (Some "parse") parse_callback
  in
  let format_fn =
    JSC.Object.make_function_with_callback ctx (Some "format") format_callback
  in
  JSC.Object.set_property ctx path_obj "join" join_fn;
  JSC.Object.set_property ctx path_obj "resolve" resolve_fn;
  JSC.Object.set_property ctx path_obj "dirname" dirname_fn;
  JSC.Object.set_property ctx path_obj "basename" basename_fn;
  JSC.Object.set_property ctx path_obj "extname" extname_fn;
  JSC.Object.set_property ctx path_obj "isAbsolute" is_absolute_fn;
  JSC.Object.set_property ctx path_obj "normalize" normalize_fn;
  JSC.Object.set_property ctx path_obj "parse" parse_fn;
  JSC.Object.set_property ctx path_obj "format" format_fn;
  JSC.Object.set_property ctx path_obj "sep" (JSC.Value.make_string ctx sep);
  JSC.Object.set_property ctx path_obj "delimiter"
    (JSC.Value.make_string ctx delimiter);
  JSC.Object.set_property ctx global "path" path_obj
