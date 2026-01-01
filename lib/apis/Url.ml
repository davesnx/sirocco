type parsed_url = {
  protocol : string;
  username : string;
  password : string;
  hostname : string;
  port : string;
  pathname : string;
  search : string;
  hash : string;
}

let empty_url =
  {
    protocol = "";
    username = "";
    password = "";
    hostname = "";
    port = "";
    pathname = "";
    search = "";
    hash = "";
  }

let parse_url url_string =
  let len = String.length url_string in
  if len = 0 then empty_url
  else
    let idx = ref 0 in
    let peek () =
      if !idx < len then Some (String.get url_string !idx) else None
    in
    let advance () = Int.incr idx in
    let read_until chars =
      let start = !idx in
      while
        !idx < len
        && not (List.mem chars (String.get url_string !idx) ~equal:Char.equal)
      do
        advance ()
      done;
      String.sub url_string ~pos:start ~len:(!idx - start)
    in
    let protocol =
      let start = !idx in
      while !idx < len && Char.is_alphanum (String.get url_string !idx) do
        advance ()
      done;
      if !idx < len && Char.equal (String.get url_string !idx) ':' then (
        let proto = String.sub url_string ~pos:start ~len:(!idx - start) in
        advance ();
        proto ^ ":")
      else (
        idx := start;
        "")
    in
    if
      String.length protocol > 0
      && !idx + 1 < len
      && Char.equal (String.get url_string !idx) '/'
      && Char.equal (String.get url_string (!idx + 1)) '/'
    then (
      advance ();
      advance ())
    else ();
    let username, password =
      let start = !idx in
      let has_auth = ref false in
      let auth_end = ref !idx in
      let temp_idx = ref !idx in
      while !temp_idx < len do
        let c = String.get url_string !temp_idx in
        if Char.equal c '@' then (
          has_auth := true;
          auth_end := !temp_idx)
        else if Char.equal c '/' || Char.equal c '?' || Char.equal c '#' then
          temp_idx := len
        else ();
        Int.incr temp_idx
      done;
      if !has_auth then (
        let auth = String.sub url_string ~pos:start ~len:(!auth_end - start) in
        idx := !auth_end + 1;
        match String.lsplit2 auth ~on:':' with
        | Some (u, p) -> (u, p)
        | None -> (auth, ""))
      else ("", "")
    in
    let hostname =
      if
        (not (String.is_empty protocol))
        || String.is_prefix url_string ~prefix:"//"
      then read_until [ ':'; '/'; '?'; '#' ]
      else ""
    in
    let port =
      match peek () with
      | Some ':' ->
          advance ();
          read_until [ '/'; '?'; '#' ]
      | _ -> ""
    in
    let pathname =
      match peek () with
      | Some '/' -> read_until [ '?'; '#' ]
      | _ -> if String.is_empty hostname then read_until [ '?'; '#' ] else ""
    in
    let search =
      match peek () with
      | Some '?' ->
          advance ();
          let s = read_until [ '#' ] in
          if String.length s > 0 then "?" ^ s else ""
      | _ -> ""
    in
    let hash =
      match peek () with
      | Some '#' ->
          advance ();
          let h = String.sub url_string ~pos:!idx ~len:(len - !idx) in
          if String.length h > 0 then "#" ^ h else ""
      | _ -> ""
    in
    { protocol; username; password; hostname; port; pathname; search; hash }

let url_to_href url =
  let auth =
    if String.length url.username > 0 then
      if String.length url.password > 0 then
        url.username ^ ":" ^ url.password ^ "@"
      else url.username ^ "@"
    else ""
  in
  let host =
    if String.length url.port > 0 then url.hostname ^ ":" ^ url.port
    else url.hostname
  in
  let has_authority = String.length url.hostname > 0 in
  let authority =
    if has_authority then
      (if String.length url.protocol > 0 then "//" else "") ^ auth ^ host
    else ""
  in
  url.protocol ^ authority ^ url.pathname ^ url.search ^ url.hash

let parse_search_params search =
  let search =
    if String.is_prefix search ~prefix:"?" then
      String.chop_prefix_exn search ~prefix:"?"
    else search
  in
  if String.length search = 0 then []
  else
    String.split search ~on:'&'
    |> List.filter_map ~f:(fun pair ->
           if String.length pair = 0 then None
           else
             match String.lsplit2 pair ~on:'=' with
             | Some (k, v) -> Some (k, v)
             | None -> Some (pair, ""))

let encode_search_params params =
  if List.length params = 0 then ""
  else
    "?"
    ^ (List.map params ~f:(fun (k, v) ->
           if String.length v > 0 then k ^ "=" ^ v else k)
      |> String.concat ~sep:"&")

let make_url_object ctx url =
  let obj = JSC.Object.make ctx in
  let params = parse_search_params url.search in
  let params_storage = ref params in
  let update_search () =
    let new_search = encode_search_params !params_storage in
    JSC.Object.set_property ctx obj "search"
      (JSC.Value.make_string ctx new_search)
  in
  JSC.Object.set_property ctx obj "protocol"
    (JSC.Value.make_string ctx url.protocol);
  JSC.Object.set_property ctx obj "username"
    (JSC.Value.make_string ctx url.username);
  JSC.Object.set_property ctx obj "password"
    (JSC.Value.make_string ctx url.password);
  JSC.Object.set_property ctx obj "hostname"
    (JSC.Value.make_string ctx url.hostname);
  JSC.Object.set_property ctx obj "port" (JSC.Value.make_string ctx url.port);
  JSC.Object.set_property ctx obj "pathname"
    (JSC.Value.make_string ctx url.pathname);
  JSC.Object.set_property ctx obj "search"
    (JSC.Value.make_string ctx url.search);
  JSC.Object.set_property ctx obj "hash" (JSC.Value.make_string ctx url.hash);
  let host =
    if String.length url.port > 0 then url.hostname ^ ":" ^ url.port
    else url.hostname
  in
  JSC.Object.set_property ctx obj "host" (JSC.Value.make_string ctx host);
  let origin =
    if String.length url.protocol > 0 && String.length url.hostname > 0 then
      url.protocol ^ "//" ^ host
    else ""
  in
  JSC.Object.set_property ctx obj "origin" (JSC.Value.make_string ctx origin);
  JSC.Object.set_property ctx obj "href"
    (JSC.Value.make_string ctx (url_to_href url));
  let search_params = JSC.Object.make ctx in
  let append_fn =
    JSC.Object.make_function_with_callback ctx (Some "append") (fun _ctx args ->
        if Array.length args >= 2 then (
          let key = JSC.Value.to_string _ctx args.(0) in
          let value = JSC.Value.to_string _ctx args.(1) in
          params_storage := !params_storage @ [ (key, value) ];
          update_search ());
        JSC.Value.make_undefined _ctx)
  in
  let delete_fn =
    JSC.Object.make_function_with_callback ctx (Some "delete") (fun _ctx args ->
        if Array.length args >= 1 then (
          let key = JSC.Value.to_string _ctx args.(0) in
          params_storage :=
            List.filter !params_storage ~f:(fun (k, _) ->
                not (String.equal k key));
          update_search ());
        JSC.Value.make_undefined _ctx)
  in
  let get_fn =
    JSC.Object.make_function_with_callback ctx (Some "get") (fun _ctx args ->
        if Array.length args >= 1 then
          let key = JSC.Value.to_string _ctx args.(0) in
          match
            List.find !params_storage ~f:(fun (k, _) -> String.equal k key)
          with
          | Some (_, v) -> JSC.Value.make_string _ctx v
          | None -> JSC.Value.make_null _ctx
        else JSC.Value.make_null _ctx)
  in
  let get_all_fn =
    JSC.Object.make_function_with_callback ctx (Some "getAll") (fun _ctx args ->
        if Array.length args >= 1 then
          let key = JSC.Value.to_string _ctx args.(0) in
          let values =
            List.filter_map !params_storage ~f:(fun (k, v) ->
                if String.equal k key then Some (JSC.Value.make_string _ctx v)
                else None)
          in
          JSC.Object.make_array _ctx (Array.of_list values)
        else JSC.Object.make_array _ctx [||])
  in
  let has_fn =
    JSC.Object.make_function_with_callback ctx (Some "has") (fun _ctx args ->
        if Array.length args >= 1 then
          let key = JSC.Value.to_string _ctx args.(0) in
          let exists =
            List.exists !params_storage ~f:(fun (k, _) -> String.equal k key)
          in
          JSC.Value.make_bool _ctx exists
        else JSC.Value.make_bool _ctx false)
  in
  let set_fn =
    JSC.Object.make_function_with_callback ctx (Some "set") (fun _ctx args ->
        if Array.length args >= 2 then (
          let key = JSC.Value.to_string _ctx args.(0) in
          let value = JSC.Value.to_string _ctx args.(1) in
          let found = ref false in
          params_storage :=
            List.filter_map !params_storage ~f:(fun (k, v) ->
                if String.equal k key then
                  if not !found then (
                    found := true;
                    Some (k, value))
                  else None
                else Some (k, v));
          if not !found then
            params_storage := !params_storage @ [ (key, value) ];
          update_search ());
        JSC.Value.make_undefined _ctx)
  in
  let to_string_fn =
    JSC.Object.make_function_with_callback ctx (Some "toString")
      (fun _ctx _args ->
        let s = encode_search_params !params_storage in
        let s =
          if String.is_prefix s ~prefix:"?" then
            String.chop_prefix_exn s ~prefix:"?"
          else s
        in
        JSC.Value.make_string _ctx s)
  in
  JSC.Object.set_property ctx search_params "append" append_fn;
  JSC.Object.set_property ctx search_params "delete" delete_fn;
  JSC.Object.set_property ctx search_params "get" get_fn;
  JSC.Object.set_property ctx search_params "getAll" get_all_fn;
  JSC.Object.set_property ctx search_params "has" has_fn;
  JSC.Object.set_property ctx search_params "set" set_fn;
  JSC.Object.set_property ctx search_params "toString" to_string_fn;
  JSC.Object.set_property ctx obj "searchParams" search_params;
  obj

let url_constructor ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let url_string = JSC.Value.to_string ctx args.(0) in
    let base_url =
      if Array.length args >= 2 && not (JSC.Value.is_undefined ctx args.(1))
      then
        let base = JSC.Value.to_string ctx args.(1) in
        Some (parse_url base)
      else None
    in
    let parsed = parse_url url_string in
    let resolved =
      match base_url with
      | None -> parsed
      | Some base ->
          if String.length parsed.protocol > 0 then parsed
          else if String.length parsed.hostname > 0 then
            { parsed with protocol = base.protocol }
          else if String.is_prefix parsed.pathname ~prefix:"/" then
            {
              parsed with
              protocol = base.protocol;
              hostname = base.hostname;
              port = base.port;
            }
          else
            let base_path =
              match String.rsplit2 base.pathname ~on:'/' with
              | Some (dir, _) -> dir ^ "/"
              | None -> "/"
            in
            {
              parsed with
              protocol = base.protocol;
              hostname = base.hostname;
              port = base.port;
              pathname = base_path ^ parsed.pathname;
            }
    in
    make_url_object ctx resolved

let url_search_params_constructor ctx args =
  let init =
    if Array.length args >= 1 then JSC.Value.to_string ctx args.(0) else ""
  in
  let url =
    {
      empty_url with
      search = (if String.is_prefix init ~prefix:"?" then init else "?" ^ init);
    }
  in
  let obj = make_url_object ctx url in
  JSC.Object.get_property ctx obj "searchParams"

let register ctx =
  let global = JSC.Context.global_object ctx in
  let url_ctor =
    JSC.Object.make_function_with_callback ctx (Some "URL") url_constructor
  in
  let url_search_params_ctor =
    JSC.Object.make_function_with_callback ctx (Some "URLSearchParams")
      url_search_params_constructor
  in
  JSC.Object.set_property ctx global "URL" url_ctor;
  JSC.Object.set_property ctx global "URLSearchParams" url_search_params_ctor
