(* Helper to call JS callback safely *)
let call_callback ctx callback args =
  match JSC.Object.call_as_function ctx callback args with
  | Ok _ -> ()
  | Error exn_value ->
      let exn = JSC.Exception.of_js_value ctx exn_value in
      Stdio.eprintf "Uncaught exception in DNS callback: %s\n%!"
        (JSC.Exception.to_string exn)

(* Create error object *)
let make_error ctx code msg =
  let err_obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx err_obj "code" (JSC.Value.make_string ctx code);
  JSC.Object.set_property ctx err_obj "message" (JSC.Value.make_string ctx msg);
  err_obj

(* dns.lookup(hostname, [options], callback) *)
let lookup ctx args =
  Event_loop.init ();

  if Array.length args < 2 then
    JSC.Value.make_undefined ctx
  else begin
    let hostname = JSC.Value.to_string ctx args.(0) in
    let callback_idx = Array.length args - 1 in
    let callback = args.(callback_idx) in

    (* Parse options if provided *)
    let family =
      if callback_idx >= 2 && JSC.Value.is_object ctx args.(1) then
        let opts = args.(1) in
        let family_val = JSC.Object.get_property ctx opts "family" in
        if JSC.Value.is_number ctx family_val then
          Int.of_float (JSC.Value.to_number ctx family_val)
        else 0 (* 0 = any *)
      else if callback_idx >= 2 && JSC.Value.is_number ctx args.(1) then
        Int.of_float (JSC.Value.to_number ctx args.(1))
      else 0
    in

    JSC.Value.protect ctx callback;

    let result = ref None in
    let error = ref None in

    let work () =
      try
        let addrs = Unix.getaddrinfo hostname "" [
          (if family = 4 then Unix.AI_FAMILY Unix.PF_INET
           else if family = 6 then Unix.AI_FAMILY Unix.PF_INET6
           else Unix.AI_FAMILY Unix.PF_INET);
          Unix.AI_SOCKTYPE Unix.SOCK_STREAM;
        ] in
        match addrs with
        | [] -> error := Some "ENOTFOUND"
        | addr :: _ ->
            match addr.Unix.ai_addr with
            | Unix.ADDR_INET (ip, _) ->
                let ip_str = Unix.string_of_inet_addr ip in
                let family =
                  if String.is_prefix ip_str ~prefix:":" then 6 else 4
                in
                result := Some (ip_str, family)
            | _ -> error := Some "ENOTFOUND"
      with
      | Not_found_s _ | Stdlib.Not_found -> error := Some "ENOTFOUND"
      | Unix.Unix_error (err, _, _) -> error := Some (Unix.error_message err)
      | exn -> error := Some (Exn.to_string exn)
    in

    let on_complete =
      JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
        JSC.Value.unprotect ctx callback;
        (match !error with
         | Some _err_msg ->
             let err_obj = make_error ctx "ENOTFOUND"
               (Printf.sprintf "getaddrinfo ENOTFOUND %s" hostname) in
             JSC.Object.set_property ctx err_obj "hostname"
               (JSC.Value.make_string ctx hostname);
             call_callback ctx callback [| err_obj |]
         | None ->
             match !result with
             | Some (ip, family) ->
                 call_callback ctx callback [|
                   JSC.Value.make_null ctx;
                   JSC.Value.make_string ctx ip;
                   JSC.Value.make_number ctx (Float.of_int family);
                 |]
             | None ->
                 let err_obj = make_error ctx "ENOTFOUND" "No address found" in
                 call_callback ctx callback [| err_obj |]);
        JSC.Value.make_undefined ctx)
    in

    ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool);
    JSC.Value.make_undefined ctx
  end

(* dns.resolve(hostname, [rrtype], callback) - resolve DNS records *)
let resolve ctx args =
  Event_loop.init ();

  if Array.length args < 2 then
    JSC.Value.make_undefined ctx
  else begin
    let hostname = JSC.Value.to_string ctx args.(0) in
    let callback_idx = Array.length args - 1 in
    let callback = args.(callback_idx) in

    (* For now, we only support A records via getaddrinfo *)
    let _rrtype =
      if callback_idx >= 2 && JSC.Value.is_string ctx args.(1) then
        JSC.Value.to_string ctx args.(1)
      else "A"
    in

    JSC.Value.protect ctx callback;

    let result = ref [] in
    let error = ref None in

    let work () =
      try
        let addrs = Unix.getaddrinfo hostname "" [
          Unix.AI_FAMILY Unix.PF_INET;
          Unix.AI_SOCKTYPE Unix.SOCK_STREAM;
        ] in
        result := List.filter_map addrs ~f:(fun addr ->
          match addr.Unix.ai_addr with
          | Unix.ADDR_INET (ip, _) -> Some (Unix.string_of_inet_addr ip)
          | _ -> None
        )
      with
      | Not_found_s _ | Stdlib.Not_found -> error := Some "ENOTFOUND"
      | Unix.Unix_error (err, _, _) -> error := Some (Unix.error_message err)
      | exn -> error := Some (Exn.to_string exn)
    in

    let on_complete =
      JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
        JSC.Value.unprotect ctx callback;
        (match !error with
         | Some _err_msg ->
             let err_obj = make_error ctx "ENOTFOUND"
               (Printf.sprintf "queryA ENOTFOUND %s" hostname) in
             call_callback ctx callback [| err_obj |]
         | None ->
             let addresses = List.map !result ~f:(fun ip ->
               JSC.Value.make_string ctx ip
             ) |> Array.of_list in
             let arr = JSC.Object.make_array ctx addresses in
             call_callback ctx callback [|
               JSC.Value.make_null ctx;
               arr;
             |]);
        JSC.Value.make_undefined ctx)
    in

    ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool);
    JSC.Value.make_undefined ctx
  end

(* dns.reverse(ip, callback) - reverse DNS lookup *)
let reverse ctx args =
  Event_loop.init ();

  if Array.length args < 2 then
    JSC.Value.make_undefined ctx
  else begin
    let ip = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in

    JSC.Value.protect ctx callback;

    let result = ref None in
    let error = ref None in

    let work () =
      try
        let inet_addr = Unix.inet_addr_of_string ip in
        let entry = Unix.gethostbyaddr inet_addr in
        result := Some entry.Unix.h_name
      with
      | Stdlib.Not_found -> error := Some "ENOTFOUND"
      | Unix.Unix_error (err, _, _) -> error := Some (Unix.error_message err)
      | exn -> error := Some (Exn.to_string exn)
    in

    let on_complete =
      JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
        JSC.Value.unprotect ctx callback;
        (match !error with
         | Some _err_msg ->
             let err_obj = make_error ctx "ENOTFOUND"
               (Printf.sprintf "getHostByAddr ENOTFOUND %s" ip) in
             call_callback ctx callback [| err_obj |]
         | None ->
             match !result with
             | Some hostname ->
                 let arr = JSC.Object.make_array ctx [|
                   JSC.Value.make_string ctx hostname
                 |] in
                 call_callback ctx callback [|
                   JSC.Value.make_null ctx;
                   arr;
                 |]
             | None ->
                 let err_obj = make_error ctx "ENOTFOUND" "No hostname found" in
                 call_callback ctx callback [| err_obj |]);
        JSC.Value.make_undefined ctx)
    in

    ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool);
    JSC.Value.make_undefined ctx
  end

(* Promise-based API *)
module Promises = struct
  let lookup ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx (make_error ctx "ERR_INVALID_ARG" "hostname is required")
    else
      let hostname = JSC.Value.to_string ctx args.(0) in
      let family =
        if Array.length args >= 2 && JSC.Value.is_object ctx args.(1) then
          let opts = args.(1) in
          let family_val = JSC.Object.get_property ctx opts "family" in
          if JSC.Value.is_number ctx family_val then
            Int.of_float (JSC.Value.to_number ctx family_val)
          else 0
        else 0
      in

      Promise.make_safe ctx (fun resolve reject ->
        let result = ref None in
        let error = ref None in

        let work () =
          try
            let hints = [
              (if family = 4 then Unix.AI_FAMILY Unix.PF_INET
               else if family = 6 then Unix.AI_FAMILY Unix.PF_INET6
               else Unix.AI_FAMILY Unix.PF_INET);
              Unix.AI_SOCKTYPE Unix.SOCK_STREAM;
            ] in
            let addrs = Unix.getaddrinfo hostname "" hints in
            match addrs with
            | [] -> error := Some "ENOTFOUND"
            | addr :: _ ->
                match addr.Unix.ai_addr with
                | Unix.ADDR_INET (ip, _) ->
                    let ip_str = Unix.string_of_inet_addr ip in
                    let family =
                      if String.is_prefix ip_str ~prefix:":" then 6 else 4
                    in
                    result := Some (ip_str, family)
                | _ -> error := Some "ENOTFOUND"
          with exn -> error := Some (Exn.to_string exn)
        in

        let on_complete =
          JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
            (match !error with
             | Some _ ->
                 let err_obj = make_error ctx "ENOTFOUND"
                   (Printf.sprintf "getaddrinfo ENOTFOUND %s" hostname) in
                 reject err_obj
             | None ->
                 match !result with
                 | Some (ip, family) ->
                     let obj = JSC.Object.make ctx in
                     JSC.Object.set_property ctx obj "address"
                       (JSC.Value.make_string ctx ip);
                     JSC.Object.set_property ctx obj "family"
                       (JSC.Value.make_number ctx (Float.of_int family));
                     resolve obj
                 | None ->
                     let err_obj = make_error ctx "ENOTFOUND" "No address found" in
                     reject err_obj);
            JSC.Value.make_undefined ctx)
        in

        ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool)
      )

  let resolve ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx (make_error ctx "ERR_INVALID_ARG" "hostname is required")
    else
      let hostname = JSC.Value.to_string ctx args.(0) in

      Promise.make_safe ctx (fun resolve reject ->
        let result = ref [] in
        let error = ref None in

        let work () =
          try
            let addrs = Unix.getaddrinfo hostname "" [
              Unix.AI_FAMILY Unix.PF_INET;
              Unix.AI_SOCKTYPE Unix.SOCK_STREAM;
            ] in
            result := List.filter_map addrs ~f:(fun addr ->
              match addr.Unix.ai_addr with
              | Unix.ADDR_INET (ip, _) -> Some (Unix.string_of_inet_addr ip)
              | _ -> None
            )
          with exn -> error := Some (Exn.to_string exn)
        in

        let on_complete =
          JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
            (match !error with
             | Some _ ->
                 let err_obj = make_error ctx "ENOTFOUND"
                   (Printf.sprintf "queryA ENOTFOUND %s" hostname) in
                 reject err_obj
             | None ->
                 let addresses = List.map !result ~f:(fun ip ->
                   JSC.Value.make_string ctx ip
                 ) |> Array.of_list in
                 resolve (JSC.Object.make_array ctx addresses));
            JSC.Value.make_undefined ctx)
        in

        ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool)
      )

  let register ctx dns =
    let make_fn name callback =
      JSC.Object.make_function_with_callback ctx (Some name) callback
    in
    let promises = JSC.Object.make ctx in
    JSC.Object.set_property ctx promises "lookup" (make_fn "lookup" lookup);
    JSC.Object.set_property ctx promises "resolve" (make_fn "resolve" resolve);
    JSC.Object.set_property ctx dns "promises" promises
end

(* Register the dns module *)
let register ctx =
  let global = JSC.Context.global_object ctx in
  let dns = JSC.Object.make ctx in

  let make_fn name callback =
    JSC.Object.make_function_with_callback ctx (Some name) callback
  in

  JSC.Object.set_property ctx dns "lookup" (make_fn "lookup" lookup);
  JSC.Object.set_property ctx dns "resolve" (make_fn "resolve" resolve);
  JSC.Object.set_property ctx dns "resolve4" (make_fn "resolve4" resolve);
  JSC.Object.set_property ctx dns "reverse" (make_fn "reverse" reverse);

  Promises.register ctx dns;

  JSC.Object.set_property ctx global "dns" dns

