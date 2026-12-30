let usage =
  {|Sirocco - A JavaScript runtime

Usage:
  sirocco <script.js>             Run a JavaScript file (default: engine)
  sirocco --jsc <script.js>       Run a JavaScript file using the legacy JSC backend
  sirocco --version               Show version
  sirocco --help                  Show this help message
  sirocco --dump-ast <file>       Parse and print the AST
  sirocco --dump-scope <file>     Analyze and print the scope tree
  sirocco --dump-bytecode <file>  Compile and print bytecode disassembly
  sirocco --profile <file>        Run with execution profiling (instruction counts, phase timing)

Examples:
  sirocco hello.js                Run hello.js using the engine
  sirocco --jsc hello.js          Run hello.js using the legacy JSC backend
  sirocco app.js arg1             Run app.js with arguments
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

let dump_ast path =
  let source = Stdio.In_channel.read_all path in
  match Engine_parser.Parse.parse_string source with
  | Ok ast -> Stdio.print_string (Engine_ast.Js_ast_printer.to_string ast)
  | Error errs ->
      List.iter errs ~f:(fun (e : Engine_parser.Flow_bridge.parse_error) ->
          Stdio.eprintf "%d:%d: %s\n" e.loc.start.line e.loc.start.column
            e.message);
      Stdlib.exit 1

let dump_scope path =
  let source = Stdio.In_channel.read_all path in
  match Engine_parser.Parse.parse_string source with
  | Ok ast ->
      let result = Engine_analyzer.Analyze.analyze ast in
      let tree = result.scope_tree in
      let open Engine_analyzer.Scope in
      (* Print errors *)
      List.iter result.errors ~f:(fun (e : analysis_error) ->
          Stdio.eprintf "Error %d:%d: %s\n" e.loc.start.line e.loc.start.column
            e.message);
      (* Print scope tree *)
      let pp_kind = function
        | Global -> "Global"
        | Module -> "Module"
        | Function { func_id; is_arrow; _ } ->
            Printf.sprintf "Function(%d%s)" func_id
              (if is_arrow then ",arrow" else "")
        | FunctionBody -> "FunctionBody"
        | Block -> "Block"
        | Switch -> "Switch"
        | Class -> "Class"
        | CatchBody -> "CatchBody"
        | With -> "With"
        | Eval { is_direct; is_strict } ->
            Printf.sprintf "Eval(direct=%b,strict=%b)" is_direct is_strict
        | StaticInitializer -> "StaticInitializer"
      in
      let pp_vm_location = function
        | None -> "None"
        | Some VGlobal -> "VGlobal"
        | Some (VArgument i) -> Printf.sprintf "VArgument(%d)" i
        | Some (VLocalRegister i) -> Printf.sprintf "VLocalRegister(%d)" i
        | Some (VScope { scope_id; index }) ->
            Printf.sprintf "VScope(%d,%d)" scope_id index
        | Some (VModuleScope { scope_id; index }) ->
            Printf.sprintf "VModuleScope(%d,%d)" scope_id index
        | Some VEvalVar -> "VEvalVar"
        | Some VWithVar -> "VWithVar"
      in
      for i = 0 to num_nodes tree - 1 do
        try
          let node = get_node tree i in
          Stdio.printf "Scope %d: %s (parent=%s, enclosing=%d, regs=%d%s%s)\n"
            node.id (pp_kind node.kind)
            (match node.parent with
            | Some p -> Int.to_string p
            | None -> "none")
            node.enclosing_scope node.num_local_registers
            (if node.supports_dynamic_access then " [dynamic-access]" else "")
            (if node.supports_dynamic_bindings then " [dynamic-bindings]"
             else "");
          Bindings.iter
            (fun (name, (binding : binding)) ->
              let flags = ref [] in
              if binding.is_captured then flags := "captured" :: !flags;
              if binding.force_vm_scope then flags := "force-scope" :: !flags;
              if binding.needs_tdz_check then flags := "tdz" :: !flags;
              if binding.is_exported then flags := "exported" :: !flags;
              let flag_str =
                if List.is_empty !flags then ""
                else " [" ^ String.concat ~sep:"," !flags ^ "]"
              in
              Stdio.printf "  %s: %s%s\n" name
                (pp_vm_location binding.vm_location)
                flag_str)
            node.bindings
        with _ -> ()
      done
  | Error errs ->
      List.iter errs ~f:(fun (e : Engine_parser.Flow_bridge.parse_error) ->
          Stdio.eprintf "%d:%d: %s\n" e.loc.start.line e.loc.start.column
            e.message);
      Stdlib.exit 1

let dump_bytecode path =
  let source = Stdio.In_channel.read_all path in
  match Engine_parser.Parse.parse_string source with
  | Ok ast ->
      let analysis = Engine_analyzer.Analyze.analyze ast in
      let program = Engine_bytecode.Generator.compile_program ast analysis in
      Stdio.print_string
        (Engine_bytecode.Disassembler.disassemble_program program)
  | Error errs ->
      List.iter errs ~f:(fun (e : Engine_parser.Flow_bridge.parse_error) ->
          Stdio.eprintf "%d:%d: %s\n" e.loc.start.line e.loc.start.column
            e.message);
      Stdlib.exit 1

let run_engine ?(profile = false) path =
  let open Engine_value in
  let source = Stdio.In_channel.read_all path in
  let profile_data =
    if profile then Some (Engine_vm.Vm.enable_profiling ()) else None
  in
  let ctx = Engine_vm.Vm.create_context () in
  (* Set up console.log *)
  let console_obj = Js_object.create () in
  Engine_vm.Vm.register_on_object ctx console_obj "log"
    (fun _ctx ~this:_ ~args ->
      let parts =
        Array.to_list args
        |> List.map ~f:(fun (v : Value.t) ->
               match v with
               | Undefined -> "undefined"
               | Null -> "null"
               | Boolean true -> "true"
               | Boolean false -> "false"
               | Int i -> Int.to_string i
               | Float f ->
                   if Float.is_nan f then "NaN"
                   else if Float.is_inf f then
                     if Float.( > ) f 0.0 then "Infinity" else "-Infinity"
                   else
                     let i = Float.to_int f in
                     if Float.equal (Float.of_int i) f then Int.to_string i
                     else Printf.sprintf "%g" f
               | String s -> Js_string.to_string s
               | Symbol _ -> "Symbol()"
               | BigInt z -> Z.to_string z
               | Object _ -> "[object Object]")
      in
      Stdio.printf "%s\n" (String.concat ~sep:" " parts);
      Ok Value.Undefined);
  Js_object.set_property
    (Engine_vm.Vm.global_object ctx)
    "console" (Value.Object console_obj);
  (* Also register a global print function for convenience *)
  Engine_vm.Vm.register_global ctx "print" (fun _ctx ~this:_ ~args ->
      let parts =
        Array.to_list args
        |> List.map ~f:(fun (v : Value.t) ->
               match v with
               | String s -> Js_string.to_string s
               | Int i -> Int.to_string i
               | Float f ->
                   let i = Float.to_int f in
                   if Float.equal (Float.of_int i) f then Int.to_string i
                   else Printf.sprintf "%g" f
               | _ -> "<value>")
      in
      Stdio.printf "%s\n" (String.concat ~sep:" " parts);
      Ok Value.Undefined);
  (* Register Error constructors *)
  let register_error_ctor name =
    Engine_vm.Vm.register_global ctx name (fun _ctx ~this ~args ->
        let message =
          match args with
          | [| String s |] -> Js_string.to_string s
          | [| Int i |] -> Int.to_string i
          | [| Float f |] ->
              let i = Float.to_int f in
              if Float.equal (Float.of_int i) f then Int.to_string i
              else Printf.sprintf "%g" f
          | _ -> ""
        in
        let obj =
          match this with Value.Object o -> o | _ -> Js_object.create ()
        in
        Js_object.set_property obj "name"
          (Value.String (Js_string.of_string name));
        Js_object.set_property obj "message"
          (Value.String (Js_string.of_string message));
        Js_object.set_property obj "stack"
          (Value.String (Js_string.of_string (name ^ ": " ^ message)));
        Ok (Value.Object obj))
  in
  register_error_ctor "Error";
  register_error_ctor "TypeError";
  register_error_ctor "RangeError";
  register_error_ctor "ReferenceError";
  register_error_ctor "SyntaxError";
  register_error_ctor "URIError";
  register_error_ctor "EvalError";
  let t0 = Unix.gettimeofday () in
  let parse_result = Engine_parser.Parse.parse_string source in
  let t1 = Unix.gettimeofday () in
  match parse_result with
  | Error errs ->
      List.iter errs ~f:(fun (e : Engine_parser.Flow_bridge.parse_error) ->
          Stdio.eprintf "%d:%d: %s\n" e.loc.start.line e.loc.start.column
            e.message);
      Stdlib.exit 1
  | Ok ast ->
      let analysis = Engine_analyzer.Analyze.analyze ast in
      let t2 = Unix.gettimeofday () in
      let program = Engine_bytecode.Generator.compile_program ast analysis in
      let t3 = Unix.gettimeofday () in
      (match Engine_vm.Vm.execute_program ctx program with
      | Ok _ -> ()
      | Error exn_val ->
          let msg =
            match exn_val with
            | Value.Object obj ->
                let n = Js_object.get_property obj "name" in
                let m = Js_object.get_property obj "message" in
                Printf.sprintf "%s: %s"
                  (match n with
                  | String s -> Js_string.to_string s
                  | _ -> "Error")
                  (match m with String s -> Js_string.to_string s | _ -> "")
            | String s -> Js_string.to_string s
            | _ -> "Unknown error"
          in
          Stdio.eprintf "Engine error: %s\n" msg;
          Stdlib.exit 1);
      let t4 = Unix.gettimeofday () in
      (* Print profile and timing data *)
      Option.iter profile_data ~f:(fun p ->
          Engine_vm.Vm.disable_profiling ();
          let report = Engine_vm.Vm.get_profile_report p in
          Stdio.eprintf "%s" report;
          let ms dt = dt *. 1000.0 in
          let total = t4 -. t0 in
          Stdio.eprintf "Total time:              %.3fs\n" total;
          Stdio.eprintf "  Parsing:               %.3fs (%.1f%%)\n" (t1 -. t0)
            (ms (t1 -. t0) /. ms total *. 100.0);
          Stdio.eprintf "  Analysis:              %.3fs (%.1f%%)\n" (t2 -. t1)
            (ms (t2 -. t1) /. ms total *. 100.0);
          Stdio.eprintf "  Compilation:           %.3fs (%.1f%%)\n" (t3 -. t2)
            (ms (t3 -. t2) /. ms total *. 100.0);
          Stdio.eprintf "  Execution:             %.3fs (%.1f%%)\n" (t4 -. t3)
            (ms (t4 -. t3) /. ms total *. 100.0))

let () =
  let args = Array.to_list (Sys.get_argv ()) in
  match args with
  | [] | [ _ ] ->
      Stdio.print_string usage;
      Stdlib.exit 0
  | _ :: "--version" :: _ -> version ()
  | _ :: "--help" :: _ | _ :: "-h" :: _ -> Stdio.print_string usage
  | _ :: "--dump-ast" :: path :: _ -> dump_ast path
  | _ :: "--dump-scope" :: path :: _ -> dump_scope path
  | [ _; "--dump-ast" ] ->
      Stdio.eprintf "Error: --dump-ast requires a file path\n";
      Stdlib.exit 1
  | _ :: "--dump-bytecode" :: path :: _ -> dump_bytecode path
  | _ :: "--jsc" :: path :: rest -> run_script path rest
  | [ _; "--jsc" ] ->
      Stdio.eprintf "Error: --jsc requires a file path\n";
      Stdlib.exit 1
  | [ _; "--dump-scope" ] ->
      Stdio.eprintf "Error: --dump-scope requires a file path\n";
      Stdlib.exit 1
  | [ _; "--dump-bytecode" ] ->
      Stdio.eprintf "Error: --dump-bytecode requires a file path\n";
      Stdlib.exit 1
  | _ :: "--profile" :: path :: _ -> run_engine ~profile:true path
  | [ _; "--profile" ] ->
      Stdio.eprintf "Error: --profile requires a file path\n";
      Stdlib.exit 1
  | _ :: script :: _rest ->
      if String.length script > 0 && Char.equal (String.get script 0) '-' then (
        Stdio.eprintf "Unknown option: %s\n" script;
        Stdio.print_string usage;
        Stdlib.exit 1)
      else run_engine script
