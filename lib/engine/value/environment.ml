(** Lexical environment records — ES2024 9.1 *)

type t = Value.environment

exception Reference_error of string

(* ================================================================== *)
(* Creation                                                            *)
(* ================================================================== *)

let create_declarative outer : t =
  Env_declarative
    { de_bindings = Hashtbl.create 8; de_outer = outer; de_slots = [||] }

let create_declarative_with_slots num_slots outer : t =
  Env_declarative
    {
      de_bindings = Hashtbl.create 8;
      de_outer = outer;
      de_slots = Array.make num_slots Value.Undefined;
    }

let create_function_env ~this outer : t =
  Env_function
    {
      fe_declarative =
        { de_bindings = Hashtbl.create 8; de_outer = outer; de_slots = [||] };
      fe_this_value = this;
      fe_this_status = This_initialized;
    }

let create_function_env_with_slots ~this num_slots outer : t =
  Env_function
    {
      fe_declarative =
        {
          de_bindings = Hashtbl.create 8;
          de_outer = outer;
          de_slots = Array.make num_slots Value.Undefined;
        };
      fe_this_value = this;
      fe_this_status = This_initialized;
    }

let create_global_env (global_object : Value.obj) : t =
  Env_global
    {
      ge_object_record = global_object;
      ge_declarative_record =
        { de_bindings = Hashtbl.create 64; de_outer = None; de_slots = [||] };
      ge_var_names = Hashtbl.create 32;
    }

let create_object_env (obj : Value.obj) ~is_with outer : t =
  Env_object { oe_binding_object = obj; oe_is_with = is_with; oe_outer = outer }

let create_module_env ~specifier outer : t =
  Env_module
    {
      me_declarative =
        { de_bindings = Hashtbl.create 16; de_outer = outer; de_slots = [||] };
      me_imports = Hashtbl.create 8;
      me_module_cells = [||];
      me_import_meta = None;
      me_specifier = specifier;
    }

(* ================================================================== *)
(* Declarative env helpers                                             *)
(* ================================================================== *)

let get_declarative_env = function
  | Value.Env_declarative env -> Some env
  | Env_function env -> Some env.fe_declarative
  | Env_module env -> Some env.me_declarative
  | Env_global env -> Some env.ge_declarative_record
  | Env_object _ -> None

(* ================================================================== *)
(* Binding operations                                                  *)
(* ================================================================== *)

let create_binding (env : t) name ~mutable_ =
  match get_declarative_env env with
  | Some decl ->
      let binding : Value.binding =
        {
          bd_value = Value.Undefined;
          bd_initialized = false;
          bd_mutable = mutable_;
        }
      in
      Hashtbl.replace decl.de_bindings name binding
  | None -> (
      (* Object environment — create property on binding object *)
      match env with
      | Env_object oenv ->
          Js_object.set_property oenv.oe_binding_object name Value.Undefined
      | _ -> ())

let initialize_binding (env : t) name value =
  match get_declarative_env env with
  | Some decl -> (
      match Hashtbl.find_opt decl.de_bindings name with
      | Some binding ->
          binding.bd_value <- value;
          binding.bd_initialized <- true
      | None ->
          raise (Reference_error (Printf.sprintf "%s is not defined" name)))
  | None -> (
      match env with
      | Env_object oenv ->
          Js_object.set_property oenv.oe_binding_object name value
      | _ -> raise (Reference_error (Printf.sprintf "%s is not defined" name)))

let get_binding_from_decl decl name =
  match Hashtbl.find_opt decl.Value.de_bindings name with
  | Some binding ->
      if not binding.bd_initialized then
        raise
          (Reference_error
             (Printf.sprintf "Cannot access '%s' before initialization" name));
      Some binding.bd_value
  | None -> None

let rec get_binding (env : t) name =
  match env with
  | Env_declarative decl -> (
      match get_binding_from_decl decl name with
      | Some v -> v
      | None ->
          raise (Reference_error (Printf.sprintf "%s is not defined" name)))
  | Env_function fenv -> (
      match get_binding_from_decl fenv.fe_declarative name with
      | Some v -> v
      | None ->
          raise (Reference_error (Printf.sprintf "%s is not defined" name)))
  | Env_module menv -> (
      (* Check imports first *)
      match Hashtbl.find_opt menv.me_imports name with
      | Some ib ->
          (* Indirect binding — resolve from the source module *)
          get_binding ib.ib_module_env ib.ib_name
      | None -> (
          match get_binding_from_decl menv.me_declarative name with
          | Some v -> v
          | None ->
              raise (Reference_error (Printf.sprintf "%s is not defined" name)))
      )
  | Env_global genv -> (
      (* Check declarative record first, then object record *)
      match get_binding_from_decl genv.ge_declarative_record name with
      | Some v -> v
      | None -> Js_object.get_property genv.ge_object_record name)
  | Env_object oenv ->
      if Js_object.has_property oenv.oe_binding_object name then
        Js_object.get_property oenv.oe_binding_object name
      else raise (Reference_error (Printf.sprintf "%s is not defined" name))

let set_binding (env : t) name value =
  match get_declarative_env env with
  | Some decl -> (
      match Hashtbl.find_opt decl.de_bindings name with
      | Some binding ->
          if not binding.bd_initialized then
            raise
              (Reference_error
                 (Printf.sprintf "Cannot access '%s' before initialization" name));
          if not binding.bd_mutable then
            raise
              (Reference_error
                 (Printf.sprintf "Assignment to constant variable '%s'" name));
          binding.bd_value <- value
      | None ->
          raise (Reference_error (Printf.sprintf "%s is not defined" name)))
  | None -> (
      match env with
      | Env_object oenv ->
          Js_object.set_property oenv.oe_binding_object name value
      | _ -> raise (Reference_error (Printf.sprintf "%s is not defined" name)))

let has_binding (env : t) name =
  match get_declarative_env env with
  | Some decl -> Hashtbl.mem decl.de_bindings name
  | None -> (
      match env with
      | Env_object oenv -> Js_object.has_property oenv.oe_binding_object name
      | _ -> false)

let delete_binding (env : t) name =
  match get_declarative_env env with
  | Some decl ->
      if Hashtbl.mem decl.de_bindings name then (
        Hashtbl.remove decl.de_bindings name;
        true)
      else false
  | None -> (
      match env with
      | Env_object oenv -> Js_object.delete_property oenv.oe_binding_object name
      | _ -> false)

(* ================================================================== *)
(* this binding                                                        *)
(* ================================================================== *)

let get_this_binding (env : t) =
  match env with
  | Env_function fenv -> (
      match fenv.fe_this_status with
      | This_initialized -> fenv.fe_this_value
      | This_uninitialized ->
          raise
            (Reference_error
               "Must call super constructor in derived class before accessing \
                'this'")
      | This_lexical ->
          raise (Reference_error "'this' is not available in arrow functions"))
  | Env_global genv -> Value.Object genv.ge_object_record
  | _ -> Value.Undefined

let bind_this (env : t) value =
  match env with
  | Env_function fenv ->
      fenv.fe_this_value <- value;
      fenv.fe_this_status <- This_initialized
  | _ -> ()

(* ================================================================== *)
(* Environment chain                                                   *)
(* ================================================================== *)

let outer (env : t) =
  match env with
  | Env_declarative decl -> decl.de_outer
  | Env_function fenv -> fenv.fe_declarative.de_outer
  | Env_module menv -> menv.me_declarative.de_outer
  | Env_global _ -> None
  | Env_object oenv -> oenv.oe_outer

let rec lookup (env : t) name =
  if has_binding env name then get_binding env name
  else
    match outer env with
    | Some outer_env -> lookup outer_env name
    | None -> raise (Reference_error (Printf.sprintf "%s is not defined" name))

(* ================================================================== *)
(* Global environment helpers                                          *)
(* ================================================================== *)

let create_global_var (env : t) name value =
  match env with
  | Env_global genv ->
      Js_object.set_property genv.ge_object_record name value;
      Hashtbl.replace genv.ge_var_names name ()
  | _ -> ()

let create_global_function (env : t) name value =
  match env with
  | Env_global genv ->
      Js_object.set_property genv.ge_object_record name value;
      Hashtbl.replace genv.ge_var_names name ()
  | _ -> ()

let has_var_declaration (env : t) name =
  match env with
  | Env_global genv -> Hashtbl.mem genv.ge_var_names name
  | _ -> false
