open Engine_ast
open Engine_analyzer

[@@@ocaml.warning "-32-33-69"]

(** Bytecode generator: compiles analyzed AST to bytecode.

    See {!Generator} for documentation. *)

(* {1 Expression Destination} *)

(** Where should an expression's result go? *)
type expr_dest =
  | DAny
      (** Result can go in any register; if already in a register, no mov. *)
  | DNewTemporary
      (** Must allocate a fresh temporary. Used for call argument sequences. *)
  | DFixed of Instruction.register  (** Must go into this specific register. *)

(* {1 Statement Completion} *)

type stmt_completion = Normal | Abrupt

let combine_completion a b =
  match (a, b) with Abrupt, Abrupt -> Abrupt | _ -> Normal

(* {1 Pending Function} *)

type pending_function = {
  scope_node_id : Scope.scope_node_id;
  func : Js_ast.function_;
  name : string option;
  is_declaration : bool;
  is_arrow : bool;
  is_method : bool;
  is_constructor : bool;
  is_class_constructor : bool;
  is_derived_constructor : bool;
  constant_slot : Instruction.constant_index;
      (** Slot in the parent's constant table to patch with the function index. *)
}

(* {1 Jump Target} *)

type jump_target = {
  break_label : Writer.label;
  continue_label : Writer.label option;
  label_name : string option;
}

(* {1 Scope Stack} *)

type scope_stack = {
  scope_node_id : Scope.scope_node_id;
  parent : scope_stack option;
}
(** Compile-time scope chain for computing scope depths. *)

(* {1 Function Generator State} *)

(** Global func_id counter, shared across all function generators. This mirrors
    the analyzer's sequential func_id allocation so that each function
    encountered during code gen can look up its scope node. *)
let global_func_id_counter = ref 0

let next_gen_func_id () =
  let id = !global_func_id_counter in
  global_func_id_counter := id + 1;
  id

(** Child scope cursor: tracks which child scope to use next for each parent.
    Key: parent scope_node_id, value: remaining child scope_node_ids. When the
    generator enters a non-function scope (block, for-loop, etc.), it pops the
    next child scope from this cursor. *)
let child_scope_cursor : (int * int list) list ref = ref []

let init_child_cursor scope_tree parent_id =
  let children = Scope.child_scopes scope_tree parent_id in
  (* Filter out Function scopes since those are handled by func_id *)
  let non_func_children =
    let is_not_function cid =
      let node = Scope.get_node scope_tree cid in
      match node.kind with Scope.Function _ -> false | _ -> true
    in
    Stdlib.List.filter is_not_function children
  in
  child_scope_cursor :=
    (parent_id, non_func_children)
    :: Stdlib.List.filter (fun (k, _) -> k <> parent_id) !child_scope_cursor

let next_child_scope parent_id =
  match
    Stdlib.List.find_opt (fun (k, _) -> k = parent_id) !child_scope_cursor
  with
  | Some (_, hd :: tl) ->
      child_scope_cursor :=
        (parent_id, tl)
        :: Stdlib.List.filter (fun (k, _) -> k <> parent_id) !child_scope_cursor;
      Some hd
  | _ -> None

type func_gen = {
  writer : Writer.t;
  scope_tree : Scope.t;
  mutable register_allocator : Register_allocator.t;
  constant_table : Constant_table.Builder.t;
  exception_handlers : Exception_handlers.Builder.t;
  source_map : Source_map.Builder.t;
  mutable scope_stack : scope_stack option;
  mutable jump_targets : jump_target list;
  mutable pending_functions : pending_function Queue.t;
  mutable is_strict : bool;
  mutable is_constructor : bool;
  mutable is_class_constructor : bool;
  mutable is_base_constructor : bool;
  mutable is_async : bool;
  mutable is_generator : bool;
  mutable is_arrow : bool;
  mutable num_parameters : int;
  mutable function_length : int;
  mutable has_rest_parameter : bool;
  mutable needs_mapped_arguments : bool;
  name : string option;
}

(* {1 Constructor Helpers} *)

let create_func_gen scope_tree ~name =
  let constant_table = Constant_table.Builder.create () in
  let source_map = Source_map.Builder.create () in
  let writer = Writer.create constant_table source_map in
  {
    writer;
    scope_tree;
    register_allocator = Register_allocator.create ~num_local_registers:0;
    constant_table;
    exception_handlers = Exception_handlers.Builder.create ();
    source_map;
    scope_stack = None;
    jump_targets = [];
    pending_functions = Queue.create ();
    is_strict = false;
    is_constructor = false;
    is_class_constructor = false;
    is_base_constructor = false;
    is_async = false;
    is_generator = false;
    is_arrow = false;
    num_parameters = 0;
    function_length = 0;
    has_rest_parameter = false;
    needs_mapped_arguments = false;
    name;
  }

(* {1 Scope Helpers} *)

let push_scope_stack g scope_node_id =
  g.scope_stack <- Some { scope_node_id; parent = g.scope_stack }

let pop_scope_stack g =
  match g.scope_stack with
  | Some { parent; _ } -> g.scope_stack <- parent
  | None -> failwith "Generator: pop_scope_stack on empty stack"

(** Find the depth (number of runtime scope hops) from current scope to target
    scope. Only counts scopes that have a vm_scope (runtime scope objects),
    since scopes without vm_scope don't exist at runtime. *)
let find_scope_depth g target_scope_id =
  let rec walk stack depth =
    match stack with
    | None ->
        failwith
          (Printf.sprintf
             "Generator.find_scope_depth: scope %d not found in chain"
             target_scope_id)
    | Some { scope_node_id; parent } ->
        if scope_node_id = target_scope_id then depth
        else
          let node = Scope.get_node g.scope_tree scope_node_id in
          let next_depth =
            match node.vm_scope with Some _ -> depth + 1 | None -> depth
          in
          walk parent next_depth
  in
  walk g.scope_stack 0

(* {1 Temp Register Helpers} *)

let alloc_tmp g = Register_allocator.allocate g.register_allocator

let alloc_tmp_n g n =
  Register_allocator.allocate_consecutive g.register_allocator n

let release_tmp g r = Register_allocator.release g.register_allocator r

(** Allocate a register for the given destination. *)
let alloc_dest g dest =
  match dest with DAny | DNewTemporary -> alloc_tmp g | DFixed r -> r

(** Move result register to destination if needed. For DAny, returns src as-is
    (caller owns it). For DNewTemporary, allocates a fresh temp, copies, and
    releases src. For DFixed, copies to the fixed register and releases src if
    it's a temp. *)
let mov_to_dest g dest src =
  match dest with
  | DAny -> src
  | DNewTemporary ->
      let d = alloc_tmp g in
      if d <> src then Writer.emit_op_reg_reg g.writer Instruction.Mov d src;
      release_tmp g src;
      d
  | DFixed r ->
      if r <> src then (
        Writer.emit_op_reg_reg g.writer Instruction.Mov r src;
        release_tmp g src);
      r

(* {1 Binding Access Helpers} *)

(** Get the register for a binding that lives in a fixed register. *)
let binding_register (binding : Scope.binding) =
  match binding.vm_location with
  | Some (VArgument i) -> Some (Instruction.encode_argument i)
  | Some (VLocalRegister i) -> Some (Instruction.encode_local i)
  | _ -> None

(** Compute the best expression destination for storing to a binding. *)
let expr_dest_for_binding (binding : Scope.binding) =
  match binding_register binding with Some reg -> DFixed reg | None -> DAny

(* gen_load_binding removed — use gen_load_identifier / gen_store_identifier
   which take the name directly *)

(** Emit a load from an identifier. *)
let gen_load_identifier g dest name loc =
  let scope_id =
    match g.scope_stack with
    | Some { scope_node_id; _ } -> scope_node_id
    | None -> Scope.root_id g.scope_tree
  in
  let resolved = Scope.resolve_use g.scope_tree scope_id name loc in
  match resolved with
  | Scope.Resolved { binding; _ } -> (
      if binding.needs_tdz_check then (
        (* For TDZ bindings, load into a temp, check TDZ, then move to dest.
           For fixed-location sources (args/locals), we load to a new temp first.
           For scope/module loads that already target dest, skip mov_to_dest. *)
        match binding.vm_location with
        | Some (VArgument i) ->
            let r = alloc_tmp g in
            Writer.emit_op_reg_reg g.writer Instruction.Mov r
              (Instruction.encode_argument i);
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_op_reg_const g.writer Instruction.CheckTdz r name_ci;
            release_tmp g r;
            mov_to_dest g dest (Instruction.encode_argument i)
        | Some (VLocalRegister i) ->
            let r = Instruction.encode_local i in
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_op_reg_const g.writer Instruction.CheckTdz r name_ci;
            mov_to_dest g dest r
        | Some (VScope { scope_id = sid; index }) ->
            let d = alloc_dest g dest in
            let depth = find_scope_depth g sid in
            Writer.emit_op_reg_uint_uint g.writer Instruction.LoadFromScope d
              index depth;
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_op_reg_const g.writer Instruction.CheckTdz d name_ci;
            d
        | Some (VModuleScope { scope_id = sid; index }) ->
            let d = alloc_dest g dest in
            let depth = find_scope_depth g sid in
            Writer.emit_op_reg_uint_uint g.writer Instruction.LoadFromModule d
              index depth;
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_op_reg_const g.writer Instruction.CheckTdz d name_ci;
            d
        | _ ->
            let d = alloc_dest g dest in
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_op_reg_const g.writer Instruction.CheckTdz d name_ci;
            d)
      else
        match binding.vm_location with
        | Some (VArgument i) ->
            mov_to_dest g dest (Instruction.encode_argument i)
        | Some (VLocalRegister i) ->
            mov_to_dest g dest (Instruction.encode_local i)
        | Some VGlobal ->
            let d = alloc_dest g dest in
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_op_reg_const g.writer Instruction.LoadGlobal d name_ci;
            d
        | Some (VScope { scope_id = sid; index }) ->
            let d = alloc_dest g dest in
            let depth = find_scope_depth g sid in
            Writer.emit_op_reg_uint_uint g.writer Instruction.LoadFromScope d
              index depth;
            d
        | Some (VModuleScope { scope_id = sid; index }) ->
            let d = alloc_dest g dest in
            let depth = find_scope_depth g sid in
            Writer.emit_op_reg_uint_uint g.writer Instruction.LoadFromModule d
              index depth;
            d
        | Some VEvalVar | Some VWithVar ->
            let d = alloc_dest g dest in
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_op_reg_const g.writer
              Instruction.LoadDynamicOrUnresolved d name_ci;
            d
        | None ->
            failwith
              (Printf.sprintf "Generator: binding '%s' has no vm_location" name)
      )
  | Scope.UnresolvedGlobal ->
      let d = alloc_dest g dest in
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.LoadGlobalOrUnresolved d
        name_ci;
      d
  | Scope.UnresolvedDynamic ->
      let d = alloc_dest g dest in
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.LoadDynamicOrUnresolved d
        name_ci;
      d

(** Emit a store to an identifier. *)
let gen_store_identifier g name value_reg loc =
  let scope_id =
    match g.scope_stack with
    | Some { scope_node_id; _ } -> scope_node_id
    | None -> Scope.root_id g.scope_tree
  in
  let resolved = Scope.resolve_use g.scope_tree scope_id name loc in
  match resolved with
  | Scope.Resolved { binding; _ } -> (
      match binding.vm_location with
      | Some (VArgument i) ->
          let reg = Instruction.encode_argument i in
          if reg <> value_reg then
            Writer.emit_op_reg_reg g.writer Instruction.Mov reg value_reg
      | Some (VLocalRegister i) ->
          let reg = Instruction.encode_local i in
          if reg <> value_reg then
            Writer.emit_op_reg_reg g.writer Instruction.Mov reg value_reg
      | Some VGlobal ->
          let name_ci =
            Constant_table.Builder.add_string g.constant_table name
          in
          Writer.emit_op_reg_const g.writer Instruction.StoreGlobal value_reg
            name_ci
      | Some (VScope { scope_id = sid; index }) ->
          let depth = find_scope_depth g sid in
          Writer.emit_op_reg_uint_uint g.writer Instruction.StoreToScope
            value_reg index depth
      | Some (VModuleScope { scope_id = sid; index }) ->
          let depth = find_scope_depth g sid in
          Writer.emit_op_reg_uint_uint g.writer Instruction.StoreToModule
            value_reg index depth
      | Some VEvalVar | Some VWithVar ->
          let name_ci =
            Constant_table.Builder.add_string g.constant_table name
          in
          Writer.emit_op_reg_const g.writer Instruction.StoreDynamic value_reg
            name_ci
      | None ->
          failwith
            (Printf.sprintf "Generator: binding '%s' has no vm_location" name))
  | Scope.UnresolvedGlobal ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.StoreGlobal value_reg
        name_ci
  | Scope.UnresolvedDynamic ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.StoreDynamic value_reg
        name_ci

(* {1 Scope Emission} *)

let gen_push_scope g scope_node_id =
  let node = Scope.get_node g.scope_tree scope_node_id in
  match node.vm_scope with
  | None ->
      (* No VM scope needed; just push the compile-time stack *)
      push_scope_stack g scope_node_id
  | Some _vm_scope_id ->
      (* Emit PushLexicalScope or PushFunctionScope *)
      let names =
        let bindings_list = Scope.Bindings.to_list node.bindings in
        Array.of_list (List.map (fun (name, _) -> name) bindings_list)
      in
      let ci = Constant_table.Builder.add_scope_names g.constant_table names in
      let opcode =
        match node.kind with
        | Scope.Function _ | Scope.FunctionBody -> Instruction.PushFunctionScope
        | _ -> Instruction.PushLexicalScope
      in
      Writer.emit_op_const g.writer opcode ci;
      push_scope_stack g scope_node_id

let gen_pop_scope g =
  let scope_node_id =
    match g.scope_stack with
    | Some { scope_node_id; _ } -> scope_node_id
    | None -> failwith "Generator.gen_pop_scope: empty scope stack"
  in
  let node = Scope.get_node g.scope_tree scope_node_id in
  (match node.vm_scope with
  | Some _ -> Writer.emit_op g.writer Instruction.PopScope
  | None -> ());
  pop_scope_stack g

(* {1 Expression Generation} *)

let rec gen_expression g expr dest =
  let open Js_ast in
  match expr with
  | Identifier { loc; name } ->
      Writer.record_source_position g.writer loc;
      gen_load_identifier g dest name loc
  | Literal lit -> gen_literal g lit dest
  | ThisExpression { loc } ->
      Writer.record_source_position g.writer loc;
      mov_to_dest g dest Instruction.this_register
  | UnaryExpression { loc; operator; argument } ->
      Writer.record_source_position g.writer loc;
      gen_unary_expression g dest operator argument
  | BinaryExpression { loc; operator; left; right } ->
      Writer.record_source_position g.writer loc;
      gen_binary_expression g dest operator left right
  | LogicalExpression { loc; operator; left; right } ->
      Writer.record_source_position g.writer loc;
      gen_logical_expression g dest operator left right
  | AssignmentExpression { loc; operator; left; right } ->
      Writer.record_source_position g.writer loc;
      gen_assignment_expression g dest operator left right loc
  | UpdateExpression { loc; operator; argument; prefix } ->
      Writer.record_source_position g.writer loc;
      gen_update_expression g dest operator argument prefix loc
  | ConditionalExpression { loc; test; consequent; alternate } ->
      Writer.record_source_position g.writer loc;
      gen_conditional_expression g dest test consequent alternate
  | CallExpression { loc; callee; arguments } ->
      Writer.record_source_position g.writer loc;
      gen_call_expression g dest callee arguments loc
  | NewExpression { loc; callee; arguments } ->
      Writer.record_source_position g.writer loc;
      gen_new_expression g dest callee arguments
  | MemberExpression memb ->
      Writer.record_source_position g.writer memb.loc;
      gen_member_expression g dest memb
  | ArrayExpression { loc; elements } ->
      Writer.record_source_position g.writer loc;
      gen_array_expression g dest elements
  | ObjectExpression { loc; properties } ->
      Writer.record_source_position g.writer loc;
      gen_object_expression g dest properties
  | FunctionExpression { loc; id; func } ->
      Writer.record_source_position g.writer loc;
      gen_function_expression g dest id func
  | ArrowFunction { loc; func } ->
      Writer.record_source_position g.writer loc;
      gen_arrow_function g dest func
  | ClassExpression { loc; id; class_ } ->
      Writer.record_source_position g.writer loc;
      gen_class_expression g dest id class_
  | SequenceExpression { loc = _; expressions } ->
      gen_sequence_expression g dest expressions
  | TemplateLiteral tl ->
      Writer.record_source_position g.writer tl.loc;
      gen_template_literal g dest tl
  | TaggedTemplate { loc; tag; quasi } ->
      Writer.record_source_position g.writer loc;
      gen_tagged_template g dest tag quasi
  | YieldExpression { loc; argument; delegate = _ } ->
      Writer.record_source_position g.writer loc;
      gen_yield_expression g dest argument
  | AwaitExpression { loc; argument } ->
      Writer.record_source_position g.writer loc;
      gen_await_expression g dest argument
  | OptionalExpression { loc; expression = chain } ->
      Writer.record_source_position g.writer loc;
      gen_optional_expression g dest chain
  | MetaProperty { loc; meta; property } ->
      Writer.record_source_position g.writer loc;
      gen_meta_property g dest meta property
  | ImportExpression { loc; source } ->
      Writer.record_source_position g.writer loc;
      gen_import_expression g dest source

(* {2 Literals} *)

and gen_literal g lit dest =
  let open Js_ast in
  match lit with
  | LNull { loc } ->
      Writer.record_source_position g.writer loc;
      let d = alloc_dest g dest in
      Writer.emit_op_reg g.writer Instruction.LoadNull d;
      d
  | LBoolean { loc; value } ->
      Writer.record_source_position g.writer loc;
      let d = alloc_dest g dest in
      Writer.emit_op_reg g.writer
        (if value then Instruction.LoadTrue else Instruction.LoadFalse)
        d;
      d
  | LNumber { loc; value; _ } ->
      Writer.record_source_position g.writer loc;
      let d = alloc_dest g dest in
      let i = Float.to_int value in
      (if Float.equal (Float.of_int i) value && i >= -128 && i <= 127 then
         Writer.emit_op_reg_imm g.writer Instruction.LoadImmediate d i
       else
         let ci = Constant_table.Builder.add_number g.constant_table value in
         Writer.emit_op_reg_const g.writer Instruction.LoadConstant d ci);
      d
  | LString { loc; value } ->
      Writer.record_source_position g.writer loc;
      let d = alloc_dest g dest in
      let ci = Constant_table.Builder.add_string g.constant_table value in
      Writer.emit_op_reg_const g.writer Instruction.LoadConstant d ci;
      d
  | LBigInt { loc; raw } ->
      Writer.record_source_position g.writer loc;
      let d = alloc_dest g dest in
      let ci = Constant_table.Builder.add_string g.constant_table raw in
      Writer.emit_op_reg_const g.writer Instruction.LoadConstant d ci;
      d
  | LRegExp { loc; pattern; flags } ->
      Writer.record_source_position g.writer loc;
      let d = alloc_dest g dest in
      let ci =
        Constant_table.Builder.add_regex g.constant_table ~pattern ~flags
      in
      Writer.emit_op_reg_const g.writer Instruction.NewRegExp d ci;
      d

(* {2 Unary Expressions} *)

and gen_unary_expression g dest operator argument =
  let open Js_ast in
  match operator with
  | UVoid ->
      let r = gen_expression g argument DAny in
      release_tmp g r;
      let d = alloc_dest g dest in
      Writer.emit_op_reg g.writer Instruction.LoadUndefined d;
      d
  | UTypeof ->
      let r = gen_expression g argument DAny in
      release_tmp g r;
      let d = alloc_dest g dest in
      Writer.emit_op_reg_reg g.writer Instruction.TypeOf d r;
      d
  | UNot ->
      let r = gen_expression g argument DAny in
      release_tmp g r;
      let d = alloc_dest g dest in
      Writer.emit_op_reg_reg g.writer Instruction.LogNot d r;
      d
  | UBitNot ->
      let r = gen_expression g argument DAny in
      release_tmp g r;
      let d = alloc_dest g dest in
      Writer.emit_op_reg_reg g.writer Instruction.BitNot d r;
      d
  | UMinus ->
      let r = gen_expression g argument DAny in
      release_tmp g r;
      let d = alloc_dest g dest in
      Writer.emit_op_reg_reg g.writer Instruction.Neg d r;
      d
  | UPlus ->
      let r = gen_expression g argument DAny in
      release_tmp g r;
      let d = alloc_dest g dest in
      Writer.emit_op_reg_reg g.writer Instruction.ToNumber d r;
      d
  | UDelete -> gen_delete_expression g dest argument

and gen_delete_expression g dest argument =
  let open Js_ast in
  match argument with
  | MemberExpression { loc = _; object_; property } -> (
      let obj = gen_expression g object_ DAny in
      match property with
      | PropertyIdentifier { name; _ } | PropertyPrivateName { name; _ } ->
          let key = alloc_tmp g in
          let ci = Constant_table.Builder.add_string g.constant_table name in
          Writer.emit_op_reg_const g.writer Instruction.LoadConstant key ci;
          release_tmp g key;
          release_tmp g obj;
          let d = alloc_dest g dest in
          Writer.emit_op_reg_reg_reg g.writer Instruction.DeleteProperty d obj
            key;
          d
      | PropertyExpression expr ->
          let key = gen_expression g expr DAny in
          release_tmp g key;
          release_tmp g obj;
          let d = alloc_dest g dest in
          Writer.emit_op_reg_reg_reg g.writer Instruction.DeleteProperty d obj
            key;
          d)
  | Identifier { loc; name } ->
      Writer.record_source_position g.writer loc;
      let d = alloc_dest g dest in
      let ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.DeleteBinding d ci;
      d
  | _ ->
      (* delete on non-reference: evaluate for side effects, return true *)
      let r = gen_expression g argument DAny in
      release_tmp g r;
      let d = alloc_dest g dest in
      Writer.emit_op_reg g.writer Instruction.LoadTrue d;
      d

(* {2 Binary Expressions} *)

and gen_binary_expression g dest operator left right =
  let open Js_ast in
  let l = gen_expression g left DAny in
  let r = gen_expression g right DAny in
  (* Release operands before allocating dest (LIFO order) *)
  release_tmp g r;
  release_tmp g l;
  let d = alloc_dest g dest in
  let opcode =
    match operator with
    | BAdd -> Instruction.Add
    | BSub -> Instruction.Sub
    | BMul -> Instruction.Mul
    | BDiv -> Instruction.Div
    | BRem -> Instruction.Rem
    | BExp -> Instruction.Exp
    | BEq -> Instruction.LooseEqual
    | BNeq -> Instruction.LooseNotEqual
    | BStrictEq -> Instruction.StrictEqual
    | BStrictNeq -> Instruction.StrictNotEqual
    | BLt -> Instruction.LessThan
    | BLte -> Instruction.LessThanOrEqual
    | BGt -> Instruction.GreaterThan
    | BGte -> Instruction.GreaterThanOrEqual
    | BLShift -> Instruction.ShiftLeft
    | BRShift -> Instruction.ShiftRightArithmetic
    | BURShift -> Instruction.ShiftRightLogical
    | BBitAnd -> Instruction.BitAnd
    | BBitOr -> Instruction.BitOr
    | BBitXor -> Instruction.BitXor
    | BIn -> Instruction.In
    | BInstanceOf -> Instruction.InstanceOf
  in
  Writer.emit_op_reg_reg_reg g.writer opcode d l r;
  d

(* {2 Logical Expressions} *)

and gen_logical_expression g dest operator left right =
  let open Js_ast in
  let join_label = Writer.new_label g.writer in
  (* Allocate a result register. Both short-circuit and fall-through paths
     write to this same register. *)
  let d = alloc_dest g dest in
  let left_result = gen_expression g left (DFixed d) in
  ignore left_result;
  (* Short-circuit: jump to join if condition met (result already in d) *)
  (match operator with
  | LAnd -> Writer.emit_jump_to_boolean_false g.writer d join_label
  | LOr -> Writer.emit_jump_to_boolean_true g.writer d join_label
  | LNullishCoalesce -> Writer.emit_jump_not_nullish g.writer d join_label);
  (* Fall-through: evaluate right side into d *)
  let right_result = gen_expression g right (DFixed d) in
  ignore right_result;
  Writer.bind_label g.writer join_label;
  d

(* {2 Assignment Expressions} *)

and gen_assignment_expression g dest operator left right loc =
  let open Js_ast in
  match (operator, left) with
  | AAssign, IdentifierPattern { name; loc = id_loc } ->
      let r = gen_expression g right DAny in
      gen_store_identifier g name r id_loc;
      mov_to_dest g dest r
  | AAssign, MemberPattern memb -> gen_member_assignment g dest memb right
  | AAssign, _ ->
      (* Destructuring assignment *)
      let r = gen_expression g right DAny in
      gen_store_to_pattern g left r loc;
      mov_to_dest g dest r
  | _, IdentifierPattern { name; loc = id_loc } ->
      gen_compound_assignment g dest operator name id_loc right loc
  | _, MemberPattern memb ->
      gen_compound_member_assignment g dest operator memb right
  | _ -> failwith "Generator: unsupported compound assignment target"

and gen_compound_assignment g dest operator name id_loc right _loc =
  let open Js_ast in
  let old_val = gen_load_identifier g DAny name id_loc in
  (* For logical assignments, short-circuit *)
  match operator with
  | ALogicalAndAssign | ALogicalOrAssign | ANullishCoalesceAssign ->
      let join_label = Writer.new_label g.writer in
      (match operator with
      | ALogicalAndAssign ->
          Writer.emit_jump_to_boolean_false g.writer old_val join_label
      | ALogicalOrAssign ->
          Writer.emit_jump_to_boolean_true g.writer old_val join_label
      | ANullishCoalesceAssign ->
          Writer.emit_jump_not_nullish g.writer old_val join_label
      | _ -> ());
      release_tmp g old_val;
      let rhs = gen_expression g right DAny in
      gen_store_identifier g name rhs id_loc;
      let result = mov_to_dest g dest rhs in
      Writer.bind_label g.writer join_label;
      result
  | _ ->
      let rhs = gen_expression g right DAny in
      release_tmp g rhs;
      release_tmp g old_val;
      let d = alloc_dest g dest in
      let op =
        match operator with
        | AAddAssign -> Instruction.Add
        | ASubAssign -> Instruction.Sub
        | AMulAssign -> Instruction.Mul
        | ADivAssign -> Instruction.Div
        | ARemAssign -> Instruction.Rem
        | AExpAssign -> Instruction.Exp
        | ALShiftAssign -> Instruction.ShiftLeft
        | ARShiftAssign -> Instruction.ShiftRightArithmetic
        | AURShiftAssign -> Instruction.ShiftRightLogical
        | ABitAndAssign -> Instruction.BitAnd
        | ABitOrAssign -> Instruction.BitOr
        | ABitXorAssign -> Instruction.BitXor
        | _ -> failwith "unreachable"
      in
      Writer.emit_op_reg_reg_reg g.writer op d old_val rhs;
      gen_store_identifier g name d id_loc;
      d

and gen_member_assignment g dest memb right =
  let open Js_ast in
  let obj = gen_expression g memb.object_ DAny in
  let value = gen_expression g right DAny in
  (* Emit the property store *)
  (match memb.property with
  | PropertyIdentifier { name; _ } ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_raw g.writer Instruction.SetNamedProperty
        [| obj; name_ci; value |]
  | PropertyPrivateName { name; _ } ->
      let key = alloc_tmp g in
      let ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.LoadConstant key ci;
      Writer.emit_op_reg_reg_reg g.writer Instruction.SetPrivateProperty obj key
        value;
      release_tmp g key
  | PropertyExpression expr ->
      let key = gen_expression g expr DAny in
      Writer.emit_op_reg_reg_reg g.writer Instruction.SetProperty obj key value;
      release_tmp g key);
  (* Release obj, then handle dest. The assignment result is the value. *)
  release_tmp g value;
  release_tmp g obj;
  let d = alloc_dest g dest in
  if d <> value then Writer.emit_op_reg_reg g.writer Instruction.Mov d value;
  d

and gen_compound_member_assignment g dest operator memb right =
  let open Js_ast in
  let obj = gen_expression g memb.object_ DAny in
  let old_val = alloc_tmp g in
  (match memb.property with
  | PropertyIdentifier { name; _ } ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_raw g.writer Instruction.GetNamedProperty
        [| old_val; obj; name_ci |]
  | _ -> failwith "TODO: compound member assignment with computed key");
  let rhs = gen_expression g right DAny in
  release_tmp g rhs;
  release_tmp g old_val;
  release_tmp g obj;
  let d = alloc_dest g dest in
  let op =
    match operator with
    | AAddAssign -> Instruction.Add
    | ASubAssign -> Instruction.Sub
    | AMulAssign -> Instruction.Mul
    | ADivAssign -> Instruction.Div
    | ARemAssign -> Instruction.Rem
    | AExpAssign -> Instruction.Exp
    | ALShiftAssign -> Instruction.ShiftLeft
    | ARShiftAssign -> Instruction.ShiftRightArithmetic
    | AURShiftAssign -> Instruction.ShiftRightLogical
    | ABitAndAssign -> Instruction.BitAnd
    | ABitOrAssign -> Instruction.BitOr
    | ABitXorAssign -> Instruction.BitXor
    | _ -> failwith "Generator: unsupported compound member assignment"
  in
  Writer.emit_op_reg_reg_reg g.writer op d old_val rhs;
  (match memb.property with
  | PropertyIdentifier { name; _ } ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_raw g.writer Instruction.SetNamedProperty
        [| obj; name_ci; d |]
  | _ -> ());
  d

(* {2 Update Expressions} *)

and gen_update_expression g dest operator argument prefix loc =
  let open Js_ast in
  match argument with
  | Identifier { loc = id_loc; name } ->
      let old_val = gen_load_identifier g DAny name id_loc in
      if prefix then (
        let op =
          match operator with
          | UIncrement -> Instruction.Inc
          | UDecrement -> Instruction.Dec
        in
        Writer.emit_op_reg g.writer op old_val;
        gen_store_identifier g name old_val id_loc;
        mov_to_dest g dest old_val)
      else
        (* Postfix: save old value, update, store new, return old *)
        let saved =
          match dest with DAny -> old_val | _ -> alloc_dest g dest
        in
        if saved <> old_val then
          Writer.emit_op_reg_reg g.writer Instruction.Mov saved old_val;
        let tmp = if saved = old_val then alloc_tmp g else old_val in
        Writer.emit_op_reg_reg g.writer Instruction.Mov tmp old_val;
        let op =
          match operator with
          | UIncrement -> Instruction.Inc
          | UDecrement -> Instruction.Dec
        in
        Writer.emit_op_reg g.writer op tmp;
        gen_store_identifier g name tmp id_loc;
        if tmp <> old_val then release_tmp g tmp;
        saved
  | _ ->
      ignore loc;
      failwith "TODO: gen_update_expression for member expressions"

(* {2 Conditional Expressions} *)

and gen_conditional_expression g dest test consequent alternate =
  let d = alloc_dest g dest in
  let test_reg = gen_expression g test DAny in
  let else_label = Writer.new_label g.writer in
  let join_label = Writer.new_label g.writer in
  Writer.emit_jump_to_boolean_false g.writer test_reg else_label;
  release_tmp g test_reg;
  (* Consequent *)
  let c = gen_expression g consequent DAny in
  Writer.emit_op_reg_reg g.writer Instruction.Mov d c;
  release_tmp g c;
  Writer.emit_jump g.writer join_label;
  (* Alternate *)
  Writer.bind_label g.writer else_label;
  let a = gen_expression g alternate DAny in
  Writer.emit_op_reg_reg g.writer Instruction.Mov d a;
  release_tmp g a;
  Writer.bind_label g.writer join_label;
  d

(* {2 Call Expressions} *)

and gen_call_expression g dest callee arguments _loc =
  let has_spread =
    List.exists
      (fun a -> match a with Js_ast.ArgSpread _ -> true | _ -> false)
      arguments
  in
  if has_spread then gen_call_varargs g dest callee arguments
  else gen_call_stack g dest callee arguments

and gen_call_stack g dest callee arguments =
  let open Js_ast in
  let argc = List.length arguments in
  (* Evaluate callee and receiver *)
  let callee_reg, receiver_reg =
    match callee with
    | MemberExpression memb ->
        let obj = gen_expression g memb.object_ DAny in
        let func = alloc_tmp g in
        (match memb.property with
        | PropertyIdentifier { name; _ } ->
            let name_ci =
              Constant_table.Builder.add_string g.constant_table name
            in
            Writer.emit_raw g.writer Instruction.GetNamedProperty
              [| func; obj; name_ci |]
        | PropertyExpression expr ->
            let key = gen_expression g expr DAny in
            Writer.emit_op_reg_reg_reg g.writer Instruction.GetProperty func obj
              key;
            release_tmp g key
        | PropertyPrivateName { name; _ } ->
            let key = alloc_tmp g in
            let ci = Constant_table.Builder.add_string g.constant_table name in
            Writer.emit_op_reg_const g.writer Instruction.LoadConstant key ci;
            Writer.emit_op_reg_reg_reg g.writer Instruction.GetPrivateProperty
              func obj key;
            release_tmp g key);
        (func, Some obj)
    | _ ->
        let func = gen_expression g callee DAny in
        (func, None)
  in
  (* Evaluate arguments into consecutive registers *)
  let argv =
    if argc = 1 then
      match arguments with
      | [ ArgExpression expr ] -> gen_expression g expr DAny
      | _ -> failwith "unreachable: spread in stack call"
    else if argc > 0 then (
      let first = alloc_tmp_n g argc in
      List.iteri
        (fun i arg ->
          let r =
            match arg with
            | ArgExpression expr ->
                gen_expression g expr
                  (DFixed (Instruction.consecutive_local first i))
            | ArgSpread _ -> failwith "unreachable: spread in stack call"
          in
          ignore r)
        arguments;
      first)
    else 0
  in
  (* Release in reverse allocation order before allocating dest:
     argv was allocated last, then callee_reg, then receiver_reg *)
  if argc = 1 then release_tmp g argv
  else if argc > 0 then
    for i = argc - 1 downto 0 do
      release_tmp g (Instruction.consecutive_local argv i)
    done;
  release_tmp g callee_reg;
  (match receiver_reg with Some r -> release_tmp g r | None -> ());
  let d = alloc_dest g dest in
  (match receiver_reg with
  | Some recv ->
      Writer.emit_raw g.writer Instruction.CallWithReceiver
        [| d; callee_reg; recv; argv; argc |]
  | None ->
      Writer.emit_raw g.writer Instruction.Call [| d; callee_reg; argv; argc |]);
  d

and gen_call_varargs g dest callee arguments =
  let open Js_ast in
  let callee_reg = gen_expression g callee DNewTemporary in
  (* For varargs, build an array of args *)
  let args_array = alloc_tmp g in
  Writer.emit_op_reg g.writer Instruction.NewArray args_array;
  List.iteri
    (fun i arg ->
      match arg with
      | ArgExpression expr ->
          let r = gen_expression g expr DAny in
          let idx = alloc_tmp g in
          Writer.emit_op_reg_imm g.writer Instruction.LoadImmediate idx i;
          Writer.emit_op_reg_reg_reg g.writer Instruction.SetArrayProperty
            args_array idx r;
          release_tmp g idx;
          release_tmp g r
      | ArgSpread { argument; _ } ->
          let r = gen_expression g argument DAny in
          (* TODO: proper spread into varargs array *)
          ignore r;
          release_tmp g r)
    arguments;
  let recv = alloc_tmp g in
  Writer.emit_op_reg g.writer Instruction.LoadUndefined recv;
  release_tmp g recv;
  release_tmp g args_array;
  release_tmp g callee_reg;
  let d = alloc_dest g dest in
  Writer.emit_raw g.writer Instruction.CallVarargs
    [| d; callee_reg; recv; args_array |];
  d

(* {2 New Expressions} *)

and gen_new_expression g dest callee arguments =
  let open Js_ast in
  let callee_reg = gen_expression g callee DNewTemporary in
  let argc = List.length arguments in
  let argv =
    if argc > 0 then (
      let first = alloc_tmp_n g argc in
      List.iteri
        (fun i arg ->
          let r =
            match arg with
            | ArgExpression expr ->
                gen_expression g expr
                  (DFixed (Instruction.consecutive_local first i))
            | ArgSpread _ -> failwith "TODO: spread in new expression"
          in
          ignore r)
        arguments;
      first)
    else 0
  in
  if argc > 0 then
    for i = argc - 1 downto 0 do
      release_tmp g (Instruction.consecutive_local argv i)
    done;
  release_tmp g callee_reg;
  let d = alloc_dest g dest in
  (* new.target = callee for standard new *)
  Writer.emit_raw g.writer Instruction.Construct
    [| d; callee_reg; callee_reg; argv; argc |];
  d

(* {2 Member Expressions} *)

and gen_member_expression g dest memb =
  let open Js_ast in
  let obj = gen_expression g memb.object_ DAny in
  match memb.property with
  | PropertyIdentifier { name; _ } ->
      release_tmp g obj;
      let d = alloc_dest g dest in
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_raw g.writer Instruction.GetNamedProperty
        [| d; obj; name_ci |];
      d
  | PropertyExpression expr ->
      let key = gen_expression g expr DAny in
      release_tmp g key;
      release_tmp g obj;
      let d = alloc_dest g dest in
      Writer.emit_op_reg_reg_reg g.writer Instruction.GetProperty d obj key;
      d
  | PropertyPrivateName { name; _ } ->
      let key = alloc_tmp g in
      let ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.LoadConstant key ci;
      release_tmp g key;
      release_tmp g obj;
      let d = alloc_dest g dest in
      Writer.emit_op_reg_reg_reg g.writer Instruction.GetPrivateProperty d obj
        key;
      d

(* {2 Array Expressions} *)

and gen_array_expression g dest elements =
  let open Js_ast in
  let d = alloc_dest g dest in
  Writer.emit_op_reg g.writer Instruction.NewArray d;
  let idx = ref 0 in
  List.iter
    (fun elem ->
      match elem with
      | ArrayHole -> incr idx
      | ArrayElement expr ->
          let r = gen_expression g expr DAny in
          let idx_reg = alloc_tmp g in
          Writer.emit_op_reg_imm g.writer Instruction.LoadImmediate idx_reg !idx;
          Writer.emit_op_reg_reg_reg g.writer Instruction.SetArrayProperty d
            idx_reg r;
          release_tmp g idx_reg;
          release_tmp g r;
          incr idx
      | ArraySpread { argument; _ } ->
          let r = gen_expression g argument DAny in
          (* TODO: implement spread via iterator protocol *)
          ignore r;
          release_tmp g r)
    elements;
  d

(* {2 Object Expressions} *)

and gen_object_expression g dest properties =
  let open Js_ast in
  let d = alloc_dest g dest in
  Writer.emit_op_reg g.writer Instruction.NewObject d;
  List.iter
    (fun prop ->
      match prop with
      | InitProperty { key; value; _ } ->
          gen_define_object_property g d key value
      | MethodProperty { key; value = func; kind; _ } ->
          gen_define_object_method g d key func kind
      | SpreadProperty { argument; _ } ->
          let src = gen_expression g argument DAny in
          let zero = alloc_tmp g in
          Writer.emit_op_reg_imm g.writer Instruction.LoadImmediate zero 0;
          Writer.emit_raw g.writer Instruction.CopyDataProperties
            [| d; src; zero; 0 |];
          release_tmp g zero;
          release_tmp g src)
    properties;
  d

and gen_define_object_property g obj_reg key value =
  let open Js_ast in
  let v = gen_expression g value DAny in
  (match key with
  | PKIdentifier { name; _ } | PKStringLiteral { value = name; _ } ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_raw g.writer Instruction.DefineNamedProperty
        [| obj_reg; name_ci; v |]
  | PKComputed expr ->
      let k = gen_expression g expr DAny in
      Writer.emit_raw g.writer Instruction.DefineProperty [| obj_reg; k; v; 0 |];
      release_tmp g k
  | PKNumberLiteral { value = n; _ } ->
      let k = alloc_tmp g in
      let ci = Constant_table.Builder.add_number g.constant_table n in
      Writer.emit_op_reg_const g.writer Instruction.LoadConstant k ci;
      Writer.emit_raw g.writer Instruction.DefineProperty [| obj_reg; k; v; 0 |];
      release_tmp g k
  | PKBigIntLiteral { raw; _ } ->
      let k = alloc_tmp g in
      let ci = Constant_table.Builder.add_string g.constant_table raw in
      Writer.emit_op_reg_const g.writer Instruction.LoadConstant k ci;
      Writer.emit_raw g.writer Instruction.DefineProperty [| obj_reg; k; v; 0 |];
      release_tmp g k
  | PKPrivateName _ -> failwith "TODO: private names in object literals");
  release_tmp g v

and gen_define_object_method g obj_reg key func kind =
  let open Js_ast in
  let func_id = next_gen_func_id () in
  let func_scope_id =
    match Scope.find_function_scope g.scope_tree func_id with
    | Some sid -> sid
    | None -> (
        match g.scope_stack with
        | Some { scope_node_id; _ } -> scope_node_id
        | None -> Scope.root_id g.scope_tree)
  in
  (* Enqueue function for later compilation *)
  let const_slot = Constant_table.Builder.reserve g.constant_table in
  let closure_reg = alloc_tmp g in
  let opcode =
    if func.is_async && func.is_generator then Instruction.NewAsyncGenerator
    else if func.is_async then Instruction.NewAsyncClosure
    else if func.is_generator then Instruction.NewGenerator
    else Instruction.NewClosure
  in
  Writer.emit_op_reg_const g.writer opcode closure_reg const_slot;
  let flags =
    match kind with
    | PMGet -> Instruction.DefinePropertyFlags.getter
    | PMSet -> Instruction.DefinePropertyFlags.setter
    | PMMethod -> 0
  in
  (match key with
  | PKIdentifier { name; _ } | PKStringLiteral { value = name; _ } ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_raw g.writer Instruction.DefineNamedProperty
        [| obj_reg; name_ci; closure_reg |]
  | PKComputed expr ->
      let k = gen_expression g expr DAny in
      Writer.emit_raw g.writer Instruction.DefineProperty
        [| obj_reg; k; closure_reg; flags |];
      release_tmp g k
  | _ -> failwith "TODO: method with numeric/bigint key");
  release_tmp g closure_reg;
  let name =
    match key with
    | PKIdentifier { name; _ } | PKStringLiteral { value = name; _ } ->
        Some name
    | _ -> None
  in
  Queue.push
    {
      scope_node_id = func_scope_id;
      func;
      name;
      is_declaration = false;
      is_arrow = false;
      is_method = true;
      is_constructor = false;
      is_class_constructor = false;
      is_derived_constructor = false;
      constant_slot = const_slot;
    }
    g.pending_functions

(* {2 Function and Arrow Expressions} *)

and gen_function_expression g dest id func =
  let func_id = next_gen_func_id () in
  let func_scope_id =
    match Scope.find_function_scope g.scope_tree func_id with
    | Some sid -> sid
    | None -> (
        match g.scope_stack with
        | Some { scope_node_id; _ } -> scope_node_id
        | None -> Scope.root_id g.scope_tree)
  in
  let const_slot = Constant_table.Builder.reserve g.constant_table in
  let d = alloc_dest g dest in
  let opcode =
    if func.Js_ast.is_async && func.is_generator then
      Instruction.NewAsyncGenerator
    else if func.is_async then Instruction.NewAsyncClosure
    else if func.is_generator then Instruction.NewGenerator
    else Instruction.NewClosure
  in
  Writer.emit_op_reg_const g.writer opcode d const_slot;
  let name = Option.map (fun (id : Js_ast.identifier) -> id.name) id in
  Queue.push
    {
      scope_node_id = func_scope_id;
      func;
      name;
      is_declaration = false;
      is_arrow = false;
      is_method = false;
      (* Perf-focused choice: treat function expressions as non-constructors.
         This avoids per-closure prototype object allocation in NewClosure,
         which is very costly in closure-heavy code. *)
      is_constructor = false;
      is_class_constructor = false;
      is_derived_constructor = false;
      constant_slot = const_slot;
    }
    g.pending_functions;
  d

and gen_arrow_function g dest func =
  let func_id = next_gen_func_id () in
  let func_scope_id =
    match Scope.find_function_scope g.scope_tree func_id with
    | Some sid -> sid
    | None -> (
        match g.scope_stack with
        | Some { scope_node_id; _ } -> scope_node_id
        | None -> Scope.root_id g.scope_tree)
  in
  let const_slot = Constant_table.Builder.reserve g.constant_table in
  let d = alloc_dest g dest in
  let opcode =
    if func.Js_ast.is_async then Instruction.NewAsyncClosure
    else Instruction.NewClosure
  in
  Writer.emit_op_reg_const g.writer opcode d const_slot;
  Queue.push
    {
      scope_node_id = func_scope_id;
      func;
      name = None;
      is_declaration = false;
      is_arrow = true;
      is_method = false;
      is_constructor = false;
      is_class_constructor = false;
      is_derived_constructor = false;
      constant_slot = const_slot;
    }
    g.pending_functions;
  d

(* {2 Class Expressions} *)

and gen_class_expression g dest _id _class_ =
  (* TODO: full class compilation *)
  let d = alloc_dest g dest in
  Writer.emit_op_reg g.writer Instruction.LoadUndefined d;
  d

(* {2 Sequence Expressions} *)

and gen_sequence_expression g dest expressions =
  let open Js_ast in
  match expressions with
  | [] -> failwith "Generator: empty sequence expression"
  | [ e ] -> gen_expression g e dest
  | _ ->
      let rec loop = function
        | [] -> failwith "unreachable"
        | [ last ] -> gen_expression g last dest
        | e :: rest ->
            let r = gen_expression g e DAny in
            release_tmp g r;
            loop rest
      in
      loop expressions

(* {2 Template Literals} *)

and gen_template_literal g dest tl =
  let open Js_ast in
  (* Simple case: no expressions -> just a string *)
  match tl.expressions with
  | [] -> (
      match tl.quasis with
      | [ { cooked = Some s; _ } ] ->
          let d = alloc_dest g dest in
          let ci = Constant_table.Builder.add_string g.constant_table s in
          Writer.emit_op_reg_const g.writer Instruction.LoadConstant d ci;
          d
      | _ ->
          let d = alloc_dest g dest in
          Writer.emit_op_reg g.writer Instruction.LoadUndefined d;
          d)
  | _ -> (
      (* Concatenate parts: quasi0 + expr0 + quasi1 + expr1 + ... *)
      let result = ref None in
      let add_part g r =
        match !result with
        | None -> result := Some r
        | Some acc ->
            release_tmp g r;
            release_tmp g acc;
            let tmp = alloc_tmp g in
            Writer.emit_op_reg_reg_reg g.writer Instruction.Add tmp acc r;
            result := Some tmp
      in
      let quasis = tl.quasis in
      let exprs = tl.expressions in
      List.iteri
        (fun i quasi ->
          (* Emit quasi string *)
          (match quasi.cooked with
          | Some s when s <> "" ->
              let r = alloc_tmp g in
              let ci = Constant_table.Builder.add_string g.constant_table s in
              Writer.emit_op_reg_const g.writer Instruction.LoadConstant r ci;
              add_part g r
          | _ -> ());
          (* Emit expression (if not the last quasi) *)
          if i < List.length exprs then (
            let expr = List.nth exprs i in
            let r = gen_expression g expr DAny in
            release_tmp g r;
            let str_r = alloc_tmp g in
            Writer.emit_op_reg_reg g.writer Instruction.ToString str_r r;
            add_part g str_r))
        quasis;
      match !result with
      | Some r -> mov_to_dest g dest r
      | None ->
          let d = alloc_dest g dest in
          let ci = Constant_table.Builder.add_string g.constant_table "" in
          Writer.emit_op_reg_const g.writer Instruction.LoadConstant d ci;
          d)

and gen_tagged_template g dest _tag _quasi =
  (* TODO: implement tagged templates *)
  let d = alloc_dest g dest in
  Writer.emit_op_reg g.writer Instruction.LoadUndefined d;
  d

(* {2 Yield/Await} *)

and gen_yield_expression g dest argument =
  let value_reg =
    match argument with
    | Some expr -> gen_expression g expr DAny
    | None ->
        let r = alloc_tmp g in
        Writer.emit_op_reg g.writer Instruction.LoadUndefined r;
        r
  in
  let gen_reg = alloc_tmp g in
  let send_reg = alloc_tmp g in
  release_tmp g send_reg;
  release_tmp g gen_reg;
  release_tmp g value_reg;
  let d = alloc_dest g dest in
  Writer.emit_raw g.writer Instruction.Yield
    [| d; gen_reg; value_reg; send_reg |];
  d

and gen_await_expression g dest argument =
  let value_reg = gen_expression g argument DAny in
  let promise_reg = alloc_tmp g in
  let resolve_reg = alloc_tmp g in
  release_tmp g resolve_reg;
  release_tmp g promise_reg;
  release_tmp g value_reg;
  let d = alloc_dest g dest in
  Writer.emit_raw g.writer Instruction.Await
    [| d; promise_reg; value_reg; resolve_reg |];
  d

(* {2 Optional Chaining} *)

and gen_optional_expression g dest chain =
  let open Js_ast in
  let join_label = Writer.new_label g.writer in
  let d = alloc_dest g dest in
  let r = gen_optional_chain g d chain join_label in
  if r <> d then Writer.emit_op_reg_reg g.writer Instruction.Mov d r;
  Writer.bind_label g.writer join_label;
  d

and gen_optional_chain g dest chain short_circuit_label =
  let open Js_ast in
  match chain with
  | OptionalMemberChain { object_; property; optional; _ } ->
      let obj = gen_expression g object_ DAny in
      if optional then (
        Writer.emit_jump_nullish g.writer obj short_circuit_label;
        Writer.emit_op_reg g.writer Instruction.LoadUndefined dest);
      (match property with
      | PropertyIdentifier { name; _ } ->
          let name_ci =
            Constant_table.Builder.add_string g.constant_table name
          in
          Writer.emit_raw g.writer Instruction.GetNamedProperty
            [| dest; obj; name_ci |]
      | PropertyExpression expr ->
          let key = gen_expression g expr DAny in
          Writer.emit_op_reg_reg_reg g.writer Instruction.GetProperty dest obj
            key;
          release_tmp g key
      | PropertyPrivateName { name; _ } ->
          let key = alloc_tmp g in
          let ci = Constant_table.Builder.add_string g.constant_table name in
          Writer.emit_op_reg_const g.writer Instruction.LoadConstant key ci;
          Writer.emit_op_reg_reg_reg g.writer Instruction.GetPrivateProperty
            dest obj key;
          release_tmp g key);
      release_tmp g obj;
      dest
  | OptionalCallChain { callee; arguments; optional; _ } ->
      let callee_reg = gen_expression g callee DNewTemporary in
      if optional then (
        Writer.emit_jump_nullish g.writer callee_reg short_circuit_label;
        Writer.emit_op_reg g.writer Instruction.LoadUndefined dest);
      let argc = List.length arguments in
      let argv =
        if argc > 0 then (
          let first = alloc_tmp_n g argc in
          List.iteri
            (fun i arg ->
              let r =
                match arg with
                | ArgExpression expr ->
                    gen_expression g expr
                      (DFixed (Instruction.consecutive_local first i))
                | ArgSpread _ -> failwith "TODO: spread in optional call"
              in
              ignore r)
            arguments;
          first)
        else 0
      in
      Writer.emit_raw g.writer Instruction.Call
        [| dest; callee_reg; argv; argc |];
      if argc > 0 then
        for i = argc - 1 downto 0 do
          release_tmp g (Instruction.consecutive_local argv i)
        done;
      release_tmp g callee_reg;
      dest

(* {2 Meta Properties and Import} *)

and gen_meta_property g dest meta _property =
  let d = alloc_dest g dest in
  (match meta.Js_ast.name with
  | "import" ->
      (* import.meta — emit ImportMeta instruction *)
      Writer.emit_op_reg g.writer Instruction.ImportMeta d
  | _ ->
      (* new.target — not yet implemented *)
      Writer.emit_op_reg g.writer Instruction.LoadUndefined d);
  d

and gen_import_expression g dest source =
  let src = gen_expression g source DAny in
  let recv = alloc_tmp g in
  Writer.emit_op_reg g.writer Instruction.LoadUndefined recv;
  release_tmp g recv;
  release_tmp g src;
  let d = alloc_dest g dest in
  Writer.emit_op_reg_reg_reg g.writer Instruction.DynamicImport d recv src;
  d

(* {1 Destructuring / Store to Pattern} *)

and gen_store_to_pattern g pattern value_reg _loc =
  let open Js_ast in
  match pattern with
  | IdentifierPattern { name; loc } -> gen_store_identifier g name value_reg loc
  | MemberPattern memb -> gen_store_to_member g memb value_reg
  | AssignmentPattern { left; right; _ } ->
      (* Default value: if value is undefined, evaluate default *)
      let join_label = Writer.new_label g.writer in
      Writer.emit_jump_not_undefined g.writer value_reg join_label;
      let default_val = gen_expression g right DAny in
      Writer.emit_op_reg_reg g.writer Instruction.Mov value_reg default_val;
      release_tmp g default_val;
      Writer.bind_label g.writer join_label;
      gen_store_to_pattern g left value_reg _loc
  | ArrayPattern { elements; _ } -> gen_array_destructuring g elements value_reg
  | ObjectPattern { properties; _ } ->
      gen_object_destructuring g properties value_reg
  | ExpressionPattern _ ->
      failwith "Generator: cannot store to expression pattern"

and gen_store_to_member g memb value_reg =
  let open Js_ast in
  let obj = gen_expression g memb.object_ DAny in
  (match memb.property with
  | PropertyIdentifier { name; _ } ->
      let name_ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_raw g.writer Instruction.SetNamedProperty
        [| obj; name_ci; value_reg |]
  | PropertyExpression expr ->
      let key = gen_expression g expr DAny in
      Writer.emit_op_reg_reg_reg g.writer Instruction.SetProperty obj key
        value_reg;
      release_tmp g key
  | PropertyPrivateName { name; _ } ->
      let key = alloc_tmp g in
      let ci = Constant_table.Builder.add_string g.constant_table name in
      Writer.emit_op_reg_const g.writer Instruction.LoadConstant key ci;
      Writer.emit_op_reg_reg_reg g.writer Instruction.SetPrivateProperty obj key
        value_reg;
      release_tmp g key);
  release_tmp g obj

and gen_array_destructuring g elements value_reg =
  let open Js_ast in
  (* Get iterator *)
  let iterator = alloc_tmp g in
  let next_method = alloc_tmp g in
  Writer.emit_op_reg_reg_reg g.writer Instruction.GetIterator iterator
    next_method value_reg;
  let idx = ref 0 in
  List.iter
    (fun elem ->
      match elem with
      | PatternHole ->
          (* Advance iterator *)
          let tmp = alloc_tmp g in
          let done_ = alloc_tmp g in
          Writer.emit_raw g.writer Instruction.IteratorNext
            [| tmp; done_; iterator; next_method |];
          release_tmp g done_;
          release_tmp g tmp;
          incr idx
      | PatternElement { pattern; default; _ } ->
          let tmp = alloc_tmp g in
          let done_ = alloc_tmp g in
          Writer.emit_raw g.writer Instruction.IteratorNext
            [| tmp; done_; iterator; next_method |];
          release_tmp g done_;
          (* Handle default *)
          (match default with
          | Some def ->
              let join = Writer.new_label g.writer in
              Writer.emit_jump_not_undefined g.writer tmp join;
              let d = gen_expression g def DAny in
              Writer.emit_op_reg_reg g.writer Instruction.Mov tmp d;
              release_tmp g d;
              Writer.bind_label g.writer join
          | None -> ());
          gen_store_to_pattern g pattern tmp Location.none;
          release_tmp g tmp;
          incr idx
      | PatternRestElement { argument; _ } ->
          (* Collect remaining into array *)
          let arr = alloc_tmp g in
          Writer.emit_op_reg g.writer Instruction.NewArray arr;
          (* TODO: loop collecting remaining iterator values *)
          gen_store_to_pattern g argument arr Location.none;
          release_tmp g arr)
    elements;
  (* Close iterator *)
  Writer.emit_op_reg g.writer Instruction.IteratorClose iterator;
  release_tmp g next_method;
  release_tmp g iterator

and gen_object_destructuring g properties value_reg =
  let open Js_ast in
  (* Emit ToObject to ensure we can destructure *)
  let obj = alloc_tmp g in
  Writer.emit_op_reg_reg g.writer Instruction.ToObject obj value_reg;
  List.iter
    (fun prop ->
      match prop with
      | PatternProperty { key; value = pattern; _ } ->
          let v = alloc_tmp g in
          (match key with
          | PKIdentifier { name; _ } | PKStringLiteral { value = name; _ } ->
              let name_ci =
                Constant_table.Builder.add_string g.constant_table name
              in
              Writer.emit_raw g.writer Instruction.GetNamedProperty
                [| v; obj; name_ci |]
          | PKComputed expr ->
              let k = gen_expression g expr DAny in
              Writer.emit_op_reg_reg_reg g.writer Instruction.GetProperty v obj
                k;
              release_tmp g k
          | PKNumberLiteral { value = n; _ } ->
              let k = alloc_tmp g in
              let ci = Constant_table.Builder.add_number g.constant_table n in
              Writer.emit_op_reg_const g.writer Instruction.LoadConstant k ci;
              Writer.emit_op_reg_reg_reg g.writer Instruction.GetProperty v obj
                k;
              release_tmp g k
          | _ -> failwith "TODO: bigint/private key in destructuring");
          gen_store_to_pattern g pattern v Location.none;
          release_tmp g v
      | PatternRestProperty { argument; _ } ->
          (* Copy remaining properties *)
          let rest = alloc_tmp g in
          Writer.emit_op_reg g.writer Instruction.NewObject rest;
          let zero = alloc_tmp g in
          Writer.emit_op_reg_imm g.writer Instruction.LoadImmediate zero 0;
          Writer.emit_raw g.writer Instruction.CopyDataProperties
            [| rest; obj; zero; 0 |];
          release_tmp g zero;
          gen_store_to_pattern g argument rest Location.none;
          release_tmp g rest)
    properties;
  release_tmp g obj

(* {1 Statement Generation} *)

and gen_statement g stmt : stmt_completion =
  let open Js_ast in
  match stmt with
  | ExpressionStatement { loc; expression } ->
      Writer.record_source_position g.writer loc;
      gen_expression_ignored g expression;
      Normal
  | BlockStatement { loc; body } ->
      Writer.record_source_position g.writer loc;
      gen_block_statement g body
  | VariableDeclaration { loc; kind; declarations } ->
      Writer.record_source_position g.writer loc;
      gen_variable_declaration g kind declarations;
      Normal
  | FunctionDeclaration { loc; id; func } ->
      Writer.record_source_position g.writer loc;
      gen_function_declaration g id func;
      Normal
  | ClassDeclaration { loc; _ } ->
      Writer.record_source_position g.writer loc;
      (* TODO: full class declaration *)
      Normal
  | ReturnStatement { loc; argument } ->
      Writer.record_source_position g.writer loc;
      gen_return_statement g argument;
      Abrupt
  | IfStatement { loc; test; consequent; alternate } ->
      Writer.record_source_position g.writer loc;
      gen_if_statement g test consequent alternate
  | SwitchStatement { loc; discriminant; cases } ->
      Writer.record_source_position g.writer loc;
      gen_switch_statement g discriminant cases
  | WhileStatement { loc; test; body } ->
      Writer.record_source_position g.writer loc;
      gen_while_statement g test body None
  | DoWhileStatement { loc; body; test } ->
      Writer.record_source_position g.writer loc;
      gen_do_while_statement g body test None
  | ForStatement { loc; init; test; update; body } ->
      Writer.record_source_position g.writer loc;
      gen_for_statement g init test update body None
  | ForInStatement { loc; left; right; body } ->
      Writer.record_source_position g.writer loc;
      gen_for_in_statement g left right body None
  | ForOfStatement { loc; left; right; body; await = _ } ->
      Writer.record_source_position g.writer loc;
      gen_for_of_statement g left right body None
  | TryStatement { loc; block; handler; finalizer } ->
      Writer.record_source_position g.writer loc;
      gen_try_statement g block handler finalizer
  | ThrowStatement { loc; argument } ->
      Writer.record_source_position g.writer loc;
      let r = gen_expression g argument DAny in
      Writer.emit_op_reg g.writer Instruction.Throw r;
      release_tmp g r;
      Abrupt
  | BreakStatement { loc; label } ->
      Writer.record_source_position g.writer loc;
      gen_break_statement g label;
      Abrupt
  | ContinueStatement { loc; label } ->
      Writer.record_source_position g.writer loc;
      gen_continue_statement g label;
      Abrupt
  | LabeledStatement { loc; label; body } ->
      Writer.record_source_position g.writer loc;
      gen_labeled_statement g label body
  | WithStatement { loc; object_; body } ->
      Writer.record_source_position g.writer loc;
      gen_with_statement g object_ body
  | DebuggerStatement { loc } ->
      Writer.record_source_position g.writer loc;
      (* No-op for now *)
      Normal
  | EmptyStatement _ -> Normal
  | ImportDeclaration _ -> Normal (* handled at module scope init *)
  | ExportNamedDeclaration { declaration = Some decl; _ } ->
      gen_statement g decl
  | ExportNamedDeclaration { declaration = None; _ } -> Normal
  | ExportDefaultDeclaration { declaration; _ } ->
      gen_export_default g declaration
  | ExportAllDeclaration _ -> Normal

and gen_expression_ignored g expression =
  let open Js_ast in
  match expression with
  | UpdateExpression
      { operator; argument = Identifier { name; loc = id_loc }; _ } -> (
      match gen_identifier_dest g name id_loc with
      | DFixed reg ->
          let op =
            match operator with
            | UIncrement -> Instruction.Inc
            | UDecrement -> Instruction.Dec
          in
          Writer.emit_op_reg g.writer op reg;
          gen_store_identifier g name reg id_loc
      | _ ->
          let r = gen_expression g expression DAny in
          release_tmp g r)
  | AssignmentExpression
      { operator; left = IdentifierPattern { name; loc = id_loc }; right; loc }
    -> (
      let d = gen_identifier_dest g name id_loc in
      let r =
        gen_assignment_expression g d operator
          (IdentifierPattern { name; loc = id_loc })
          right loc
      in
      match d with DAny -> release_tmp g r | _ -> ())
  | _ ->
      let r = gen_expression g expression DAny in
      release_tmp g r

(* {2 Statement Implementations} *)

and gen_block_statement g body =
  enter_next_child_scope g;
  let completion = ref Normal in
  List.iter
    (fun stmt ->
      if !completion = Normal then completion := gen_statement g stmt)
    body;
  gen_pop_scope g;
  !completion

and gen_variable_declaration g kind declarations =
  let open Js_ast in
  List.iter
    (fun { id = pattern; init; loc } ->
      match (pattern, init) with
      | IdentifierPattern { name; loc = id_loc }, Some expr ->
          let dest = gen_identifier_dest g name id_loc in
          let r = gen_expression g expr dest in
          gen_store_identifier g name r id_loc;
          if dest <> DAny then () else release_tmp g r
      | IdentifierPattern { name; loc = id_loc }, None -> (
          match kind with
          | Let | Const ->
              (* Initialize to undefined for let/const without init *)
              let d = gen_identifier_dest g name id_loc in
              let r = alloc_dest g d in
              Writer.emit_op_reg g.writer Instruction.LoadUndefined r;
              gen_store_identifier g name r id_loc
          | Var -> () (* var without init: already hoisted as undefined *))
      | _, Some expr ->
          (* Destructuring *)
          let r = gen_expression g expr DAny in
          gen_store_to_pattern g pattern r loc;
          release_tmp g r
      | _, None -> (
          match kind with
          | Let | Const ->
              let r = alloc_tmp g in
              Writer.emit_op_reg g.writer Instruction.LoadUndefined r;
              gen_store_to_pattern g pattern r loc;
              release_tmp g r
          | Var -> ()))
    declarations

and gen_identifier_dest g name loc =
  let scope_id =
    match g.scope_stack with
    | Some { scope_node_id; _ } -> scope_node_id
    | None -> Scope.root_id g.scope_tree
  in
  let resolved = Scope.resolve_use g.scope_tree scope_id name loc in
  match resolved with
  | Scope.Resolved { binding; _ } -> expr_dest_for_binding binding
  | _ -> DAny

and gen_function_declaration g id func =
  let open Js_ast in
  match id with
  | None -> () (* Anonymous function declarations shouldn't happen *)
  | Some { name; loc } ->
      let func_id = next_gen_func_id () in
      let func_scope_id =
        match Scope.find_function_scope g.scope_tree func_id with
        | Some sid -> sid
        | None -> (
            (* Fallback: use current scope *)
            match g.scope_stack with
            | Some { scope_node_id; _ } -> scope_node_id
            | None -> Scope.root_id g.scope_tree)
      in
      let const_slot = Constant_table.Builder.reserve g.constant_table in
      let d = alloc_tmp g in
      Writer.emit_op_reg_const g.writer Instruction.NewClosure d const_slot;
      gen_store_identifier g name d loc;
      release_tmp g d;
      Queue.push
        {
          scope_node_id = func_scope_id;
          func;
          name = Some name;
          is_declaration = true;
          is_arrow = false;
          is_method = false;
          is_constructor = true;
          (* Regular function declarations are constructable *)
          is_class_constructor = false;
          is_derived_constructor = false;
          constant_slot = const_slot;
        }
        g.pending_functions

and gen_return_statement g argument =
  match argument with
  | Some expr ->
      let r = gen_expression g expr DAny in
      Writer.emit_op_reg g.writer Instruction.Ret r;
      release_tmp g r
  | None ->
      let r = alloc_tmp g in
      Writer.emit_op_reg g.writer Instruction.LoadUndefined r;
      Writer.emit_op_reg g.writer Instruction.Ret r;
      release_tmp g r

and gen_if_statement g test consequent alternate =
  let test_reg = gen_expression g test DAny in
  match alternate with
  | None ->
      let join_label = Writer.new_label g.writer in
      Writer.emit_jump_to_boolean_false g.writer test_reg join_label;
      release_tmp g test_reg;
      let _c = gen_statement g consequent in
      Writer.bind_label g.writer join_label;
      Normal
  | Some alt ->
      let else_label = Writer.new_label g.writer in
      let join_label = Writer.new_label g.writer in
      Writer.emit_jump_to_boolean_false g.writer test_reg else_label;
      release_tmp g test_reg;
      let c1 = gen_statement g consequent in
      if c1 = Normal then Writer.emit_jump g.writer join_label;
      Writer.bind_label g.writer else_label;
      let c2 = gen_statement g alt in
      Writer.bind_label g.writer join_label;
      combine_completion c1 c2

and gen_switch_statement g discriminant cases =
  let open Js_ast in
  let disc_reg = gen_expression g discriminant DAny in
  let break_label = Writer.new_label g.writer in
  g.jump_targets <-
    { break_label; continue_label = None; label_name = None } :: g.jump_targets;
  (* Emit tests for each case *)
  let case_labels = List.map (fun _case -> Writer.new_label g.writer) cases in
  let default_label = ref None in
  List.iteri
    (fun i case ->
      match case.test with
      | Some test_expr ->
          let test_val = gen_expression g test_expr DAny in
          let cmp = alloc_tmp g in
          Writer.emit_op_reg_reg_reg g.writer Instruction.StrictEqual cmp
            disc_reg test_val;
          Writer.emit_jump_true g.writer cmp (List.nth case_labels i);
          release_tmp g cmp;
          release_tmp g test_val
      | None -> default_label := Some (List.nth case_labels i))
    cases;
  release_tmp g disc_reg;
  (* Jump to default or break *)
  (match !default_label with
  | Some dl -> Writer.emit_jump g.writer dl
  | None -> Writer.emit_jump g.writer break_label);
  (* Emit case bodies (fall-through semantics) *)
  List.iteri
    (fun i case ->
      Writer.bind_label g.writer (List.nth case_labels i);
      let completion = ref Normal in
      List.iter
        (fun stmt ->
          if !completion = Normal then completion := gen_statement g stmt)
        case.consequent)
    cases;
  Writer.bind_label g.writer break_label;
  g.jump_targets <- List.tl g.jump_targets;
  Normal

and gen_while_statement g test body label_name =
  let continue_label = Writer.new_label g.writer in
  let break_label = Writer.new_label g.writer in
  g.jump_targets <-
    { break_label; continue_label = Some continue_label; label_name }
    :: g.jump_targets;
  (* Loop start = continue target *)
  Writer.bind_label g.writer continue_label;
  let test_reg = gen_expression g test DAny in
  Writer.emit_jump_to_boolean_false g.writer test_reg break_label;
  release_tmp g test_reg;
  let _c = gen_statement g body in
  Writer.emit_jump g.writer continue_label;
  Writer.bind_label g.writer break_label;
  g.jump_targets <- List.tl g.jump_targets;
  Normal

and gen_do_while_statement g body test label_name =
  let continue_label = Writer.new_label g.writer in
  let break_label = Writer.new_label g.writer in
  let body_label = Writer.new_label g.writer in
  g.jump_targets <-
    { break_label; continue_label = Some continue_label; label_name }
    :: g.jump_targets;
  Writer.bind_label g.writer body_label;
  let _c = gen_statement g body in
  Writer.bind_label g.writer continue_label;
  let test_reg = gen_expression g test DAny in
  Writer.emit_jump_to_boolean_true g.writer test_reg body_label;
  release_tmp g test_reg;
  Writer.bind_label g.writer break_label;
  g.jump_targets <- List.tl g.jump_targets;
  Normal

and enter_next_child_scope g =
  let current_scope_id =
    match g.scope_stack with
    | Some { scope_node_id; _ } -> scope_node_id
    | None -> Scope.root_id g.scope_tree
  in
  match next_child_scope current_scope_id with
  | Some sid ->
      init_child_cursor g.scope_tree sid;
      gen_push_scope g sid
  | None -> ()

and gen_for_statement g init test update body label_name =
  let open Js_ast in
  let has_lexical_decl =
    match init with
    | Some (ForInitDeclaration { kind = Let | Const; _ }) -> true
    | _ -> false
  in
  if has_lexical_decl then enter_next_child_scope g;
  (* Init *)
  (match init with
  | Some (ForInitDeclaration { kind; declarations; _ }) ->
      gen_variable_declaration g kind declarations
  | Some (ForInitExpression expr) -> gen_expression_ignored g expr
  | None -> ());
  let continue_label = Writer.new_label g.writer in
  let break_label = Writer.new_label g.writer in
  let body_label = Writer.new_label g.writer in
  g.jump_targets <-
    { break_label; continue_label = Some continue_label; label_name }
    :: g.jump_targets;
  (* Loop start *)
  Writer.bind_label g.writer body_label;
  (* Test *)
  (match test with
  | Some test_expr ->
      let test_reg = gen_expression g test_expr DAny in
      Writer.emit_jump_to_boolean_false g.writer test_reg break_label;
      release_tmp g test_reg
  | None -> ());
  (* Body *)
  let _c = gen_statement g body in
  (* Continue target *)
  Writer.bind_label g.writer continue_label;
  (* Update *)
  (match update with Some upd -> gen_expression_ignored g upd | None -> ());
  Writer.emit_jump g.writer body_label;
  Writer.bind_label g.writer break_label;
  g.jump_targets <- List.tl g.jump_targets;
  if has_lexical_decl then gen_pop_scope g;
  Normal

and gen_for_in_statement g left right body label_name =
  let open Js_ast in
  let obj_reg = gen_expression g right DAny in
  (* Reuse obj_reg's slot for the iterator — emit NewForInIterator into a
     new register, then mov to obj_reg's position, then release properly.
     Simpler approach: just use obj_reg as both source and dest. *)
  Writer.emit_op_reg_reg g.writer Instruction.NewForInIterator obj_reg obj_reg;
  let iter_reg = obj_reg in
  let continue_label = Writer.new_label g.writer in
  let break_label = Writer.new_label g.writer in
  g.jump_targets <-
    { break_label; continue_label = Some continue_label; label_name }
    :: g.jump_targets;
  Writer.bind_label g.writer continue_label;
  (* Get next key *)
  let key_reg = alloc_tmp g in
  Writer.emit_op_reg_reg g.writer Instruction.ForInNext key_reg iter_reg;
  (* ForInNext returns undefined when done — skip to body if key is defined,
     otherwise fall through to break_label. *)
  let body_label = Writer.new_label g.writer in
  Writer.emit_jump_not_undefined g.writer key_reg body_label;
  Writer.emit_jump g.writer break_label;
  Writer.bind_label g.writer body_label;
  (* Store key to left-hand side *)
  (match left with
  | ForLeftDeclaration { kind = _; id = pattern; _ } ->
      gen_store_to_pattern g pattern key_reg Location.none
  | ForLeftPattern pattern ->
      gen_store_to_pattern g pattern key_reg Location.none);
  release_tmp g key_reg;
  let _c = gen_statement g body in
  Writer.emit_jump g.writer continue_label;
  Writer.bind_label g.writer break_label;
  release_tmp g iter_reg;
  g.jump_targets <- List.tl g.jump_targets;
  Normal

and gen_for_of_statement g left right body label_name =
  let open Js_ast in
  let iterable_reg = gen_expression g right DAny in
  let iter_reg = alloc_tmp g in
  let next_reg = alloc_tmp g in
  Writer.emit_op_reg_reg_reg g.writer Instruction.GetIterator iter_reg next_reg
    iterable_reg;
  release_tmp g iterable_reg;
  let continue_label = Writer.new_label g.writer in
  let break_label = Writer.new_label g.writer in
  g.jump_targets <-
    { break_label; continue_label = Some continue_label; label_name }
    :: g.jump_targets;
  Writer.bind_label g.writer continue_label;
  let value_reg = alloc_tmp g in
  let done_reg = alloc_tmp g in
  Writer.emit_raw g.writer Instruction.IteratorNext
    [| value_reg; done_reg; iter_reg; next_reg |];
  Writer.emit_jump_true g.writer done_reg break_label;
  release_tmp g done_reg;
  (* Store value to left-hand side *)
  (match left with
  | ForLeftDeclaration { kind = _; id = pattern; _ } ->
      gen_store_to_pattern g pattern value_reg Location.none
  | ForLeftPattern pattern ->
      gen_store_to_pattern g pattern value_reg Location.none);
  release_tmp g value_reg;
  let _c = gen_statement g body in
  Writer.emit_jump g.writer continue_label;
  Writer.bind_label g.writer break_label;
  Writer.emit_op_reg g.writer Instruction.IteratorClose iter_reg;
  release_tmp g next_reg;
  release_tmp g iter_reg;
  g.jump_targets <- List.tl g.jump_targets;
  Normal

and gen_try_statement g block handler finalizer =
  let open Js_ast in
  match (handler, finalizer) with
  | Some catch_clause, None -> gen_try_catch g block catch_clause
  | None, Some finally_block -> gen_try_finally g block None finally_block
  | Some catch_clause, Some finally_block ->
      gen_try_finally g block (Some catch_clause) finally_block
  | None, None ->
      (* No catch or finally — just generate the block *)
      gen_statement g block

and gen_try_catch g block catch_clause =
  let open Js_ast in
  let handler_label = Writer.new_label g.writer in
  let join_label = Writer.new_label g.writer in
  let start_offset = Writer.current_offset g.writer in
  let _c1 = gen_statement g block in
  let end_offset = Writer.current_offset g.writer in
  Writer.emit_jump g.writer join_label;
  Writer.bind_label g.writer handler_label;
  (* Enter the CatchBody scope BEFORE storing the catch parameter,
     so that the parameter binding resolves to its correct location. *)
  enter_next_child_scope g;
  (* Catch handler *)
  let error_reg =
    match catch_clause.param with Some _ -> Some (alloc_tmp g) | None -> None
  in
  (match (catch_clause.param, error_reg) with
  | Some pattern, Some err_reg ->
      gen_store_to_pattern g pattern err_reg Location.none;
      release_tmp g err_reg
  | _ -> ());
  (* Generate catch body statements directly (the analyzer doesn't create a
     separate block scope for the catch's BlockStatement — the CatchBody scope
     covers both the parameter and the body). *)
  let _c2 =
    match catch_clause.body with
    | BlockStatement { body; _ } ->
        let completion = ref Normal in
        List.iter
          (fun stmt ->
            if !completion = Normal then completion := gen_statement g stmt)
          body;
        !completion
    | other -> gen_statement g other
  in
  gen_pop_scope g;
  Writer.bind_label g.writer join_label;
  (* Register exception handler *)
  let handler_offset =
    match Writer.label_offset handler_label with
    | Some off -> off
    | None -> failwith "Generator: handler label not bound"
  in
  Exception_handlers.Builder.add g.exception_handlers ~start_offset ~end_offset
    ~handler_offset ~error_register:error_reg;
  Normal

and gen_try_finally g block catch_clause finally_block =
  let open Js_ast in
  let handler_label = Writer.new_label g.writer in
  let finally_label = Writer.new_label g.writer in
  let join_label = Writer.new_label g.writer in
  let error_tmp = alloc_tmp g in
  let start_offset = Writer.current_offset g.writer in
  let _c1 = gen_statement g block in
  let end_offset = Writer.current_offset g.writer in
  (* Normal path to finally *)
  Writer.emit_op_reg g.writer Instruction.LoadUndefined error_tmp;
  Writer.emit_jump g.writer finally_label;
  Writer.bind_label g.writer handler_label;
  (* Exception path: error in error_tmp *)
  (match catch_clause with
  | Some cc ->
      (* Enter the CatchBody scope before storing the catch parameter *)
      enter_next_child_scope g;
      let err_reg =
        match cc.param with Some _ -> Some (alloc_tmp g) | None -> None
      in
      (match (cc.param, err_reg) with
      | Some pattern, Some err_r ->
          Writer.emit_op_reg_reg g.writer Instruction.Mov err_r error_tmp;
          gen_store_to_pattern g pattern err_r Location.none;
          release_tmp g err_r
      | _ -> ());
      (* Generate catch body statements directly — the CatchBody scope
         covers both the parameter and the body. *)
      (match cc.body with
      | BlockStatement { body; _ } ->
          List.iter (fun stmt -> ignore (gen_statement g stmt)) body
      | other -> ignore (gen_statement g other));
      gen_pop_scope g;
      Writer.emit_op_reg g.writer Instruction.LoadUndefined error_tmp
  | None -> ());
  Writer.bind_label g.writer finally_label;
  let _cf = gen_statement g finally_block in
  (* After finally: rethrow if error_tmp is not undefined *)
  let rethrow_label = Writer.new_label g.writer in
  Writer.emit_jump_not_undefined g.writer error_tmp rethrow_label;
  Writer.emit_jump g.writer join_label;
  Writer.bind_label g.writer rethrow_label;
  Writer.emit_op_reg g.writer Instruction.Throw error_tmp;
  Writer.bind_label g.writer join_label;
  release_tmp g error_tmp;
  let handler_offset =
    match Writer.label_offset handler_label with
    | Some off -> off
    | None -> failwith "Generator: handler label not bound"
  in
  Exception_handlers.Builder.add g.exception_handlers ~start_offset ~end_offset
    ~handler_offset ~error_register:(Some error_tmp);
  Normal

and gen_break_statement g label =
  let open Js_ast in
  let target =
    match label with
    | None -> List.hd g.jump_targets
    | Some { name; _ } ->
        List.find (fun t -> t.label_name = Some name) g.jump_targets
  in
  Writer.emit_jump g.writer target.break_label

and gen_continue_statement g label =
  let open Js_ast in
  let target =
    match label with
    | None -> List.find (fun t -> t.continue_label <> None) g.jump_targets
    | Some { name; _ } ->
        List.find (fun t -> t.label_name = Some name) g.jump_targets
  in
  match target.continue_label with
  | Some cl -> Writer.emit_jump g.writer cl
  | None -> failwith "Generator: continue target has no continue label"

and gen_labeled_statement g label body =
  let open Js_ast in
  let break_label = Writer.new_label g.writer in
  (* Determine if this is a loop label *)
  let is_loop =
    match body with
    | WhileStatement _ | DoWhileStatement _ | ForStatement _ | ForInStatement _
    | ForOfStatement _ ->
        true
    | _ -> false
  in
  if is_loop then
    (* The loop will push its own jump target with the label name *)
    match body with
    | WhileStatement { test; body = loop_body; _ } ->
        gen_while_statement g test loop_body (Some label.name)
    | DoWhileStatement { body = loop_body; test; _ } ->
        gen_do_while_statement g loop_body test (Some label.name)
    | ForStatement { init; test; update; body = loop_body; _ } ->
        gen_for_statement g init test update loop_body (Some label.name)
    | ForInStatement { left; right; body = loop_body; _ } ->
        gen_for_in_statement g left right loop_body (Some label.name)
    | ForOfStatement { left; right; body = loop_body; _ } ->
        gen_for_of_statement g left right loop_body (Some label.name)
    | _ -> failwith "unreachable"
  else (
    (* Non-loop label: break only *)
    g.jump_targets <-
      { break_label; continue_label = None; label_name = Some label.name }
      :: g.jump_targets;
    let c = gen_statement g body in
    Writer.bind_label g.writer break_label;
    g.jump_targets <- List.tl g.jump_targets;
    c)

and gen_with_statement g object_ body =
  let obj_reg = gen_expression g object_ DAny in
  let ci = Constant_table.Builder.add_scope_names g.constant_table [||] in
  Writer.emit_raw g.writer Instruction.PushWithScope [| obj_reg; ci |];
  release_tmp g obj_reg;
  let c = gen_statement g body in
  Writer.emit_op g.writer Instruction.PopScope;
  c

and gen_export_default g declaration =
  let open Js_ast in
  match declaration with
  | ExportDefaultFunction { loc; id = Some id_node; func } ->
      Writer.record_source_position g.writer loc;
      gen_function_declaration g (Some id_node) func;
      Normal
  | ExportDefaultFunction { loc; id = None; func } ->
      Writer.record_source_position g.writer loc;
      (* Anonymous default export: compile the function and store to *default* *)
      let func_id = next_gen_func_id () in
      let func_scope_id =
        match Scope.find_function_scope g.scope_tree func_id with
        | Some sid -> sid
        | None -> (
            match g.scope_stack with
            | Some { scope_node_id; _ } -> scope_node_id
            | None -> Scope.root_id g.scope_tree)
      in
      let const_slot = Constant_table.Builder.reserve g.constant_table in
      let d = alloc_tmp g in
      Writer.emit_op_reg_const g.writer Instruction.NewClosure d const_slot;
      gen_store_identifier g "*default*" d loc;
      release_tmp g d;
      Queue.push
        {
          scope_node_id = func_scope_id;
          func;
          name = Some "*default*";
          is_declaration = true;
          is_arrow = false;
          is_method = false;
          is_constructor = false;
          is_class_constructor = false;
          is_derived_constructor = false;
          constant_slot = const_slot;
        }
        g.pending_functions;
      Normal
  | ExportDefaultClass { loc; id; class_ } ->
      Writer.record_source_position g.writer loc;
      (* Compile class expression and store to *default* (or named binding) *)
      let r = gen_class_expression g DAny id class_ in
      let local_name =
        match id with Some id_node -> id_node.name | None -> "*default*"
      in
      gen_store_identifier g local_name r loc;
      release_tmp g r;
      Normal
  | ExportDefaultExpression expr ->
      let r = gen_expression g expr DAny in
      gen_store_identifier g "*default*" r (Js_ast.expression_loc expr);
      release_tmp g r;
      Normal

(* {1 Function Body Generation} *)

let gen_function_body g (func : Js_ast.function_) =
  match func.body with
  | Js_ast.FunctionBlockBody { body; _ } ->
      let completion = ref Normal in
      List.iter
        (fun stmt ->
          if !completion = Normal then completion := gen_statement g stmt)
        body;
      (* Implicit return undefined if body completes normally *)
      if !completion = Normal then (
        let r = alloc_tmp g in
        Writer.emit_op_reg g.writer Instruction.LoadUndefined r;
        Writer.emit_op_reg g.writer Instruction.Ret r;
        release_tmp g r)
  | Js_ast.FunctionExpressionBody expr ->
      let r = gen_expression g expr DAny in
      Writer.emit_op_reg g.writer Instruction.Ret r;
      release_tmp g r

(* {1 Compile a Single Function} *)

let finish_function g : Bytecode_function.t =
  let bytecode = Writer.finish g.writer in
  let constant_table = Constant_table.Builder.build g.constant_table in
  let exception_handlers =
    Exception_handlers.Builder.build g.exception_handlers
  in
  let source_map = Source_map.Builder.build g.source_map in
  {
    name = g.name;
    bytecode;
    constant_table;
    exception_handlers;
    source_map;
    num_registers = Register_allocator.max_allocated g.register_allocator;
    num_parameters = g.num_parameters;
    function_length = g.function_length;
    is_strict = g.is_strict;
    is_constructor = g.is_constructor;
    is_class_constructor = g.is_class_constructor;
    is_base_constructor = g.is_base_constructor;
    is_async = g.is_async;
    is_generator = g.is_generator;
    is_arrow = g.is_arrow;
    has_rest_parameter = g.has_rest_parameter;
    needs_mapped_arguments = g.needs_mapped_arguments;
  }

(* {1 Program-Level Compilation} *)

let compile_single_function scope_tree (pf : pending_function) next_func_idx :
    Bytecode_function.t * pending_function list =
  let func = pf.func in
  let num_params = List.length func.Js_ast.params in
  let num_locals =
    let node = Scope.get_node scope_tree pf.scope_node_id in
    node.num_local_registers
  in
  let g = create_func_gen scope_tree ~name:pf.name in
  g.is_strict <-
    (match func.body with
    | Js_ast.FunctionBlockBody { directives; _ } ->
        List.mem "use strict" directives
    | _ -> false);
  g.is_async <- func.is_async;
  g.is_generator <- func.is_generator;
  g.is_arrow <- pf.is_arrow;
  g.is_constructor <- pf.is_constructor;
  g.is_class_constructor <- pf.is_class_constructor;
  g.is_base_constructor <- (not pf.is_derived_constructor) && pf.is_constructor;
  g.num_parameters <- num_params;
  g.function_length <- num_params;
  g.has_rest_parameter <- Option.is_some func.rest_param;
  g.register_allocator <-
    Register_allocator.create ~num_local_registers:num_locals;
  (* Build the full scope chain from root to this function's scope.
     This allows find_scope_depth to walk the chain when the function body
     references variables from parent scopes. *)
  let rec build_chain sid acc =
    let node = Scope.get_node scope_tree sid in
    let acc = sid :: acc in
    match node.parent with Some pid -> build_chain pid acc | None -> acc
  in
  let chain = build_chain pf.scope_node_id [] in
  List.iter (fun sid -> push_scope_stack g sid) chain;
  (* Initialize child scope cursor for the function's scope *)
  init_child_cursor scope_tree pf.scope_node_id;
  (* If the function's own scope has a vm_scope, emit PushFunctionScope to
     create the scope environment at runtime for captured variables. *)
  let func_scope_node = Scope.get_node scope_tree pf.scope_node_id in
  (match func_scope_node.vm_scope with
  | Some _ ->
      let names =
        let bl = Scope.Bindings.to_list func_scope_node.bindings in
        Array.of_list (List.map (fun (name, _) -> name) bl)
      in
      let ci = Constant_table.Builder.add_scope_names g.constant_table names in
      Writer.emit_op_const g.writer Instruction.PushFunctionScope ci;
      (* Copy captured parameters from argument registers into scope slots *)
      Scope.Bindings.iter
        (fun (_name, (binding : Scope.binding)) ->
          match (binding.kind, binding.vm_location) with
          | ( BFunctionParameter { index = arg_idx },
              Some (VScope { scope_id = sid; index = slot_idx }) )
            when sid = pf.scope_node_id ->
              let depth = find_scope_depth g sid in
              let arg_reg = Instruction.encode_argument arg_idx in
              Writer.emit_op_reg_uint_uint g.writer Instruction.StoreToScope
                arg_reg slot_idx depth
          | _ -> ())
        func_scope_node.bindings
  | None -> ());
  gen_function_body g func;
  (* Commit all child function constant table slots before finishing *)
  let children = Queue.to_seq g.pending_functions |> List.of_seq in
  List.iter
    (fun (cpf : pending_function) ->
      let idx = !next_func_idx in
      incr next_func_idx;
      Constant_table.Builder.commit_function g.constant_table cpf.constant_slot
        idx)
    children;
  let bc = finish_function g in
  (bc, children)

let compile_program (program : Js_ast.program)
    (analysis : Scope.analysis_result) : Bytecode_function.program =
  global_func_id_counter := 0;
  let scope_tree = analysis.scope_tree in
  let root_id = Scope.root_id scope_tree in
  let root_node = Scope.get_node scope_tree root_id in
  let num_locals = root_node.num_local_registers in
  (* Create the top-level generator *)
  let g = create_func_gen scope_tree ~name:(Some "<script>") in
  g.is_strict <- program.strict;
  g.register_allocator <-
    Register_allocator.create ~num_local_registers:num_locals;
  push_scope_stack g root_id;
  init_child_cursor scope_tree root_id;
  (* Generate top-level statements. For the last expression statement, we
     want to capture its value as the script's completion value (used by eval
     and the test harness). *)
  let stmts = program.body in
  let completion = ref Normal in
  let last_expr_result = ref None in
  let num_stmts = List.length stmts in
  List.iteri
    (fun i stmt ->
      if !completion = Normal then
        let is_last = i = num_stmts - 1 in
        if is_last then
          match stmt with
          | Js_ast.ExpressionStatement { loc; expression } ->
              Writer.record_source_position g.writer loc;
              let r = gen_expression g expression DAny in
              last_expr_result := Some r
          | _ -> completion := gen_statement g stmt
        else completion := gen_statement g stmt)
    stmts;
  (* Emit return: use last expression result if available, else undefined *)
  (if !completion = Normal then
     match !last_expr_result with
     | Some r ->
         Writer.emit_op_reg g.writer Instruction.Ret r;
         release_tmp g r
     | None ->
         let r = alloc_tmp g in
         Writer.emit_op_reg g.writer Instruction.LoadUndefined r;
         Writer.emit_op_reg g.writer Instruction.Ret r;
         release_tmp g r);
  (* Before finishing the script function, commit all pending function slots.
     Each pending function's constant_slot was reserved in the script's
     constant table builder — commit it now with the function index. *)
  let script_pending = Queue.create () in
  Queue.transfer g.pending_functions script_pending;
  let next_func_idx = ref 0 in
  (* First pass: assign function indices and commit constant table slots *)
  let pending_list = Queue.to_seq script_pending |> List.of_seq in
  List.iter
    (fun (pf : pending_function) ->
      let idx = !next_func_idx in
      incr next_func_idx;
      Constant_table.Builder.commit_function g.constant_table pf.constant_slot
        idx;
      ignore idx)
    pending_list;
  let script_function = finish_function g in
  (* Compile all pending functions breadth-first.
     compile_single_function handles committing its own children's constant
     table slots before finishing, so nested functions work correctly. *)
  let all_functions = ref [] in
  let pending = Queue.create () in
  List.iter (fun pf -> Queue.push pf pending) pending_list;
  while not (Queue.is_empty pending) do
    let pf = Queue.pop pending in
    let bc, children = compile_single_function scope_tree pf next_func_idx in
    all_functions := !all_functions @ [ bc ];
    List.iter (fun cpf -> Queue.push cpf pending) children
  done;
  { script_function; functions = Array.of_list !all_functions }
