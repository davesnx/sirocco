(* JavaScript scope analysis — AST walker.

   Walks the Js_ast and:
   1. Enters/exits scopes for each scope-creating node
   2. Adds bindings for declarations (var, let, const, function, class, import, etc.)
   3. Resolves identifier references to their bindings
   4. Detects captures (cross-function references)
   5. Propagates dynamic access (eval, with)
   6. Validates labels, strict mode constraints
   7. Assigns VM locations via the 4-phase algorithm

   Based on brimstone's analyze.rs (~1,774 lines). *)

open Engine_ast
open Js_ast

(* {1 Analyzer State} *)

type label_info = { is_continue_target : bool; _depth : int }

type function_context = {
  _is_arrow : bool;
  _is_method : bool;
  _is_static : bool;
  _is_derived_constructor : bool;
  _is_static_initializer : bool;
  _is_class_field_initializer : bool;
  _scope_id : Scope.scope_node_id;
}

type analyzer = {
  scope_tree : Scope.t;
  mutable errors : Scope.analysis_error list;
  mutable strict_mode_depth : int;
  labels : (string, label_info) Hashtbl.t;
  mutable label_depth : int;
  mutable breakable_depth : int;
  mutable iterable_depth : int;
  function_stack : function_context list ref;
  mutable _in_parameters : bool;
}

let loc_to_pos (loc : Location.t) = (loc.start.line * 10000) + loc.start.column

(* {1 Error Reporting} *)

let add_error a (loc : Location.t) message =
  a.errors <- { Scope.loc; message } :: a.errors

(* {1 Strict Mode} *)

let is_strict a = a.strict_mode_depth > 0
let enter_strict a = a.strict_mode_depth <- a.strict_mode_depth + 1
let exit_strict a = a.strict_mode_depth <- a.strict_mode_depth - 1

(* {1 Scope Helpers} *)

let enter_scope a kind =
  let _id = Scope.enter_scope a.scope_tree kind in
  ()

let exit_scope a =
  let node = Scope.current_node a.scope_tree in
  Scope.finish_vm_scope_node a.scope_tree node.id 0;
  Scope.exit_scope a.scope_tree

let _exit_scope_with_extra_slots a n =
  let node = Scope.current_node a.scope_tree in
  Scope.finish_vm_scope_node a.scope_tree node.id n;
  Scope.exit_scope a.scope_tree

let current_scope_id a = Scope.current_id a.scope_tree

(* {1 Identifier Resolution} *)

let resolve_identifier a (id : identifier) =
  let _result =
    Scope.resolve_use a.scope_tree (current_scope_id a) id.name id.loc
  in
  ()

(* {1 Pattern Walking — Declarations} *)

(* Extract binding names from a pattern and add them to the current scope *)
let rec add_pattern_bindings a kind (pat : pattern) =
  match pat with
  | IdentifierPattern id ->
      let binding = Scope.add_binding a.scope_tree id.name kind in
      binding.init_pos <- loc_to_pos id.loc
  | ArrayPattern { elements; _ } ->
      List.iter (add_array_pattern_element_bindings a kind) elements
  | ObjectPattern { properties; _ } ->
      List.iter (add_object_pattern_property_bindings a kind) properties
  | AssignmentPattern { left; _ } -> add_pattern_bindings a kind left
  | MemberPattern _ | ExpressionPattern _ -> ()

and add_array_pattern_element_bindings a kind = function
  | PatternElement { pattern; _ } -> add_pattern_bindings a kind pattern
  | PatternRestElement { argument; _ } -> add_pattern_bindings a kind argument
  | PatternHole -> ()

and add_object_pattern_property_bindings a kind = function
  | PatternProperty { value; _ } -> add_pattern_bindings a kind value
  | PatternRestProperty { argument; _ } -> add_pattern_bindings a kind argument

(* {1 Pattern Walking — References} *)

(* Walk a pattern to resolve references (computed keys, defaults, etc.) *)
let rec visit_pattern a (pat : pattern) =
  match pat with
  | IdentifierPattern _ -> () (* declarations, not references *)
  | ArrayPattern { elements; _ } ->
      List.iter (visit_pattern_array_element a) elements
  | ObjectPattern { properties; _ } ->
      List.iter (visit_pattern_object_prop a) properties
  | AssignmentPattern { left; right; _ } ->
      visit_pattern a left;
      visit_expression a right
  | MemberPattern me -> visit_member_expression a me
  | ExpressionPattern e -> visit_expression a e

and visit_pattern_array_element a = function
  | PatternElement { pattern; default; _ } ->
      visit_pattern a pattern;
      Option.iter (visit_expression a) default
  | PatternRestElement { argument; _ } -> visit_pattern a argument
  | PatternHole -> ()

and visit_pattern_object_prop a = function
  | PatternProperty { key; value; _ } ->
      visit_property_key a key;
      visit_pattern a value
  | PatternRestProperty { argument; _ } -> visit_pattern a argument

(* {1 Property Key Walking} *)

and visit_property_key a = function
  | PKIdentifier _ | PKStringLiteral _ | PKNumberLiteral _ | PKBigIntLiteral _
  | PKPrivateName _ ->
      ()
  | PKComputed e -> visit_expression a e

(* {1 Expression Walking} *)

and visit_expression a (expr : expression) =
  match expr with
  | Identifier id -> resolve_identifier a id
  | Literal _ -> ()
  | TemplateLiteral tl -> visit_template_literal a tl
  | TaggedTemplate { tag; quasi; _ } ->
      visit_expression a tag;
      visit_template_literal a quasi
  | ThisExpression _ ->
      (* Resolve 'this' to the nearest function/global scope *)
      let _result =
        Scope.resolve_use a.scope_tree (current_scope_id a) Scope.this_name
          Location.none
      in
      ()
  | ArrayExpression { elements; _ } ->
      List.iter (visit_array_element a) elements
  | ObjectExpression { properties; _ } ->
      List.iter (visit_object_property a) properties
  | FunctionExpression { id; func; _ } -> visit_function a id func true false
  | ArrowFunction { func; _ } -> visit_arrow_function a func
  | ClassExpression { id; class_; _ } -> visit_class a id class_ true
  | UnaryExpression { argument; _ } -> visit_expression a argument
  | UpdateExpression { argument; _ } -> visit_expression a argument
  | BinaryExpression { left; right; _ } ->
      visit_expression a left;
      visit_expression a right
  | LogicalExpression { left; right; _ } ->
      visit_expression a left;
      visit_expression a right
  | AssignmentExpression { left; right; _ } ->
      visit_pattern a left;
      visit_expression a right
  | ConditionalExpression { test; consequent; alternate; _ } ->
      visit_expression a test;
      visit_expression a consequent;
      visit_expression a alternate
  | CallExpression { callee; arguments; _ } ->
      visit_call_expression a callee arguments
  | NewExpression { callee; arguments; _ } ->
      visit_expression a callee;
      List.iter (visit_argument a) arguments
  | MemberExpression me -> visit_member_expression a me
  | OptionalExpression { expression; _ } -> visit_optional_chain a expression
  | SequenceExpression { expressions; _ } ->
      List.iter (visit_expression a) expressions
  | YieldExpression { argument; _ } -> Option.iter (visit_expression a) argument
  | AwaitExpression { argument; _ } -> visit_expression a argument
  | MetaProperty _ -> ()
  | ImportExpression { source; _ } -> visit_expression a source

and visit_template_literal a (tl : template_literal) =
  List.iter (visit_expression a) tl.expressions

and visit_call_expression a callee arguments =
  (* Detect eval(...) calls for dynamic access propagation *)
  (match callee with
  | Identifier { name = "eval"; _ } ->
      Scope.support_dynamic_access a.scope_tree (current_scope_id a);
      if not (is_strict a) then
        Scope.mark_sloppy_direct_eval a.scope_tree (current_scope_id a)
  | _ -> ());
  visit_expression a callee;
  List.iter (visit_argument a) arguments

and visit_argument a = function
  | ArgExpression e -> visit_expression a e
  | ArgSpread { argument; _ } -> visit_expression a argument

and visit_array_element a = function
  | ArrayElement e -> visit_expression a e
  | ArraySpread { argument; _ } -> visit_expression a argument
  | ArrayHole -> ()

and visit_member_expression a (me : member_expression) =
  visit_expression a me.object_;
  match me.property with
  | PropertyIdentifier _ -> ()
  | PropertyExpression e -> visit_expression a e
  | PropertyPrivateName _ -> ()

and visit_optional_chain a = function
  | OptionalCallChain { callee; arguments; _ } ->
      visit_expression a callee;
      List.iter (visit_argument a) arguments
  | OptionalMemberChain { object_; property; _ } -> (
      visit_expression a object_;
      match property with
      | PropertyIdentifier _ | PropertyPrivateName _ -> ()
      | PropertyExpression e -> visit_expression a e)

(* {1 Object Property Walking} *)

and visit_object_property a = function
  | InitProperty { key; value; _ } ->
      visit_property_key a key;
      visit_expression a value
  | SpreadProperty { argument; _ } -> visit_expression a argument
  | MethodProperty { key; value; kind; is_computed; _ } ->
      if is_computed then visit_property_key a key;
      let is_method =
        match kind with PMGet | PMSet -> false | PMMethod -> true
      in
      visit_method_function a value is_method false

(* Check if a function has "use strict" directive *)
and check_use_strict (func : function_) =
  match func.body with
  | FunctionBlockBody { directives; _ } ->
      List.exists (String.equal "use strict") directives
  | FunctionExpressionBody _ -> false

(* Helper for method-like functions (object methods, class methods) *)
and visit_method_function a (func : function_) is_method is_static =
  let func_id = Scope.next_function_id a.scope_tree in
  let kind =
    Scope.Function { func_id; is_arrow = false; is_expression = false }
  in
  let scope_id = Scope.enter_scope a.scope_tree kind in
  let ctx =
    {
      _is_arrow = false;
      _is_method = is_method;
      _is_static = is_static;
      _is_derived_constructor = false;
      _is_static_initializer = false;
      _is_class_field_initializer = false;
      _scope_id = scope_id;
    }
  in
  a.function_stack := ctx :: !(a.function_stack);
  let was_strict = is_strict a in
  (* Check for "use strict" directive *)
  let has_use_strict = check_use_strict func in
  if has_use_strict && not was_strict then enter_strict a;
  (* Visit parameters *)
  let old_in_params = a._in_parameters in
  a._in_parameters <- true;
  List.iter (visit_function_param a) func.params;
  Option.iter (visit_function_rest_param a) func.rest_param;
  a._in_parameters <- old_in_params;
  (* Assign Argument locations to simple parameters *)
  assign_argument_locations a func.params;
  (* Visit body *)
  visit_function_body a func.body;
  (* Restore strict mode *)
  if has_use_strict && not was_strict then exit_strict a;
  a.function_stack := List.tl !(a.function_stack);
  exit_scope a

(* {1 Function Walking} *)

and visit_function a (id : identifier option) (func : function_) is_expression
    is_declaration =
  let func_id = Scope.next_function_id a.scope_tree in
  (* For function declarations, bind the name in the enclosing scope BEFORE
     entering the function scope *)
  if is_declaration then
    Option.iter
      (fun (id : identifier) ->
        let kind =
          Scope.BFunction { is_lexical = is_strict a; is_expression = false }
        in
        let binding = Scope.add_binding a.scope_tree id.name kind in
        binding.init_pos <- loc_to_pos id.loc)
      id;
  let kind = Scope.Function { func_id; is_arrow = false; is_expression } in
  let scope_id = Scope.enter_scope a.scope_tree kind in
  (* For function expressions, bind the name INSIDE the function scope *)
  if is_expression then
    Option.iter
      (fun (id : identifier) ->
        let kind =
          Scope.BFunction { is_lexical = true; is_expression = true }
        in
        let binding = Scope.add_binding a.scope_tree id.name kind in
        binding.init_pos <- loc_to_pos id.loc)
      id;
  let ctx =
    {
      _is_arrow = false;
      _is_method = false;
      _is_static = false;
      _is_derived_constructor = false;
      _is_static_initializer = false;
      _is_class_field_initializer = false;
      _scope_id = scope_id;
    }
  in
  a.function_stack := ctx :: !(a.function_stack);
  let was_strict = is_strict a in
  let has_use_strict = check_use_strict func in
  if has_use_strict && not was_strict then enter_strict a;
  (* Visit parameters *)
  let old_in_params = a._in_parameters in
  a._in_parameters <- true;
  List.iter (visit_function_param a) func.params;
  Option.iter (visit_function_rest_param a) func.rest_param;
  a._in_parameters <- old_in_params;
  (* Assign Argument locations to simple parameters *)
  assign_argument_locations a func.params;
  (* Visit body *)
  visit_function_body a func.body;
  (* Restore strict mode *)
  if has_use_strict && not was_strict then exit_strict a;
  a.function_stack := List.tl !(a.function_stack);
  exit_scope a

and visit_arrow_function a (func : function_) =
  let func_id = Scope.next_function_id a.scope_tree in
  let kind =
    Scope.Function { func_id; is_arrow = true; is_expression = false }
  in
  let scope_id = Scope.enter_scope a.scope_tree kind in
  let ctx =
    {
      _is_arrow = true;
      _is_method = false;
      _is_static = false;
      _is_derived_constructor = false;
      _is_static_initializer = false;
      _is_class_field_initializer = false;
      _scope_id = scope_id;
    }
  in
  a.function_stack := ctx :: !(a.function_stack);
  (* Visit parameters *)
  let old_in_params = a._in_parameters in
  a._in_parameters <- true;
  List.iter (visit_function_param a) func.params;
  Option.iter (visit_function_rest_param a) func.rest_param;
  a._in_parameters <- old_in_params;
  (* Assign Argument locations to simple parameters *)
  assign_argument_locations a func.params;
  (* Visit body *)
  visit_function_body a func.body;
  a.function_stack := List.tl !(a.function_stack);
  exit_scope a

and visit_function_param a (param : function_param) =
  let kind = Scope.BFunctionParameter { index = 0 } in
  add_pattern_bindings a kind param.pattern;
  (* Visit default value expressions *)
  Option.iter (visit_expression a) param.default

and visit_function_rest_param a (rest : function_rest_param) =
  let kind = Scope.BFunctionParameter { index = 0 } in
  add_pattern_bindings a kind rest.argument

and assign_argument_locations a (params : function_param list) =
  (* Assign VArgument(i) to each simple top-level identifier parameter *)
  List.iteri
    (fun i (param : function_param) ->
      match param.pattern with
      | IdentifierPattern id -> (
          let node = Scope.current_node a.scope_tree in
          match Scope.Bindings.find_opt node.bindings id.name with
          | Some binding -> binding.vm_location <- Some (Scope.VArgument i)
          | None -> ())
      | _ -> ())
    params

and visit_function_body a = function
  | FunctionBlockBody { body; _ } ->
      (* Pre-pass: hoist var/function declarations and collect let/const/class *)
      hoist_body_declarations a body;
      List.iter (visit_statement a) body
  | FunctionExpressionBody e -> visit_expression a e

(* Pre-pass: add all declarations in a function body to the scope.
   This ensures bindings exist before references are resolved,
   enabling correct TDZ analysis for let/const. *)
and hoist_body_declarations a stmts =
  List.iter
    (fun (stmt : statement) ->
      match stmt with
      | VariableDeclaration { kind; declarations; _ } ->
          let binding_kind =
            match kind with
            | Var -> Scope.BVar
            | Let -> Scope.BLet
            | Const -> Scope.BConst
          in
          List.iter
            (fun (decl : declarator) ->
              add_pattern_bindings a binding_kind decl.id)
            declarations
      | FunctionDeclaration { id = Some id; _ } ->
          let kind =
            Scope.BFunction { is_lexical = is_strict a; is_expression = false }
          in
          let binding = Scope.add_binding a.scope_tree id.name kind in
          binding.init_pos <- loc_to_pos id.loc
      | ClassDeclaration { id = Some id; _ } ->
          let kind = Scope.BClass { in_body_scope = false } in
          let binding = Scope.add_binding a.scope_tree id.name kind in
          binding.init_pos <- loc_to_pos id.loc
      | _ -> ())
    stmts

(* Pre-pass for block-level declarations (let/const/class only, not var/function) *)
and hoist_block_level_declarations a stmts =
  List.iter
    (fun (stmt : statement) ->
      match stmt with
      | VariableDeclaration { kind = (Let | Const) as kind; declarations; _ } ->
          let binding_kind =
            match kind with
            | Let -> Scope.BLet
            | Const -> Scope.BConst
            | Var -> assert false
          in
          List.iter
            (fun (decl : declarator) ->
              add_pattern_bindings a binding_kind decl.id)
            declarations
      | ClassDeclaration { id = Some id; _ } ->
          let kind = Scope.BClass { in_body_scope = false } in
          let binding = Scope.add_binding a.scope_tree id.name kind in
          binding.init_pos <- loc_to_pos id.loc
      | _ -> ())
    stmts

(* {1 Class Walking} *)

and visit_class a (id : identifier option) (cls : class_) is_expression =
  (* For class declarations, bind the name in the enclosing scope *)
  if not is_expression then
    Option.iter
      (fun (id : identifier) ->
        let kind = Scope.BClass { in_body_scope = false } in
        let binding = Scope.add_binding a.scope_tree id.name kind in
        binding.init_pos <- loc_to_pos id.loc)
      id;
  (* Visit super class expression in outer scope *)
  Option.iter (visit_expression a) cls.super_class;
  (* Enter class scope *)
  enter_scope a Scope.Class;
  (* For class expressions (or declarations), bind the name inside the class
     body scope as an immutable binding *)
  Option.iter
    (fun (id : identifier) ->
      let kind = Scope.BClass { in_body_scope = true } in
      let binding = Scope.add_binding a.scope_tree id.name kind in
      binding.init_pos <- loc_to_pos id.loc)
    id;
  (* Visit class elements *)
  List.iter (visit_class_element a) cls.body;
  exit_scope a

and visit_class_element a = function
  | ClassMethod m -> visit_class_method a m
  | ClassProperty p -> visit_class_property a p
  | ClassStaticBlock { body; _ } -> visit_static_block a body

and visit_class_method a (m : class_method) =
  if m.is_computed then visit_property_key a m.key;
  let is_method = match m.kind with MethodKind -> true | _ -> false in
  visit_method_function a m.value is_method m.is_static

and visit_class_property a (p : class_property) =
  if p.is_computed then visit_property_key a p.key;
  Option.iter (visit_expression a) p.value

and visit_static_block a body =
  enter_scope a Scope.StaticInitializer;
  List.iter (visit_statement a) body;
  exit_scope a

(* {1 Statement Walking} *)

and visit_statement a (stmt : statement) =
  match stmt with
  | ExpressionStatement { expression; _ } -> visit_expression a expression
  | BlockStatement { body; _ } ->
      enter_scope a Scope.Block;
      hoist_block_level_declarations a body;
      List.iter (visit_statement a) body;
      exit_scope a
  | VariableDeclaration { kind; declarations; _ } ->
      visit_variable_declaration a kind declarations
  | FunctionDeclaration { id; func; _ } -> visit_function a id func false true
  | IfStatement { test; consequent; alternate; _ } ->
      visit_expression a test;
      visit_statement a consequent;
      Option.iter (visit_statement a) alternate
  | ReturnStatement { argument; _ } -> Option.iter (visit_expression a) argument
  | WhileStatement { test; body; _ } ->
      let old_breakable = a.breakable_depth in
      let old_iterable = a.iterable_depth in
      a.breakable_depth <- a.breakable_depth + 1;
      a.iterable_depth <- a.iterable_depth + 1;
      visit_expression a test;
      visit_statement a body;
      a.breakable_depth <- old_breakable;
      a.iterable_depth <- old_iterable
  | DoWhileStatement { body; test; _ } ->
      let old_breakable = a.breakable_depth in
      let old_iterable = a.iterable_depth in
      a.breakable_depth <- a.breakable_depth + 1;
      a.iterable_depth <- a.iterable_depth + 1;
      visit_statement a body;
      visit_expression a test;
      a.breakable_depth <- old_breakable;
      a.iterable_depth <- old_iterable
  | ForStatement { init; test; update; body; _ } ->
      visit_for_statement a init test update body
  | ForInStatement { left; right; body; _ } ->
      visit_for_in_statement a left right body
  | ForOfStatement { left; right; body; _ } ->
      visit_for_of_statement a left right body
  | SwitchStatement { discriminant; cases; _ } ->
      visit_switch_statement a discriminant cases
  | ThrowStatement { argument; _ } -> visit_expression a argument
  | TryStatement { block; handler; finalizer; _ } ->
      visit_try_statement a block handler finalizer
  | LabeledStatement { label; body; _ } -> visit_labeled_statement a label body
  | BreakStatement { label; loc; _ } -> visit_break_statement a label loc
  | ContinueStatement { label; loc; _ } -> visit_continue_statement a label loc
  | WithStatement { object_; body; _ } -> visit_with_statement a object_ body
  | ClassDeclaration { id; class_; _ } -> visit_class a id class_ false
  | EmptyStatement _ | DebuggerStatement _ -> ()
  | ImportDeclaration decl -> visit_import_declaration a decl
  | ExportNamedDeclaration decl -> visit_export_named a decl
  | ExportDefaultDeclaration decl -> visit_export_default a decl
  | ExportAllDeclaration decl -> visit_export_all a decl

and visit_variable_declaration a kind (decls : declarator list) =
  let binding_kind =
    match kind with
    | Var -> Scope.BVar
    | Let -> Scope.BLet
    | Const -> Scope.BConst
  in
  List.iter
    (fun (decl : declarator) ->
      add_pattern_bindings a binding_kind decl.id;
      (* Set init_pos for let/const bindings *)
      match decl.init with
      | Some init ->
          visit_expression a init;
          (* Update init_pos to after the initializer for TDZ analysis *)
          let end_pos = loc_to_pos decl.loc in
          update_pattern_init_pos a decl.id end_pos
      | None ->
          (* var without init: visit the pattern for references in defaults *)
          visit_pattern a decl.id)
    decls

and update_pattern_init_pos a (pat : pattern) pos =
  match pat with
  | IdentifierPattern id -> (
      let node = Scope.current_node a.scope_tree in
      match Scope.Bindings.find_opt node.bindings id.name with
      | Some binding -> binding.init_pos <- pos
      | None ->
          (* Might be hoisted to a parent scope *)
          ())
  | ArrayPattern { elements; _ } ->
      List.iter
        (fun el ->
          match el with
          | PatternElement { pattern; _ } ->
              update_pattern_init_pos a pattern pos
          | PatternRestElement { argument; _ } ->
              update_pattern_init_pos a argument pos
          | PatternHole -> ())
        elements
  | ObjectPattern { properties; _ } ->
      List.iter
        (fun prop ->
          match prop with
          | PatternProperty { value; _ } -> update_pattern_init_pos a value pos
          | PatternRestProperty { argument; _ } ->
              update_pattern_init_pos a argument pos)
        properties
  | AssignmentPattern { left; _ } -> update_pattern_init_pos a left pos
  | MemberPattern _ | ExpressionPattern _ -> ()

(* {1 For Loops} *)

and visit_for_statement a init test update body =
  let has_lexical_decl =
    match init with
    | Some (ForInitDeclaration { kind = Let | Const; _ }) -> true
    | _ -> false
  in
  if has_lexical_decl then enter_scope a Scope.Block;
  let old_breakable = a.breakable_depth in
  let old_iterable = a.iterable_depth in
  a.breakable_depth <- a.breakable_depth + 1;
  a.iterable_depth <- a.iterable_depth + 1;
  (match init with
  | Some (ForInitDeclaration { kind; declarations; _ }) ->
      visit_variable_declaration a kind declarations
  | Some (ForInitExpression e) -> visit_expression a e
  | None -> ());
  Option.iter (visit_expression a) test;
  Option.iter (visit_expression a) update;
  visit_statement a body;
  a.breakable_depth <- old_breakable;
  a.iterable_depth <- old_iterable;
  if has_lexical_decl then exit_scope a

and visit_for_in_statement a left right body =
  let has_lexical_decl =
    match left with
    | ForLeftDeclaration { kind = Let | Const; _ } -> true
    | _ -> false
  in
  if has_lexical_decl then enter_scope a Scope.Block;
  let old_breakable = a.breakable_depth in
  let old_iterable = a.iterable_depth in
  a.breakable_depth <- a.breakable_depth + 1;
  a.iterable_depth <- a.iterable_depth + 1;
  (match left with
  | ForLeftDeclaration { kind; id; _ } ->
      let binding_kind =
        match kind with
        | Var -> Scope.BVar
        | Let -> Scope.BLet
        | Const -> Scope.BConst
      in
      add_pattern_bindings a binding_kind id
  | ForLeftPattern pat -> visit_pattern a pat);
  visit_expression a right;
  visit_statement a body;
  a.breakable_depth <- old_breakable;
  a.iterable_depth <- old_iterable;
  if has_lexical_decl then exit_scope a

and visit_for_of_statement a left right body =
  let has_lexical_decl =
    match left with
    | ForLeftDeclaration { kind = Let | Const; _ } -> true
    | _ -> false
  in
  if has_lexical_decl then enter_scope a Scope.Block;
  let old_breakable = a.breakable_depth in
  let old_iterable = a.iterable_depth in
  a.breakable_depth <- a.breakable_depth + 1;
  a.iterable_depth <- a.iterable_depth + 1;
  (match left with
  | ForLeftDeclaration { kind; id; _ } ->
      let binding_kind =
        match kind with
        | Var -> Scope.BVar
        | Let -> Scope.BLet
        | Const -> Scope.BConst
      in
      add_pattern_bindings a binding_kind id
  | ForLeftPattern pat -> visit_pattern a pat);
  visit_expression a right;
  visit_statement a body;
  a.breakable_depth <- old_breakable;
  a.iterable_depth <- old_iterable;
  if has_lexical_decl then exit_scope a

(* {1 Switch Statement} *)

and visit_switch_statement a discriminant cases =
  visit_expression a discriminant;
  enter_scope a Scope.Switch;
  let old_breakable = a.breakable_depth in
  a.breakable_depth <- a.breakable_depth + 1;
  List.iter
    (fun (case : switch_case) ->
      Option.iter (visit_expression a) case.test;
      List.iter (visit_statement a) case.consequent)
    cases;
  a.breakable_depth <- old_breakable;
  exit_scope a

(* {1 Try/Catch/Finally} *)

and visit_try_statement a block handler finalizer =
  visit_statement a block;
  Option.iter (visit_catch_clause a) handler;
  Option.iter (visit_statement a) finalizer

and visit_catch_clause a (clause : catch_clause) =
  (* Catch creates its own scope for the parameter *)
  enter_scope a Scope.CatchBody;
  Option.iter
    (fun pat ->
      add_pattern_bindings a Scope.BCatchParameter pat;
      visit_pattern a pat)
    clause.param;
  (* Visit body — the body is a BlockStatement but we don't create a
     separate block scope; the catch scope covers it *)
  (match clause.body with
  | BlockStatement { body; _ } -> List.iter (visit_statement a) body
  | other -> visit_statement a other);
  exit_scope a

(* {1 Labels and Control Flow} *)

and visit_labeled_statement a (label : identifier) body =
  let is_continue_target =
    match body with
    | WhileStatement _ | DoWhileStatement _ | ForStatement _ | ForInStatement _
    | ForOfStatement _ ->
        true
    | _ -> false
  in
  let info = { is_continue_target; _depth = a.label_depth } in
  a.label_depth <- a.label_depth + 1;
  Hashtbl.replace a.labels label.name info;
  visit_statement a body;
  Hashtbl.remove a.labels label.name;
  a.label_depth <- a.label_depth - 1

and visit_break_statement a label (loc : Location.t) =
  match label with
  | Some (id : identifier) ->
      if not (Hashtbl.mem a.labels id.name) then
        add_error a loc (Printf.sprintf "Undefined label '%s'" id.name)
  | None ->
      if a.breakable_depth = 0 then add_error a loc "Illegal break statement"

and visit_continue_statement a label (loc : Location.t) =
  match label with
  | Some (id : identifier) -> (
      match Hashtbl.find_opt a.labels id.name with
      | Some info ->
          if not info.is_continue_target then
            add_error a loc
              (Printf.sprintf "Label '%s' is not a loop label" id.name)
      | None -> add_error a loc (Printf.sprintf "Undefined label '%s'" id.name))
  | None ->
      if a.iterable_depth = 0 then add_error a loc "Illegal continue statement"

(* {1 With Statement} *)

and visit_with_statement a object_ body =
  visit_expression a object_;
  Scope.support_dynamic_access a.scope_tree (current_scope_id a);
  enter_scope a Scope.With;
  visit_statement a body;
  exit_scope a

(* {1 Import/Export} *)

and visit_import_declaration a (decl : import_declaration) =
  List.iter
    (fun spec ->
      match spec with
      | ImportDefault { local; _ } ->
          let binding =
            Scope.add_binding a.scope_tree local.name
              (Scope.BImport { is_namespace = false })
          in
          binding.init_pos <- loc_to_pos local.loc
      | ImportNamed { local; _ } ->
          let binding =
            Scope.add_binding a.scope_tree local.name
              (Scope.BImport { is_namespace = false })
          in
          binding.init_pos <- loc_to_pos local.loc
      | ImportNamespace { local; _ } ->
          let binding =
            Scope.add_binding a.scope_tree local.name
              (Scope.BImport { is_namespace = true })
          in
          binding.init_pos <- loc_to_pos local.loc)
    decl.specifiers

and visit_export_named a (decl : export_named) =
  (* Visit the declaration if present *)
  Option.iter (visit_statement a) decl.declaration;
  (* Mark exported bindings *)
  List.iter
    (fun (spec : export_specifier) ->
      if Option.is_none decl.source then (
        resolve_identifier a spec.local;
        (* Mark the binding as exported *)
        match
          Scope.find_binding_in_current_scope a.scope_tree spec.local.name
        with
        | Some binding -> binding.is_exported <- true
        | None -> ()))
    decl.specifiers;
  (* For export with declaration (e.g. export const x = 5), mark the declared
     bindings as exported *)
  match decl.declaration with
  | Some (VariableDeclaration { declarations; _ }) ->
      let rec mark_pattern_exported (pat : pattern) =
        match pat with
        | IdentifierPattern id -> (
            match Scope.find_binding_in_current_scope a.scope_tree id.name with
            | Some binding -> binding.is_exported <- true
            | None -> ())
        | ArrayPattern { elements; _ } ->
            List.iter
              (fun (el : Js_ast.array_pattern_element) ->
                match el with
                | PatternElement { pattern; _ } -> mark_pattern_exported pattern
                | PatternHole -> ()
                | PatternRestElement { argument; _ } ->
                    mark_pattern_exported argument)
              elements
        | ObjectPattern { properties; _ } ->
            List.iter
              (fun (prop : Js_ast.object_pattern_property) ->
                match prop with
                | PatternProperty { value; _ } -> mark_pattern_exported value
                | PatternRestProperty { argument; _ } ->
                    mark_pattern_exported argument)
              properties
        | AssignmentPattern { left; _ } -> mark_pattern_exported left
        | MemberPattern _ | ExpressionPattern _ -> ()
      in
      List.iter
        (fun (d : Js_ast.declarator) -> mark_pattern_exported d.id)
        declarations
  | Some (FunctionDeclaration { id = Some id; _ })
  | Some (ClassDeclaration { id = Some id; _ }) -> (
      match Scope.find_binding_in_current_scope a.scope_tree id.name with
      | Some binding -> binding.is_exported <- true
      | None -> ())
  | _ -> ()

and visit_export_default a (decl : export_default) =
  (match decl.declaration with
  | ExportDefaultFunction { id; func; _ } -> visit_function a id func false true
  | ExportDefaultClass { id; class_; _ } -> visit_class a id class_ false
  | ExportDefaultExpression e -> visit_expression a e);
  (* Mark the default export binding as exported. For anonymous default
     exports, create a synthetic binding named "*default*". *)
  match decl.declaration with
  | ExportDefaultFunction { id = Some id; _ }
  | ExportDefaultClass { id = Some id; _ } -> (
      match Scope.find_binding_in_current_scope a.scope_tree id.name with
      | Some binding -> binding.is_exported <- true
      | None -> ())
  | ExportDefaultFunction { id = None; _ }
  | ExportDefaultClass { id = None; _ }
  | ExportDefaultExpression _ ->
      (* Anonymous default: add a *default* binding *)
      let binding =
        Scope.add_binding a.scope_tree "*default*"
          Scope.BDefaultExportExpression
      in
      binding.is_exported <- true

and visit_export_all _a (_decl : export_all) =
  () (* Re-export all — nothing to resolve locally *)

(* {1 Program Walking} *)

let visit_program a (program : Js_ast.program) =
  (* Enter strict mode if the program is marked strict (detected during parsing) *)
  if program.strict then enter_strict a;
  (* First pass: hoist function declarations and var declarations
     in the current scope (top-level hoisting) *)
  List.iter
    (fun stmt ->
      match stmt with
      | FunctionDeclaration { id = Some id; _ } ->
          let kind =
            Scope.BFunction { is_lexical = is_strict a; is_expression = false }
          in
          let binding = Scope.add_binding a.scope_tree id.name kind in
          binding.init_pos <- loc_to_pos id.loc
      | VariableDeclaration { kind = Var; declarations; _ } ->
          List.iter
            (fun (decl : declarator) ->
              add_pattern_bindings a Scope.BVar decl.id)
            declarations
      | _ -> ())
    program.body;
  (* Second pass: walk all statements *)
  List.iter (visit_statement a) program.body;
  if program.strict then exit_strict a

(* {1 Entry Point} *)

let analyze ?(module_ = false) (program : Js_ast.program) =
  let scope_tree =
    if module_ then Scope.create_module () else Scope.create_global ()
  in
  let a =
    {
      scope_tree;
      errors = [];
      strict_mode_depth = 0;
      labels = Hashtbl.create 4;
      label_depth = 0;
      breakable_depth = 0;
      iterable_depth = 0;
      function_stack = ref [];
      _in_parameters = false;
    }
  in
  visit_program a program;
  (* Finish the root scope *)
  let root = Scope.current_node a.scope_tree in
  Scope.finish_vm_scope_node a.scope_tree root.id 0;
  (* Final pass: assign local registers *)
  Scope.finish_vm_scope_tree a.scope_tree;
  { Scope.scope_tree = a.scope_tree; errors = List.rev a.errors }
