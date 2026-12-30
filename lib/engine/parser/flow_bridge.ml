(** Translates Flow_ast to Js_ast.

    Strips type annotations, normalizes Flow-specific quirks, and rejects
    non-ECMAScript constructs (enums, components, JSX). *)

open Engine_ast
open Js_ast
module FA = Flow_ast

let loc = Location.of_flow_loc

(** {1 Identifiers} *)

let conv_id
    ((id_loc, { FA.Identifier.name; _ }) : (Loc.t, Loc.t) FA.Identifier.t) :
    identifier =
  { loc = loc id_loc; name }

let conv_private_name
    ((pn_loc, { FA.PrivateName.name; _ }) : Loc.t FA.PrivateName.t) : identifier
    =
  { loc = loc pn_loc; name }

(** {1 Operators} *)

let conv_unary_op (op : FA.Expression.Unary.operator) : unary_op =
  match op with
  | FA.Expression.Unary.Plus -> UPlus
  | Minus -> UMinus
  | Not -> UNot
  | BitNot -> UBitNot
  | Typeof -> UTypeof
  | Void -> UVoid
  | Delete -> UDelete
  | Await -> assert false (* handled specially *)

let conv_binary_op (op : FA.Expression.Binary.operator) : binary_op =
  match op with
  | FA.Expression.Binary.Equal -> BEq
  | NotEqual -> BNeq
  | StrictEqual -> BStrictEq
  | StrictNotEqual -> BStrictNeq
  | LessThan -> BLt
  | LessThanEqual -> BLte
  | GreaterThan -> BGt
  | GreaterThanEqual -> BGte
  | LShift -> BLShift
  | RShift -> BRShift
  | RShift3 -> BURShift
  | Plus -> BAdd
  | Minus -> BSub
  | Mult -> BMul
  | Div -> BDiv
  | Mod -> BRem
  | Exp -> BExp
  | BitOr -> BBitOr
  | Xor -> BBitXor
  | BitAnd -> BBitAnd
  | In -> BIn
  | Instanceof -> BInstanceOf

let conv_logical_op (op : FA.Expression.Logical.operator) : logical_op =
  match op with
  | FA.Expression.Logical.Or -> LOr
  | And -> LAnd
  | NullishCoalesce -> LNullishCoalesce

let conv_assign_op (op : FA.Expression.Assignment.operator option) : assign_op =
  match op with
  | None -> AAssign
  | Some PlusAssign -> AAddAssign
  | Some MinusAssign -> ASubAssign
  | Some MultAssign -> AMulAssign
  | Some DivAssign -> ADivAssign
  | Some ModAssign -> ARemAssign
  | Some ExpAssign -> AExpAssign
  | Some LShiftAssign -> ALShiftAssign
  | Some RShiftAssign -> ARShiftAssign
  | Some RShift3Assign -> AURShiftAssign
  | Some BitAndAssign -> ABitAndAssign
  | Some BitOrAssign -> ABitOrAssign
  | Some BitXorAssign -> ABitXorAssign
  | Some AndAssign -> ALogicalAndAssign
  | Some OrAssign -> ALogicalOrAssign
  | Some NullishAssign -> ANullishCoalesceAssign

let conv_update_op (op : FA.Expression.Update.operator) : update_op =
  match op with
  | FA.Expression.Update.Increment -> UIncrement
  | Decrement -> UDecrement

let conv_var_kind (kind : FA.Variable.kind) : var_kind =
  match kind with FA.Variable.Var -> Var | Let -> Let | Const -> Const

(** {1 Property keys} *)

let rec conv_property_key
    (key : (Loc.t, Loc.t) FA.Expression.Object.Property.key) : property_key =
  match key with
  | FA.Expression.Object.Property.StringLiteral
      (k_loc, { FA.StringLiteral.value; _ }) ->
      PKStringLiteral { loc = loc k_loc; value }
  | NumberLiteral (k_loc, { FA.NumberLiteral.value; raw; _ }) ->
      PKNumberLiteral { loc = loc k_loc; value; raw }
  | BigIntLiteral (k_loc, { FA.BigIntLiteral.raw; _ }) ->
      PKBigIntLiteral { loc = loc k_loc; raw }
  | Identifier id -> PKIdentifier (conv_id id)
  | PrivateName pn -> PKPrivateName (conv_private_name pn)
  | Computed (_, { FA.ComputedKey.expression; _ }) ->
      PKComputed (conv_expression expression)

(** {1 Expressions} *)

and conv_expression ((expr_loc, expr) : (Loc.t, Loc.t) FA.Expression.t) :
    expression =
  let l = loc expr_loc in
  match expr with
  | FA.Expression.Identifier id -> Identifier (conv_id id)
  | StringLiteral { FA.StringLiteral.value; _ } ->
      Literal (LString { loc = l; value })
  | NumberLiteral { FA.NumberLiteral.value; raw; _ } ->
      Literal (LNumber { loc = l; value; raw })
  | BigIntLiteral { FA.BigIntLiteral.raw; _ } ->
      Literal (LBigInt { loc = l; raw })
  | BooleanLiteral { FA.BooleanLiteral.value; _ } ->
      Literal (LBoolean { loc = l; value })
  | NullLiteral _ -> Literal (LNull { loc = l })
  | RegExpLiteral { FA.RegExpLiteral.pattern; flags; _ } ->
      Literal (LRegExp { loc = l; pattern; flags })
  | This _ -> ThisExpression { loc = l }
  | Super _ ->
      (* Super is used contextually as callee in super() and object in super.x.
         We represent it as an identifier for simplicity. *)
      Identifier { loc = l; name = "super" }
  | TemplateLiteral tmpl -> TemplateLiteral (conv_template_literal l tmpl)
  | TaggedTemplate { FA.Expression.TaggedTemplate.tag; quasi = q_loc, q; _ } ->
      TaggedTemplate
        {
          loc = l;
          tag = conv_expression tag;
          quasi = conv_template_literal (loc q_loc) q;
        }
  | Array { FA.Expression.Array.elements; _ } ->
      ArrayExpression
        { loc = l; elements = List.map conv_array_element elements }
  | Object { FA.Expression.Object.properties; _ } ->
      ObjectExpression
        { loc = l; properties = List.map conv_object_property properties }
  | Function func ->
      let id = Option.map conv_id func.FA.Function.id in
      FunctionExpression { loc = l; id; func = conv_function func }
  | ArrowFunction func -> ArrowFunction { loc = l; func = conv_function func }
  | Class cls ->
      let id = Option.map conv_id cls.FA.Class.id in
      ClassExpression { loc = l; id; class_ = conv_class cls }
  | Unary
      { FA.Expression.Unary.operator = FA.Expression.Unary.Await; argument; _ }
    ->
      AwaitExpression { loc = l; argument = conv_expression argument }
  | Unary { FA.Expression.Unary.operator; argument; _ } ->
      UnaryExpression
        {
          loc = l;
          operator = conv_unary_op operator;
          argument = conv_expression argument;
        }
  | Binary { FA.Expression.Binary.operator; left; right; _ } ->
      BinaryExpression
        {
          loc = l;
          operator = conv_binary_op operator;
          left = conv_expression left;
          right = conv_expression right;
        }
  | Logical { FA.Expression.Logical.operator; left; right; _ } ->
      LogicalExpression
        {
          loc = l;
          operator = conv_logical_op operator;
          left = conv_expression left;
          right = conv_expression right;
        }
  | Assignment { FA.Expression.Assignment.operator; left; right; _ } ->
      AssignmentExpression
        {
          loc = l;
          operator = conv_assign_op operator;
          left = conv_pattern left;
          right = conv_expression right;
        }
  | Update { FA.Expression.Update.operator; argument; prefix; _ } ->
      UpdateExpression
        {
          loc = l;
          operator = conv_update_op operator;
          argument = conv_expression argument;
          prefix;
        }
  | Conditional { FA.Expression.Conditional.test; consequent; alternate; _ } ->
      ConditionalExpression
        {
          loc = l;
          test = conv_expression test;
          consequent = conv_expression consequent;
          alternate = conv_expression alternate;
        }
  | Call { FA.Expression.Call.callee; arguments; _ } ->
      let _, { FA.Expression.ArgList.arguments = args; _ } = arguments in
      CallExpression
        {
          loc = l;
          callee = conv_expression callee;
          arguments = List.map conv_argument args;
        }
  | New { FA.Expression.New.callee; arguments; _ } ->
      let args =
        match arguments with
        | Some (_, { FA.Expression.ArgList.arguments = args; _ }) ->
            List.map conv_argument args
        | None -> []
      in
      NewExpression
        { loc = l; callee = conv_expression callee; arguments = args }
  | Member member -> MemberExpression (conv_member l member)
  | OptionalCall { FA.Expression.OptionalCall.call; optional; _ } ->
      let _, { FA.Expression.ArgList.arguments = args; _ } =
        call.FA.Expression.Call.arguments
      in
      OptionalExpression
        {
          loc = l;
          expression =
            OptionalCallChain
              {
                loc = l;
                callee = conv_expression call.callee;
                arguments = List.map conv_argument args;
                optional;
              };
        }
  | OptionalMember { FA.Expression.OptionalMember.member; optional; _ } ->
      OptionalExpression
        {
          loc = l;
          expression =
            OptionalMemberChain
              {
                loc = l;
                object_ = conv_expression member.FA.Expression.Member._object;
                property = conv_member_property member.property;
                optional;
              };
        }
  | Sequence { FA.Expression.Sequence.expressions; _ } ->
      SequenceExpression
        { loc = l; expressions = List.map conv_expression expressions }
  | Yield { FA.Expression.Yield.argument; delegate; _ } ->
      YieldExpression
        { loc = l; argument = Option.map conv_expression argument; delegate }
  | Import { FA.Expression.Import.argument; _ } ->
      ImportExpression { loc = l; source = conv_expression argument }
  | MetaProperty { FA.Expression.MetaProperty.meta; property; _ } ->
      MetaProperty { loc = l; meta = conv_id meta; property = conv_id property }
  (* Flow type erasure: unwrap to inner expression *)
  | TypeCast { FA.Expression.TypeCast.expression; _ } ->
      conv_expression expression
  | AsExpression { FA.Expression.AsExpression.expression; _ } ->
      conv_expression expression
  | AsConstExpression { FA.Expression.AsConstExpression.expression; _ } ->
      conv_expression expression
  | TSSatisfies { FA.Expression.TSSatisfies.expression; _ } ->
      conv_expression expression
  (* Flow/JSX: reject *)
  | JSXElement _ -> failwith "JSX is not supported"
  | JSXFragment _ -> failwith "JSX fragments are not supported"
  | Match _ -> failwith "Flow match expressions are not supported"
  | ModuleRefLiteral _ -> failwith "Flow module ref literals are not supported"

(** {1 Template literals} *)

and conv_template_literal (l : Location.t)
    (tmpl : (Loc.t, Loc.t) FA.Expression.TemplateLiteral.t) : template_literal =
  let { FA.Expression.TemplateLiteral.quasis; expressions; _ } = tmpl in
  {
    loc = l;
    quasis = List.map conv_template_element quasis;
    expressions = List.map conv_expression expressions;
  }

and conv_template_element
    (el_loc, { FA.Expression.TemplateLiteral.Element.value; tail }) :
    template_element =
  { loc = loc el_loc; raw = value.raw; cooked = Some value.cooked; tail }

(** {1 Member access} *)

and conv_member (l : Location.t)
    (member : (Loc.t, Loc.t) FA.Expression.Member.t) : member_expression =
  {
    loc = l;
    object_ = conv_expression member.FA.Expression.Member._object;
    property = conv_member_property member.property;
  }

and conv_member_property (prop : (Loc.t, Loc.t) FA.Expression.Member.property) :
    member_property =
  match prop with
  | FA.Expression.Member.PropertyIdentifier id ->
      PropertyIdentifier (conv_id id)
  | PropertyPrivateName pn -> PropertyPrivateName (conv_private_name pn)
  | PropertyExpression expr -> PropertyExpression (conv_expression expr)

(** {1 Arguments} *)

and conv_argument (arg : (Loc.t, Loc.t) FA.Expression.expression_or_spread) :
    argument =
  match arg with
  | FA.Expression.Expression expr -> ArgExpression (conv_expression expr)
  | Spread (s_loc, { FA.Expression.SpreadElement.argument; _ }) ->
      ArgSpread { loc = loc s_loc; argument = conv_expression argument }

(** {1 Array elements} *)

and conv_array_element (el : (Loc.t, Loc.t) FA.Expression.Array.element) :
    array_element =
  match el with
  | FA.Expression.Array.Expression expr -> ArrayElement (conv_expression expr)
  | Spread (s_loc, { FA.Expression.SpreadElement.argument; _ }) ->
      ArraySpread { loc = loc s_loc; argument = conv_expression argument }
  | Hole _ -> ArrayHole

(** {1 Object properties} *)

and conv_object_property (prop : (Loc.t, Loc.t) FA.Expression.Object.property) :
    object_property =
  match prop with
  | FA.Expression.Object.Property (p_loc, p) ->
      conv_object_property_inner (loc p_loc) p
  | SpreadProperty (s_loc, { FA.Expression.Object.SpreadProperty.argument; _ })
    ->
      SpreadProperty { loc = loc s_loc; argument = conv_expression argument }

and conv_object_property_inner (l : Location.t)
    (prop : (Loc.t, Loc.t) FA.Expression.Object.Property.t') : object_property =
  match prop with
  | FA.Expression.Object.Property.Init { key; value; shorthand } ->
      let is_computed =
        match key with
        | FA.Expression.Object.Property.Computed _ -> true
        | _ -> false
      in
      ignore is_computed;
      InitProperty
        {
          loc = l;
          key = conv_property_key key;
          value = conv_expression value;
          shorthand;
        }
  | Method { key; value = f_loc, func; _ } ->
      let is_computed =
        match key with
        | FA.Expression.Object.Property.Computed _ -> true
        | _ -> false
      in
      ignore f_loc;
      MethodProperty
        {
          loc = l;
          key = conv_property_key key;
          value = conv_function func;
          kind = PMMethod;
          is_computed;
        }
  | Get { key; value = f_loc, func; _ } ->
      let is_computed =
        match key with
        | FA.Expression.Object.Property.Computed _ -> true
        | _ -> false
      in
      ignore f_loc;
      MethodProperty
        {
          loc = l;
          key = conv_property_key key;
          value = conv_function func;
          kind = PMGet;
          is_computed;
        }
  | Set { key; value = f_loc, func; _ } ->
      let is_computed =
        match key with
        | FA.Expression.Object.Property.Computed _ -> true
        | _ -> false
      in
      ignore f_loc;
      MethodProperty
        {
          loc = l;
          key = conv_property_key key;
          value = conv_function func;
          kind = PMSet;
          is_computed;
        }

(** {1 Patterns} *)

and conv_pattern ((pat_loc, pat) : (Loc.t, Loc.t) FA.Pattern.t) : pattern =
  match pat with
  | FA.Pattern.Identifier { FA.Pattern.Identifier.name; _ } ->
      IdentifierPattern (conv_id name)
  | Object { FA.Pattern.Object.properties; _ } ->
      ObjectPattern
        {
          loc = loc pat_loc;
          properties = List.map conv_object_pattern_property properties;
        }
  | Array { FA.Pattern.Array.elements; _ } ->
      ArrayPattern
        {
          loc = loc pat_loc;
          elements = List.map conv_array_pattern_element elements;
        }
  | Expression (expr_loc, FA.Expression.Member member) ->
      MemberPattern (conv_member (loc expr_loc) member)
  | Expression expr -> ExpressionPattern (conv_expression expr)

and conv_object_pattern_property
    (prop : (Loc.t, Loc.t) FA.Pattern.Object.property) : object_pattern_property
    =
  match prop with
  | FA.Pattern.Object.Property
      (p_loc, { FA.Pattern.Object.Property.key; pattern; default; shorthand })
    ->
      let value = conv_pattern pattern in
      let value =
        match default with
        | Some default_expr ->
            AssignmentPattern
              {
                loc = loc p_loc;
                left = value;
                right = conv_expression default_expr;
              }
        | None -> value
      in
      PatternProperty
        { loc = loc p_loc; key = conv_object_pattern_key key; value; shorthand }
  | RestElement (r_loc, { FA.Pattern.RestElement.argument; _ }) ->
      PatternRestProperty { loc = loc r_loc; argument = conv_pattern argument }

and conv_object_pattern_key
    (key : (Loc.t, Loc.t) FA.Pattern.Object.Property.key) : property_key =
  match key with
  | FA.Pattern.Object.Property.StringLiteral
      (k_loc, { FA.StringLiteral.value; _ }) ->
      PKStringLiteral { loc = loc k_loc; value }
  | NumberLiteral (k_loc, { FA.NumberLiteral.value; raw; _ }) ->
      PKNumberLiteral { loc = loc k_loc; value; raw }
  | BigIntLiteral (k_loc, { FA.BigIntLiteral.raw; _ }) ->
      PKBigIntLiteral { loc = loc k_loc; raw }
  | Identifier id -> PKIdentifier (conv_id id)
  | Computed (_, { FA.ComputedKey.expression; _ }) ->
      PKComputed (conv_expression expression)

and conv_array_pattern_element (el : (Loc.t, Loc.t) FA.Pattern.Array.element) :
    array_pattern_element =
  match el with
  | FA.Pattern.Array.Element
      (el_loc, { FA.Pattern.Array.Element.argument; default }) ->
      let pat = conv_pattern argument in
      let default_expr = Option.map conv_expression default in
      PatternElement { loc = loc el_loc; pattern = pat; default = default_expr }
  | RestElement (r_loc, { FA.Pattern.RestElement.argument; _ }) ->
      PatternRestElement { loc = loc r_loc; argument = conv_pattern argument }
  | Hole _ -> PatternHole

(** {1 Functions} *)

and conv_function (func : (Loc.t, Loc.t) FA.Function.t) : function_ =
  let _, { FA.Function.Params.params; rest; this_ = _; _ } = func.params in
  {
    params = List.map conv_function_param params;
    rest_param = Option.map conv_rest_param rest;
    body = conv_function_body func.body;
    is_async = func.async;
    is_generator = func.generator;
  }

and conv_function_param
    ((p_loc, { FA.Function.Param.argument; default }) :
      (Loc.t, Loc.t) FA.Function.Param.t) : function_param =
  {
    loc = loc p_loc;
    pattern = conv_pattern argument;
    default = Option.map conv_expression default;
  }

and conv_rest_param
    ((r_loc, { FA.Function.RestParam.argument; _ }) :
      (Loc.t, Loc.t) FA.Function.RestParam.t) : function_rest_param =
  { loc = loc r_loc; argument = conv_pattern argument }

and conv_function_body (body : (Loc.t, Loc.t) FA.Function.body) : function_body
    =
  match body with
  | FA.Function.BodyBlock (b_loc, { FA.Statement.Block.body = stmts; _ }) ->
      let directives = extract_directives stmts in
      FunctionBlockBody
        { loc = loc b_loc; body = List.map conv_statement stmts; directives }
  | BodyExpression expr -> FunctionExpressionBody (conv_expression expr)

(** Extract directive strings from leading expression statements. *)
and extract_directives (stmts : (Loc.t, Loc.t) FA.Statement.t list) :
    string list =
  let rec aux acc = function
    | ( _,
        FA.Statement.Expression
          { FA.Statement.Expression.directive = Some d; _ } )
      :: rest ->
        aux (d :: acc) rest
    | _ -> List.rev acc
  in
  aux [] stmts

(** {1 Classes} *)

and conv_class (cls : (Loc.t, Loc.t) FA.Class.t) : class_ =
  let body_loc, { FA.Class.Body.body; _ } = cls.body in
  let super_class =
    match cls.extends with
    | Some (_, { FA.Class.Extends.expr; _ }) -> Some (conv_expression expr)
    | None -> None
  in
  {
    loc = loc body_loc;
    super_class;
    body = List.filter_map conv_class_element body;
  }

and conv_class_element (el : (Loc.t, Loc.t) FA.Class.Body.element) :
    class_element option =
  match el with
  | FA.Class.Body.Method (m_loc, meth) ->
      let key = conv_property_key meth.FA.Class.Method.key in
      let is_private =
        match meth.key with
        | FA.Expression.Object.Property.PrivateName _ -> true
        | _ -> false
      in
      let is_computed =
        match meth.key with
        | FA.Expression.Object.Property.Computed _ -> true
        | _ -> false
      in
      let kind =
        match meth.kind with
        | FA.Class.Method.Constructor -> ConstructorKind
        | Method -> MethodKind
        | Get -> GetterKind
        | Set -> SetterKind
      in
      let _, func = meth.value in
      Some
        (ClassMethod
           {
             loc = loc m_loc;
             key;
             value = conv_function func;
             kind;
             is_static = meth.static;
             is_computed;
             is_private;
           })
  | Property (p_loc, prop) ->
      let key = conv_property_key prop.FA.Class.Property.key in
      let is_private =
        match prop.key with
        | FA.Expression.Object.Property.PrivateName _ -> true
        | _ -> false
      in
      let is_computed =
        match prop.key with
        | FA.Expression.Object.Property.Computed _ -> true
        | _ -> false
      in
      let value =
        match prop.value with
        | FA.Class.Property.Initialized expr -> Some (conv_expression expr)
        | Declared | Uninitialized -> None
      in
      Some
        (ClassProperty
           {
             loc = loc p_loc;
             key;
             value;
             is_static = prop.static;
             is_computed;
             is_private;
           })
  | PrivateField (pf_loc, pf) ->
      let pn_loc, { FA.PrivateName.name; _ } = pf.FA.Class.PrivateField.key in
      let value =
        match pf.value with
        | FA.Class.Property.Initialized expr -> Some (conv_expression expr)
        | Declared | Uninitialized -> None
      in
      Some
        (ClassProperty
           {
             loc = loc pf_loc;
             key = PKPrivateName { loc = loc pn_loc; name };
             value;
             is_static = pf.static;
             is_computed = false;
             is_private = true;
           })

(** {1 Statements} *)

and conv_statement ((stmt_loc, stmt) : (Loc.t, Loc.t) FA.Statement.t) :
    statement =
  let l = loc stmt_loc in
  match stmt with
  | FA.Statement.Block { FA.Statement.Block.body; _ } ->
      BlockStatement { loc = l; body = List.map conv_statement body }
  | Break { FA.Statement.Break.label; _ } ->
      BreakStatement { loc = l; label = Option.map conv_id label }
  | Continue { FA.Statement.Continue.label; _ } ->
      ContinueStatement { loc = l; label = Option.map conv_id label }
  | Debugger _ -> DebuggerStatement { loc = l }
  | DoWhile { FA.Statement.DoWhile.body; test; _ } ->
      DoWhileStatement
        { loc = l; body = conv_statement body; test = conv_expression test }
  | Empty _ -> EmptyStatement { loc = l }
  | Expression { FA.Statement.Expression.expression; _ } ->
      ExpressionStatement { loc = l; expression = conv_expression expression }
  | For { FA.Statement.For.init; test; update; body; _ } ->
      ForStatement
        {
          loc = l;
          init = Option.map conv_for_init init;
          test = Option.map conv_expression test;
          update = Option.map conv_expression update;
          body = conv_statement body;
        }
  | ForIn { FA.Statement.ForIn.left; right; body; _ } ->
      ForInStatement
        {
          loc = l;
          left = conv_for_left_in left;
          right = conv_expression right;
          body = conv_statement body;
        }
  | ForOf { FA.Statement.ForOf.left; right; body; await; _ } ->
      ForOfStatement
        {
          loc = l;
          left = conv_for_left_of left;
          right = conv_expression right;
          body = conv_statement body;
          await;
        }
  | FunctionDeclaration func ->
      let id = Option.map conv_id func.FA.Function.id in
      FunctionDeclaration { loc = l; id; func = conv_function func }
  | If { FA.Statement.If.test; consequent; alternate; _ } ->
      IfStatement
        {
          loc = l;
          test = conv_expression test;
          consequent = conv_statement consequent;
          alternate =
            Option.map
              (fun (_, { FA.Statement.If.Alternate.body; _ }) ->
                conv_statement body)
              alternate;
        }
  | Labeled { FA.Statement.Labeled.label; body; _ } ->
      LabeledStatement
        { loc = l; label = conv_id label; body = conv_statement body }
  | Return { FA.Statement.Return.argument; _ } ->
      ReturnStatement
        { loc = l; argument = Option.map conv_expression argument }
  | Switch { FA.Statement.Switch.discriminant; cases; _ } ->
      SwitchStatement
        {
          loc = l;
          discriminant = conv_expression discriminant;
          cases = List.map conv_switch_case cases;
        }
  | Throw { FA.Statement.Throw.argument; _ } ->
      ThrowStatement { loc = l; argument = conv_expression argument }
  | Try { FA.Statement.Try.block = b_loc, block; handler; finalizer; _ } ->
      TryStatement
        {
          loc = l;
          block =
            BlockStatement
              {
                loc = loc b_loc;
                body = List.map conv_statement block.FA.Statement.Block.body;
              };
          handler = Option.map conv_catch_clause handler;
          finalizer =
            Option.map
              (fun (f_loc, f) ->
                BlockStatement
                  {
                    loc = loc f_loc;
                    body = List.map conv_statement f.FA.Statement.Block.body;
                  })
              finalizer;
        }
  | VariableDeclaration
      { FA.Statement.VariableDeclaration.declarations; kind; _ } ->
      VariableDeclaration
        {
          loc = l;
          kind = conv_var_kind kind;
          declarations = List.map conv_declarator declarations;
        }
  | While { FA.Statement.While.test; body; _ } ->
      WhileStatement
        { loc = l; test = conv_expression test; body = conv_statement body }
  | With { FA.Statement.With._object; body; _ } ->
      WithStatement
        {
          loc = l;
          object_ = conv_expression _object;
          body = conv_statement body;
        }
  | ClassDeclaration cls ->
      let id = Option.map conv_id cls.FA.Class.id in
      ClassDeclaration { loc = l; id; class_ = conv_class cls }
  | ImportDeclaration import ->
      ImportDeclaration (conv_import_declaration l import)
  | ExportNamedDeclaration export -> (
      (* Check for ExportBatchSpecifier → ExportAllDeclaration *)
      match export.FA.Statement.ExportNamedDeclaration.specifiers with
      | Some (ExportBatchSpecifier (_, exported_opt)) -> (
          match export.FA.Statement.ExportNamedDeclaration.source with
          | Some (src_loc, { FA.StringLiteral.value; _ }) ->
              ExportAllDeclaration
                {
                  loc = l;
                  source = { loc = loc src_loc; value };
                  exported = Option.map conv_id exported_opt;
                }
          | None ->
              (* export * without source is invalid, treat as empty *)
              ExportNamedDeclaration (conv_export_named l export))
      | _ -> ExportNamedDeclaration (conv_export_named l export))
  | ExportDefaultDeclaration export ->
      ExportDefaultDeclaration (conv_export_default l export)
  (* Flow-only: skip type declarations *)
  | TypeAlias _ | OpaqueType _ | InterfaceDeclaration _ | DeclareClass _
  | DeclareComponent _ | DeclareEnum _ | DeclareExportDeclaration _
  | DeclareFunction _ | DeclareInterface _ | DeclareModule _
  | DeclareModuleExports _ | DeclareNamespace _ | DeclareTypeAlias _
  | DeclareOpaqueType _ | DeclareVariable _ ->
      EmptyStatement { loc = l }
  (* Flow-only: reject *)
  | EnumDeclaration _ -> failwith "Flow enum declarations are not supported"
  | ComponentDeclaration _ ->
      failwith "Flow component declarations are not supported"
  | Match _ -> failwith "Flow match statements are not supported"

(** {1 For-loop helpers} *)

and conv_for_init (init : (Loc.t, Loc.t) FA.Statement.For.init) : for_init =
  match init with
  | FA.Statement.For.InitDeclaration
      (d_loc, { FA.Statement.VariableDeclaration.declarations; kind; _ }) ->
      ForInitDeclaration
        {
          loc = loc d_loc;
          kind = conv_var_kind kind;
          declarations = List.map conv_declarator declarations;
        }
  | InitExpression expr -> ForInitExpression (conv_expression expr)

and conv_for_left_in (left : (Loc.t, Loc.t) FA.Statement.ForIn.left) : for_left
    =
  match left with
  | FA.Statement.ForIn.LeftDeclaration
      (d_loc, { FA.Statement.VariableDeclaration.declarations; kind; _ }) ->
      let decl = List.hd declarations in
      let _, { FA.Statement.VariableDeclaration.Declarator.id; _ } = decl in
      ForLeftDeclaration
        { loc = loc d_loc; kind = conv_var_kind kind; id = conv_pattern id }
  | LeftPattern pat -> ForLeftPattern (conv_pattern pat)

and conv_for_left_of (left : (Loc.t, Loc.t) FA.Statement.ForOf.left) : for_left
    =
  match left with
  | FA.Statement.ForOf.LeftDeclaration
      (d_loc, { FA.Statement.VariableDeclaration.declarations; kind; _ }) ->
      let decl = List.hd declarations in
      let _, { FA.Statement.VariableDeclaration.Declarator.id; _ } = decl in
      ForLeftDeclaration
        { loc = loc d_loc; kind = conv_var_kind kind; id = conv_pattern id }
  | LeftPattern pat -> ForLeftPattern (conv_pattern pat)

and conv_declarator
    ((d_loc, { FA.Statement.VariableDeclaration.Declarator.id; init }) :
      (Loc.t, Loc.t) FA.Statement.VariableDeclaration.Declarator.t) : declarator
    =
  {
    loc = loc d_loc;
    id = conv_pattern id;
    init = Option.map conv_expression init;
  }

(** {1 Switch/Catch} *)

and conv_switch_case
    ((c_loc, { FA.Statement.Switch.Case.test; consequent; _ }) :
      (Loc.t, Loc.t) FA.Statement.Switch.Case.t) : switch_case =
  {
    loc = loc c_loc;
    test = Option.map conv_expression test;
    consequent = List.map conv_statement consequent;
  }

and conv_catch_clause
    ((cc_loc, { FA.Statement.Try.CatchClause.param; body = b_loc, block; _ }) :
      (Loc.t, Loc.t) FA.Statement.Try.CatchClause.t) : catch_clause =
  {
    loc = loc cc_loc;
    param = Option.map conv_pattern param;
    body =
      BlockStatement
        {
          loc = loc b_loc;
          body = List.map conv_statement block.FA.Statement.Block.body;
        };
  }

(** {1 Import/Export} *)

and conv_import_declaration (l : Location.t)
    (import : (Loc.t, Loc.t) FA.Statement.ImportDeclaration.t) :
    import_declaration =
  let {
    FA.Statement.ImportDeclaration.import_kind;
    source = src_loc, { FA.StringLiteral.value = src_value; _ };
    default;
    specifiers;
    _;
  } =
    import
  in
  let import_kind =
    match import_kind with
    | FA.Statement.ImportDeclaration.ImportValue -> ImportValue
    | ImportType -> ImportType
    | ImportTypeof -> ImportTypeof
  in
  let source = { loc = loc src_loc; value = src_value } in
  (* Build specifier list *)
  let specs = ref [] in
  (* Default import *)
  (match default with
  | Some { FA.Statement.ImportDeclaration.identifier; _ } ->
      let id = conv_id identifier in
      specs := ImportDefault { loc = id.loc; local = id } :: !specs
  | None -> ());
  (* Named/namespace specifiers *)
  (match specifiers with
  | Some (FA.Statement.ImportDeclaration.ImportNamespaceSpecifier (ns_loc, id))
    ->
      specs :=
        ImportNamespace { loc = loc ns_loc; local = conv_id id } :: !specs
  | Some (ImportNamedSpecifiers named_list) ->
      List.iter
        (fun { FA.Statement.ImportDeclaration.remote; local; kind = _; _ } ->
          let remote_id = conv_id remote in
          match local with
          | Some local_id ->
              specs :=
                ImportNamed
                  {
                    loc = remote_id.loc;
                    local = conv_id local_id;
                    imported = Some remote_id;
                  }
                :: !specs
          | None ->
              specs :=
                ImportNamed
                  { loc = remote_id.loc; local = remote_id; imported = None }
                :: !specs)
        named_list
  | None -> ());
  { loc = l; specifiers = List.rev !specs; source; import_kind }

and conv_export_named (l : Location.t)
    (export : (Loc.t, Loc.t) FA.Statement.ExportNamedDeclaration.t) :
    export_named =
  let { FA.Statement.ExportNamedDeclaration.declaration; specifiers; source; _ }
      =
    export
  in
  let source =
    Option.map
      (fun (src_loc, { FA.StringLiteral.value; _ }) ->
        { loc = loc src_loc; value })
      source
  in
  let specifiers =
    match specifiers with
    | Some (FA.Statement.ExportNamedDeclaration.ExportSpecifiers specs) ->
        List.map
          (fun ( s_loc,
                 {
                   FA.Statement.ExportNamedDeclaration.ExportSpecifier.local;
                   exported;
                   _;
                 } ) ->
            {
              loc = loc s_loc;
              local = conv_id local;
              exported = Option.map conv_id exported;
            })
          specs
    | Some (ExportBatchSpecifier _) ->
        [] (* This becomes ExportAll, handled at call site *)
    | None -> []
  in
  {
    loc = l;
    declaration = Option.map conv_statement declaration;
    specifiers;
    source;
  }

and conv_export_default (l : Location.t)
    (export : (Loc.t, Loc.t) FA.Statement.ExportDefaultDeclaration.t) :
    export_default =
  let { FA.Statement.ExportDefaultDeclaration.declaration; _ } = export in
  let decl =
    match declaration with
    | FA.Statement.ExportDefaultDeclaration.Declaration
        (stmt_loc, FA.Statement.FunctionDeclaration func) ->
        let id = Option.map conv_id func.FA.Function.id in
        ExportDefaultFunction
          { loc = loc stmt_loc; id; func = conv_function func }
    | Declaration (stmt_loc, FA.Statement.ClassDeclaration cls) ->
        let id = Option.map conv_id cls.FA.Class.id in
        ExportDefaultClass { loc = loc stmt_loc; id; class_ = conv_class cls }
    | Declaration stmt -> (
        (* Other declaration types -- convert to expression if possible *)
        let s = conv_statement stmt in
        match s with
        | ExpressionStatement { expression; _ } ->
            ExportDefaultExpression expression
        | _ ->
            ExportDefaultExpression (Identifier { loc = l; name = "undefined" })
        )
    | Expression expr -> ExportDefaultExpression (conv_expression expr)
  in
  { loc = l; declaration = decl }

(** {1 Program} *)

let translate
    ((prog_loc, { FA.Program.statements; _ }) : (Loc.t, Loc.t) FA.Program.t) :
    program =
  let body = List.map conv_statement statements in
  let strict =
    match statements with
    | ( _,
        FA.Statement.Expression
          { FA.Statement.Expression.directive = Some "use strict"; _ } )
      :: _ ->
        true
    | _ -> false
  in
  { loc = loc prog_loc; body; strict }

type parse_error = { loc : Location.t; message : string }

let translate_with_errors (program : (Loc.t, Loc.t) FA.Program.t)
    (errors : (Loc.t * Parse_error.t) list) :
    (Js_ast.program, parse_error list) result =
  match errors with
  | [] -> Ok (translate program)
  | errs ->
      let parse_errors =
        List.map
          (fun (err_loc, err) ->
            { loc = loc err_loc; message = Parse_error.PP.error err })
          errs
      in
      Error parse_errors
