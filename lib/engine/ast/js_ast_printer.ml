(** Pretty-printer for the internal JavaScript AST.

    Produces a readable tree-format output for debugging and snapshot tests. *)

open Js_ast

let indent_str n = String.make (n * 2) ' '

let loc_s (l : Location.t) =
  Printf.sprintf "%d:%d-%d:%d" l.start.line l.start.column l.end_.line
    l.end_.column

(** {1 Operators} *)

let unary_op_s = function
  | UPlus -> "+"
  | UMinus -> "-"
  | UNot -> "!"
  | UBitNot -> "~"
  | UTypeof -> "typeof"
  | UVoid -> "void"
  | UDelete -> "delete"

let binary_op_s = function
  | BAdd -> "+"
  | BSub -> "-"
  | BMul -> "*"
  | BDiv -> "/"
  | BRem -> "%"
  | BExp -> "**"
  | BEq -> "=="
  | BNeq -> "!="
  | BStrictEq -> "==="
  | BStrictNeq -> "!=="
  | BLt -> "<"
  | BLte -> "<="
  | BGt -> ">"
  | BGte -> ">="
  | BLShift -> "<<"
  | BRShift -> ">>"
  | BURShift -> ">>>"
  | BBitAnd -> "&"
  | BBitOr -> "|"
  | BBitXor -> "^"
  | BIn -> "in"
  | BInstanceOf -> "instanceof"

let logical_op_s = function
  | LAnd -> "&&"
  | LOr -> "||"
  | LNullishCoalesce -> "??"

let assign_op_s = function
  | AAssign -> "="
  | AAddAssign -> "+="
  | ASubAssign -> "-="
  | AMulAssign -> "*="
  | ADivAssign -> "/="
  | ARemAssign -> "%="
  | AExpAssign -> "**="
  | ALShiftAssign -> "<<="
  | ARShiftAssign -> ">>="
  | AURShiftAssign -> ">>>="
  | ABitAndAssign -> "&="
  | ABitOrAssign -> "|="
  | ABitXorAssign -> "^="
  | ALogicalAndAssign -> "&&="
  | ALogicalOrAssign -> "||="
  | ANullishCoalesceAssign -> "??="

let update_op_s = function UIncrement -> "++" | UDecrement -> "--"
let var_kind_s = function Var -> "var" | Let -> "let" | Const -> "const"

(** {1 Buffer-based output} *)

let buf = Buffer.create 4096

let pr indent s =
  Buffer.add_string buf (indent_str indent);
  Buffer.add_string buf s;
  Buffer.add_char buf '\n'

let prf indent fmt = Printf.ksprintf (pr indent) fmt

(** {1 Main printer} *)

let rec pp_program indent (p : program) =
  prf indent "Program [%s] strict=%b" (loc_s p.loc) p.strict;
  List.iter (pp_statement (indent + 1)) p.body

and pp_statement indent = function
  | ExpressionStatement { loc; expression } ->
      prf indent "ExpressionStatement [%s]" (loc_s loc);
      pp_expression (indent + 1) expression
  | BlockStatement { loc; body } ->
      prf indent "BlockStatement [%s]" (loc_s loc);
      List.iter (pp_statement (indent + 1)) body
  | VariableDeclaration { loc; kind; declarations } ->
      prf indent "VariableDeclaration [%s] %s" (loc_s loc) (var_kind_s kind);
      List.iter (pp_declarator (indent + 1)) declarations
  | FunctionDeclaration { loc; id; func } ->
      prf indent "FunctionDeclaration [%s] %s" (loc_s loc)
        (match id with Some id -> id.name | None -> "<anonymous>");
      pp_function (indent + 1) func
  | ClassDeclaration { loc; id; class_ } ->
      prf indent "ClassDeclaration [%s] %s" (loc_s loc)
        (match id with Some id -> id.name | None -> "<anonymous>");
      pp_class (indent + 1) class_
  | ReturnStatement { loc; argument } ->
      prf indent "ReturnStatement [%s]" (loc_s loc);
      Option.iter (pp_expression (indent + 1)) argument
  | IfStatement { loc; test; consequent; alternate } ->
      prf indent "IfStatement [%s]" (loc_s loc);
      prf (indent + 1) "test:";
      pp_expression (indent + 2) test;
      prf (indent + 1) "consequent:";
      pp_statement (indent + 2) consequent;
      Option.iter
        (fun alt ->
          prf (indent + 1) "alternate:";
          pp_statement (indent + 2) alt)
        alternate
  | SwitchStatement { loc; discriminant; cases } ->
      prf indent "SwitchStatement [%s]" (loc_s loc);
      prf (indent + 1) "discriminant:";
      pp_expression (indent + 2) discriminant;
      List.iter (pp_switch_case (indent + 1)) cases
  | WhileStatement { loc; test; body } ->
      prf indent "WhileStatement [%s]" (loc_s loc);
      prf (indent + 1) "test:";
      pp_expression (indent + 2) test;
      prf (indent + 1) "body:";
      pp_statement (indent + 2) body
  | DoWhileStatement { loc; body; test } ->
      prf indent "DoWhileStatement [%s]" (loc_s loc);
      prf (indent + 1) "body:";
      pp_statement (indent + 2) body;
      prf (indent + 1) "test:";
      pp_expression (indent + 2) test
  | ForStatement { loc; init; test; update; body } ->
      prf indent "ForStatement [%s]" (loc_s loc);
      Option.iter
        (fun i ->
          prf (indent + 1) "init:";
          pp_for_init (indent + 2) i)
        init;
      Option.iter
        (fun t ->
          prf (indent + 1) "test:";
          pp_expression (indent + 2) t)
        test;
      Option.iter
        (fun u ->
          prf (indent + 1) "update:";
          pp_expression (indent + 2) u)
        update;
      prf (indent + 1) "body:";
      pp_statement (indent + 2) body
  | ForInStatement { loc; left; right; body } ->
      prf indent "ForInStatement [%s]" (loc_s loc);
      prf (indent + 1) "left:";
      pp_for_left (indent + 2) left;
      prf (indent + 1) "right:";
      pp_expression (indent + 2) right;
      prf (indent + 1) "body:";
      pp_statement (indent + 2) body
  | ForOfStatement { loc; left; right; body; await } ->
      prf indent "ForOfStatement [%s] await=%b" (loc_s loc) await;
      prf (indent + 1) "left:";
      pp_for_left (indent + 2) left;
      prf (indent + 1) "right:";
      pp_expression (indent + 2) right;
      prf (indent + 1) "body:";
      pp_statement (indent + 2) body
  | TryStatement { loc; block; handler; finalizer } ->
      prf indent "TryStatement [%s]" (loc_s loc);
      prf (indent + 1) "block:";
      pp_statement (indent + 2) block;
      Option.iter
        (fun h ->
          prf (indent + 1) "handler:";
          pp_catch_clause (indent + 2) h)
        handler;
      Option.iter
        (fun f ->
          prf (indent + 1) "finalizer:";
          pp_statement (indent + 2) f)
        finalizer
  | ThrowStatement { loc; argument } ->
      prf indent "ThrowStatement [%s]" (loc_s loc);
      pp_expression (indent + 1) argument
  | BreakStatement { loc; label } ->
      prf indent "BreakStatement [%s]%s" (loc_s loc)
        (match label with Some l -> " " ^ l.name | None -> "")
  | ContinueStatement { loc; label } ->
      prf indent "ContinueStatement [%s]%s" (loc_s loc)
        (match label with Some l -> " " ^ l.name | None -> "")
  | LabeledStatement { loc; label; body } ->
      prf indent "LabeledStatement [%s] %s" (loc_s loc) label.name;
      pp_statement (indent + 1) body
  | WithStatement { loc; object_; body } ->
      prf indent "WithStatement [%s]" (loc_s loc);
      pp_expression (indent + 1) object_;
      pp_statement (indent + 1) body
  | DebuggerStatement { loc } -> prf indent "DebuggerStatement [%s]" (loc_s loc)
  | EmptyStatement { loc } -> prf indent "EmptyStatement [%s]" (loc_s loc)
  | ImportDeclaration import -> pp_import indent import
  | ExportNamedDeclaration export -> pp_export_named indent export
  | ExportDefaultDeclaration export -> pp_export_default indent export
  | ExportAllDeclaration export -> pp_export_all indent export

and pp_expression indent = function
  | Identifier { loc; name } -> prf indent "Identifier [%s] %s" (loc_s loc) name
  | Literal lit -> pp_literal indent lit
  | TemplateLiteral tmpl -> pp_template_literal indent tmpl
  | TaggedTemplate { loc; tag; quasi } ->
      prf indent "TaggedTemplate [%s]" (loc_s loc);
      prf (indent + 1) "tag:";
      pp_expression (indent + 2) tag;
      prf (indent + 1) "quasi:";
      pp_template_literal (indent + 2) quasi
  | ThisExpression { loc } -> prf indent "ThisExpression [%s]" (loc_s loc)
  | ArrayExpression { loc; elements } ->
      prf indent "ArrayExpression [%s]" (loc_s loc);
      List.iter (pp_array_element (indent + 1)) elements
  | ObjectExpression { loc; properties } ->
      prf indent "ObjectExpression [%s]" (loc_s loc);
      List.iter (pp_object_property (indent + 1)) properties
  | FunctionExpression { loc; id; func } ->
      prf indent "FunctionExpression [%s] %s" (loc_s loc)
        (match id with Some id -> id.name | None -> "<anonymous>");
      pp_function (indent + 1) func
  | ArrowFunction { loc; func } ->
      prf indent "ArrowFunction [%s]" (loc_s loc);
      pp_function (indent + 1) func
  | ClassExpression { loc; id; class_ } ->
      prf indent "ClassExpression [%s] %s" (loc_s loc)
        (match id with Some id -> id.name | None -> "<anonymous>");
      pp_class (indent + 1) class_
  | UnaryExpression { loc; operator; argument } ->
      prf indent "UnaryExpression [%s] %s" (loc_s loc) (unary_op_s operator);
      pp_expression (indent + 1) argument
  | BinaryExpression { loc; operator; left; right } ->
      prf indent "BinaryExpression [%s] %s" (loc_s loc) (binary_op_s operator);
      pp_expression (indent + 1) left;
      pp_expression (indent + 1) right
  | LogicalExpression { loc; operator; left; right } ->
      prf indent "LogicalExpression [%s] %s" (loc_s loc) (logical_op_s operator);
      pp_expression (indent + 1) left;
      pp_expression (indent + 1) right
  | AssignmentExpression { loc; operator; left; right } ->
      prf indent "AssignmentExpression [%s] %s" (loc_s loc)
        (assign_op_s operator);
      pp_pattern (indent + 1) left;
      pp_expression (indent + 1) right
  | UpdateExpression { loc; operator; argument; prefix } ->
      prf indent "UpdateExpression [%s] %s prefix=%b" (loc_s loc)
        (update_op_s operator) prefix;
      pp_expression (indent + 1) argument
  | ConditionalExpression { loc; test; consequent; alternate } ->
      prf indent "ConditionalExpression [%s]" (loc_s loc);
      pp_expression (indent + 1) test;
      pp_expression (indent + 1) consequent;
      pp_expression (indent + 1) alternate
  | CallExpression { loc; callee; arguments } ->
      prf indent "CallExpression [%s]" (loc_s loc);
      prf (indent + 1) "callee:";
      pp_expression (indent + 2) callee;
      if arguments <> [] then (
        prf (indent + 1) "arguments:";
        List.iter (pp_argument (indent + 2)) arguments)
  | NewExpression { loc; callee; arguments } ->
      prf indent "NewExpression [%s]" (loc_s loc);
      prf (indent + 1) "callee:";
      pp_expression (indent + 2) callee;
      if arguments <> [] then (
        prf (indent + 1) "arguments:";
        List.iter (pp_argument (indent + 2)) arguments)
  | MemberExpression { loc; object_; property } ->
      prf indent "MemberExpression [%s]" (loc_s loc);
      pp_expression (indent + 1) object_;
      pp_member_property (indent + 1) property
  | OptionalExpression { loc; expression = chain } ->
      prf indent "OptionalExpression [%s]" (loc_s loc);
      pp_optional_chain (indent + 1) chain
  | SequenceExpression { loc; expressions } ->
      prf indent "SequenceExpression [%s]" (loc_s loc);
      List.iter (pp_expression (indent + 1)) expressions
  | YieldExpression { loc; argument; delegate } ->
      prf indent "YieldExpression [%s] delegate=%b" (loc_s loc) delegate;
      Option.iter (pp_expression (indent + 1)) argument
  | AwaitExpression { loc; argument } ->
      prf indent "AwaitExpression [%s]" (loc_s loc);
      pp_expression (indent + 1) argument
  | MetaProperty { loc; meta; property } ->
      prf indent "MetaProperty [%s] %s.%s" (loc_s loc) meta.name property.name
  | ImportExpression { loc; source } ->
      prf indent "ImportExpression [%s]" (loc_s loc);
      pp_expression (indent + 1) source

and pp_literal indent = function
  | LNull { loc } -> prf indent "NullLiteral [%s]" (loc_s loc)
  | LBoolean { loc; value } ->
      prf indent "BooleanLiteral [%s] %b" (loc_s loc) value
  | LNumber { loc; value; raw } ->
      prf indent "NumberLiteral [%s] %s (%g)" (loc_s loc) raw value
  | LString { loc; value } ->
      prf indent "StringLiteral [%s] %S" (loc_s loc) value
  | LBigInt { loc; raw } -> prf indent "BigIntLiteral [%s] %s" (loc_s loc) raw
  | LRegExp { loc; pattern; flags } ->
      prf indent "RegExpLiteral [%s] /%s/%s" (loc_s loc) pattern flags

and pp_template_literal indent { loc; quasis; expressions } =
  prf indent "TemplateLiteral [%s]" (loc_s loc);
  List.iter
    (fun q ->
      prf (indent + 1) "quasi: raw=%S cooked=%s tail=%b" q.raw
        (match q.cooked with
        | Some c -> Printf.sprintf "%S" c
        | None -> "<none>")
        q.tail)
    quasis;
  List.iter
    (fun e ->
      prf (indent + 1) "expr:";
      pp_expression (indent + 2) e)
    expressions

and pp_optional_chain indent = function
  | OptionalCallChain { loc; callee; arguments; optional } ->
      prf indent "OptionalCallChain [%s] optional=%b" (loc_s loc) optional;
      prf (indent + 1) "callee:";
      pp_expression (indent + 2) callee;
      List.iter (pp_argument (indent + 1)) arguments
  | OptionalMemberChain { loc; object_; property; optional } ->
      prf indent "OptionalMemberChain [%s] optional=%b" (loc_s loc) optional;
      pp_expression (indent + 1) object_;
      pp_member_property (indent + 1) property

and pp_member_property indent = function
  | PropertyIdentifier { name; _ } -> prf indent ".%s" name
  | PropertyPrivateName { name; _ } -> prf indent ".#%s" name
  | PropertyExpression expr ->
      prf indent "[computed]:";
      pp_expression (indent + 1) expr

and pp_pattern indent = function
  | IdentifierPattern { loc; name } ->
      prf indent "IdentifierPattern [%s] %s" (loc_s loc) name
  | ArrayPattern { loc; elements } ->
      prf indent "ArrayPattern [%s]" (loc_s loc);
      List.iter (pp_array_pattern_element (indent + 1)) elements
  | ObjectPattern { loc; properties } ->
      prf indent "ObjectPattern [%s]" (loc_s loc);
      List.iter (pp_object_pattern_property (indent + 1)) properties
  | AssignmentPattern { loc; left; right } ->
      prf indent "AssignmentPattern [%s]" (loc_s loc);
      pp_pattern (indent + 1) left;
      prf (indent + 1) "default:";
      pp_expression (indent + 2) right
  | MemberPattern { loc; object_; property } ->
      prf indent "MemberPattern [%s]" (loc_s loc);
      pp_expression (indent + 1) object_;
      pp_member_property (indent + 1) property
  | ExpressionPattern expr ->
      prf indent "ExpressionPattern";
      pp_expression (indent + 1) expr

and pp_array_pattern_element indent = function
  | PatternElement { pattern; default; _ } ->
      pp_pattern indent pattern;
      Option.iter
        (fun d ->
          prf indent "default:";
          pp_expression (indent + 1) d)
        default
  | PatternRestElement { argument; _ } ->
      prf indent "...rest:";
      pp_pattern (indent + 1) argument
  | PatternHole -> prf indent "<hole>"

and pp_object_pattern_property indent = function
  | PatternProperty { key; value; shorthand; _ } ->
      prf indent "Property%s:" (if shorthand then " (shorthand)" else "");
      pp_property_key (indent + 1) key;
      pp_pattern (indent + 1) value
  | PatternRestProperty { argument; _ } ->
      prf indent "...rest:";
      pp_pattern (indent + 1) argument

and pp_function indent (func : function_) =
  prf indent "async=%b generator=%b" func.is_async func.is_generator;
  if func.params <> [] then (
    prf indent "params:";
    List.iter
      (fun (p : function_param) ->
        pp_pattern (indent + 1) p.pattern;
        Option.iter
          (fun d ->
            prf (indent + 1) "default:";
            pp_expression (indent + 2) d)
          p.default)
      func.params);
  Option.iter
    (fun (r : function_rest_param) ->
      prf indent "rest:";
      pp_pattern (indent + 1) r.argument)
    func.rest_param;
  pp_function_body indent func.body

and pp_function_body indent = function
  | FunctionBlockBody { body; directives; _ } ->
      if directives <> [] then
        prf indent "directives: [%s]"
          (String.concat ", " (List.map (Printf.sprintf "%S") directives));
      prf indent "body:";
      List.iter (pp_statement (indent + 1)) body
  | FunctionExpressionBody expr ->
      prf indent "expression body:";
      pp_expression (indent + 1) expr

and pp_class indent (cls : class_) =
  Option.iter
    (fun sc ->
      prf indent "extends:";
      pp_expression (indent + 1) sc)
    cls.super_class;
  List.iter (pp_class_element indent) cls.body

and pp_class_element indent = function
  | ClassMethod m ->
      let kind_str =
        match m.kind with
        | MethodKind -> "method"
        | ConstructorKind -> "constructor"
        | GetterKind -> "get"
        | SetterKind -> "set"
      in
      prf indent "ClassMethod [%s] %s static=%b private=%b computed=%b"
        (loc_s m.loc) kind_str m.is_static m.is_private m.is_computed;
      pp_property_key (indent + 1) m.key;
      pp_function (indent + 1) m.value
  | ClassProperty p ->
      prf indent "ClassProperty [%s] static=%b private=%b computed=%b"
        (loc_s p.loc) p.is_static p.is_private p.is_computed;
      pp_property_key (indent + 1) p.key;
      Option.iter (pp_expression (indent + 1)) p.value
  | ClassStaticBlock { loc; body } ->
      prf indent "ClassStaticBlock [%s]" (loc_s loc);
      List.iter (pp_statement (indent + 1)) body

and pp_property_key indent = function
  | PKIdentifier { name; _ } -> prf indent "key: %s" name
  | PKStringLiteral { value; _ } -> prf indent "key: %S" value
  | PKNumberLiteral { raw; _ } -> prf indent "key: %s" raw
  | PKBigIntLiteral { raw; _ } -> prf indent "key: %sn" raw
  | PKComputed expr ->
      prf indent "key: [computed]";
      pp_expression (indent + 1) expr
  | PKPrivateName { name; _ } -> prf indent "key: #%s" name

and pp_object_property indent = function
  | InitProperty { key; value; shorthand; _ } ->
      prf indent "InitProperty%s:" (if shorthand then " (shorthand)" else "");
      pp_property_key (indent + 1) key;
      pp_expression (indent + 1) value
  | MethodProperty { key; value; kind; _ } ->
      let kind_str =
        match kind with PMMethod -> "method" | PMGet -> "get" | PMSet -> "set"
      in
      prf indent "MethodProperty (%s):" kind_str;
      pp_property_key (indent + 1) key;
      pp_function (indent + 1) value
  | SpreadProperty { argument; _ } ->
      prf indent "SpreadProperty:";
      pp_expression (indent + 1) argument

and pp_argument indent = function
  | ArgExpression expr -> pp_expression indent expr
  | ArgSpread { argument; _ } ->
      prf indent "...spread:";
      pp_expression (indent + 1) argument

and pp_array_element indent = function
  | ArrayElement expr -> pp_expression indent expr
  | ArraySpread { argument; _ } ->
      prf indent "...spread:";
      pp_expression (indent + 1) argument
  | ArrayHole -> prf indent "<hole>"

and pp_for_init indent = function
  | ForInitDeclaration { kind; declarations; _ } ->
      prf indent "ForInitDecl %s" (var_kind_s kind);
      List.iter (pp_declarator (indent + 1)) declarations
  | ForInitExpression expr -> pp_expression indent expr

and pp_for_left indent = function
  | ForLeftDeclaration { kind; id; _ } ->
      prf indent "ForLeftDecl %s" (var_kind_s kind);
      pp_pattern (indent + 1) id
  | ForLeftPattern pat -> pp_pattern indent pat

and pp_declarator indent (d : declarator) =
  prf indent "Declarator [%s]" (loc_s d.loc);
  pp_pattern (indent + 1) d.id;
  Option.iter
    (fun init ->
      prf (indent + 1) "init:";
      pp_expression (indent + 2) init)
    d.init

and pp_switch_case indent (c : switch_case) =
  (match c.test with
  | Some test ->
      prf indent "case:";
      pp_expression (indent + 1) test
  | None -> prf indent "default:");
  List.iter (pp_statement (indent + 1)) c.consequent

and pp_catch_clause indent (c : catch_clause) =
  prf indent "CatchClause [%s]" (loc_s c.loc);
  Option.iter
    (fun p ->
      prf (indent + 1) "param:";
      pp_pattern (indent + 2) p)
    c.param;
  pp_statement (indent + 1) c.body

and pp_import indent (imp : import_declaration) =
  let kind_str =
    match imp.import_kind with
    | ImportValue -> "value"
    | ImportType -> "type"
    | ImportTypeof -> "typeof"
  in
  prf indent "ImportDeclaration [%s] kind=%s from=%S" (loc_s imp.loc) kind_str
    imp.source.value;
  List.iter (pp_import_specifier (indent + 1)) imp.specifiers

and pp_import_specifier indent = function
  | ImportDefault { local; _ } -> prf indent "default -> %s" local.name
  | ImportNamed { local; imported; _ } -> (
      match imported with
      | Some imp -> prf indent "%s as %s" imp.name local.name
      | None -> prf indent "%s" local.name)
  | ImportNamespace { local; _ } -> prf indent "* as %s" local.name

and pp_export_named indent (exp : export_named) =
  prf indent "ExportNamedDeclaration [%s]" (loc_s exp.loc);
  Option.iter (pp_statement (indent + 1)) exp.declaration;
  List.iter
    (fun (s : export_specifier) ->
      match s.exported with
      | Some e -> prf (indent + 1) "%s as %s" s.local.name e.name
      | None -> prf (indent + 1) "%s" s.local.name)
    exp.specifiers;
  Option.iter (fun src -> prf (indent + 1) "from %S" src.value) exp.source

and pp_export_default indent (exp : export_default) =
  prf indent "ExportDefaultDeclaration [%s]" (loc_s exp.loc);
  match exp.declaration with
  | ExportDefaultFunction { id; func; _ } ->
      prf (indent + 1) "function %s"
        (match id with Some id -> id.name | None -> "<anonymous>");
      pp_function (indent + 2) func
  | ExportDefaultClass { id; class_; _ } ->
      prf (indent + 1) "class %s"
        (match id with Some id -> id.name | None -> "<anonymous>");
      pp_class (indent + 2) class_
  | ExportDefaultExpression expr -> pp_expression (indent + 1) expr

and pp_export_all indent (exp : export_all) =
  prf indent "ExportAllDeclaration [%s] from=%S" (loc_s exp.loc)
    exp.source.value;
  Option.iter (fun e -> prf (indent + 1) "as %s" e.name) exp.exported

(** {1 Entry point} *)

let to_string (p : program) : string =
  Buffer.clear buf;
  pp_program 0 p;
  Buffer.contents buf
