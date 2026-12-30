(** Internal JavaScript AST.

    A clean ECMAScript-only ADT with no Flow type annotations and no JSX.
    Optimized for bytecode compilation, not IDE features.

    Design principles:
    - Every node carries a [Location.t] for error reporting
    - OCaml variants for exhaustiveness checking
    - No type annotation slots (unlike Flow_ast)
    - Flat where possible to avoid deep nesting *)

(** {1 Identifiers} *)

type identifier = { loc : Location.t; name : string }

(** {1 Operators} *)

type unary_op = UPlus | UMinus | UNot | UBitNot | UTypeof | UVoid | UDelete

type binary_op =
  | BAdd
  | BSub
  | BMul
  | BDiv
  | BRem
  | BExp
  | BEq
  | BNeq
  | BStrictEq
  | BStrictNeq
  | BLt
  | BLte
  | BGt
  | BGte
  | BLShift
  | BRShift
  | BURShift
  | BBitAnd
  | BBitOr
  | BBitXor
  | BIn
  | BInstanceOf

type logical_op = LAnd | LOr | LNullishCoalesce

type assign_op =
  | AAssign
  | AAddAssign
  | ASubAssign
  | AMulAssign
  | ADivAssign
  | ARemAssign
  | AExpAssign
  | ALShiftAssign
  | ARShiftAssign
  | AURShiftAssign
  | ABitAndAssign
  | ABitOrAssign
  | ABitXorAssign
  | ALogicalAndAssign
  | ALogicalOrAssign
  | ANullishCoalesceAssign

type update_op = UIncrement | UDecrement

(** {1 Variable declarations} *)

type var_kind = Var | Let | Const

(** {1 Literals} *)

type literal =
  | LNull of { loc : Location.t }
  | LBoolean of { loc : Location.t; value : bool }
  | LNumber of { loc : Location.t; value : float; raw : string }
  | LString of { loc : Location.t; value : string }
  | LBigInt of { loc : Location.t; raw : string }
  | LRegExp of { loc : Location.t; pattern : string; flags : string }

(** {1 Programs} *)

type program = { loc : Location.t; body : statement list; strict : bool }

(** {1 Statements} *)

and statement =
  | ExpressionStatement of { loc : Location.t; expression : expression }
  | BlockStatement of { loc : Location.t; body : statement list }
  | VariableDeclaration of {
      loc : Location.t;
      kind : var_kind;
      declarations : declarator list;
    }
  | FunctionDeclaration of {
      loc : Location.t;
      id : identifier option;
      func : function_;
    }
  | ClassDeclaration of {
      loc : Location.t;
      id : identifier option;
      class_ : class_;
    }
  | ReturnStatement of { loc : Location.t; argument : expression option }
  | IfStatement of {
      loc : Location.t;
      test : expression;
      consequent : statement;
      alternate : statement option;
    }
  | SwitchStatement of {
      loc : Location.t;
      discriminant : expression;
      cases : switch_case list;
    }
  | WhileStatement of { loc : Location.t; test : expression; body : statement }
  | DoWhileStatement of {
      loc : Location.t;
      body : statement;
      test : expression;
    }
  | ForStatement of {
      loc : Location.t;
      init : for_init option;
      test : expression option;
      update : expression option;
      body : statement;
    }
  | ForInStatement of {
      loc : Location.t;
      left : for_left;
      right : expression;
      body : statement;
    }
  | ForOfStatement of {
      loc : Location.t;
      left : for_left;
      right : expression;
      body : statement;
      await : bool;
    }
  | TryStatement of {
      loc : Location.t;
      block : statement;
      handler : catch_clause option;
      finalizer : statement option;
    }
  | ThrowStatement of { loc : Location.t; argument : expression }
  | BreakStatement of { loc : Location.t; label : identifier option }
  | ContinueStatement of { loc : Location.t; label : identifier option }
  | LabeledStatement of {
      loc : Location.t;
      label : identifier;
      body : statement;
    }
  | WithStatement of {
      loc : Location.t;
      object_ : expression;
      body : statement;
    }
  | DebuggerStatement of { loc : Location.t }
  | EmptyStatement of { loc : Location.t }
  | ImportDeclaration of import_declaration
  | ExportNamedDeclaration of export_named
  | ExportDefaultDeclaration of export_default
  | ExportAllDeclaration of export_all

(** {1 Expressions} *)

and expression =
  | Identifier of identifier
  | Literal of literal
  | TemplateLiteral of template_literal
  | TaggedTemplate of {
      loc : Location.t;
      tag : expression;
      quasi : template_literal;
    }
  | ThisExpression of { loc : Location.t }
  | ArrayExpression of { loc : Location.t; elements : array_element list }
  | ObjectExpression of { loc : Location.t; properties : object_property list }
  | FunctionExpression of {
      loc : Location.t;
      id : identifier option;
      func : function_;
    }
  | ArrowFunction of { loc : Location.t; func : function_ }
  | ClassExpression of {
      loc : Location.t;
      id : identifier option;
      class_ : class_;
    }
  | UnaryExpression of {
      loc : Location.t;
      operator : unary_op;
      argument : expression;
    }
  | BinaryExpression of {
      loc : Location.t;
      operator : binary_op;
      left : expression;
      right : expression;
    }
  | LogicalExpression of {
      loc : Location.t;
      operator : logical_op;
      left : expression;
      right : expression;
    }
  | AssignmentExpression of {
      loc : Location.t;
      operator : assign_op;
      left : pattern;
      right : expression;
    }
  | UpdateExpression of {
      loc : Location.t;
      operator : update_op;
      argument : expression;
      prefix : bool;
    }
  | ConditionalExpression of {
      loc : Location.t;
      test : expression;
      consequent : expression;
      alternate : expression;
    }
  | CallExpression of {
      loc : Location.t;
      callee : expression;
      arguments : argument list;
    }
  | NewExpression of {
      loc : Location.t;
      callee : expression;
      arguments : argument list;
    }
  | MemberExpression of member_expression
  | OptionalExpression of { loc : Location.t; expression : optional_chain }
  | SequenceExpression of { loc : Location.t; expressions : expression list }
  | YieldExpression of {
      loc : Location.t;
      argument : expression option;
      delegate : bool;
    }
  | AwaitExpression of { loc : Location.t; argument : expression }
  | MetaProperty of {
      loc : Location.t;
      meta : identifier;
      property : identifier;
    }
  | ImportExpression of { loc : Location.t; source : expression }

(** {1 Optional chaining} *)

(** Optional chaining uses [OptionalExpression] as the wrapper and
    [optional_chain] to represent the chain links. The [optional] flag on each
    link indicates whether that specific link uses [?.] syntax. *)
and optional_chain =
  | OptionalCallChain of {
      loc : Location.t;
      callee : expression;
      arguments : argument list;
      optional : bool;
    }
  | OptionalMemberChain of {
      loc : Location.t;
      object_ : expression;
      property : member_property;
      optional : bool;
    }

(** {1 Member access} *)

and member_expression = {
  loc : Location.t;
  object_ : expression;
  property : member_property;
}

and member_property =
  | PropertyIdentifier of identifier
  | PropertyPrivateName of identifier
  | PropertyExpression of expression

(** {1 Patterns (destructuring and assignment targets)} *)

and pattern =
  | IdentifierPattern of identifier
  | ArrayPattern of { loc : Location.t; elements : array_pattern_element list }
  | ObjectPattern of {
      loc : Location.t;
      properties : object_pattern_property list;
    }
  | AssignmentPattern of {
      loc : Location.t;
      left : pattern;
      right : expression;
    }
  | MemberPattern of member_expression
      (** Assignment target: [a.b = expr] or [a[b] = expr] *)
  | ExpressionPattern of expression
      (** Fallback for expression-form left-hand sides that don't fit the above
          (e.g. parenthesized expressions). *)

and array_pattern_element =
  | PatternElement of {
      loc : Location.t;
      pattern : pattern;
      default : expression option;
    }
  | PatternRestElement of { loc : Location.t; argument : pattern }
  | PatternHole

and object_pattern_property =
  | PatternProperty of {
      loc : Location.t;
      key : property_key;
      value : pattern;
      shorthand : bool;
    }
  | PatternRestProperty of { loc : Location.t; argument : pattern }

(** {1 Functions} *)

and function_ = {
  params : function_param list;
  rest_param : function_rest_param option;
  body : function_body;
  is_async : bool;
  is_generator : bool;
}

and function_param = {
  loc : Location.t;
  pattern : pattern;
  default : expression option;
}

and function_rest_param = { loc : Location.t; argument : pattern }

and function_body =
  | FunctionBlockBody of {
      loc : Location.t;
      body : statement list;
      directives : string list;
    }
  | FunctionExpressionBody of expression

(** {1 Classes} *)

and class_ = {
  super_class : expression option;
  body : class_element list;
  loc : Location.t;
}

and class_element =
  | ClassMethod of class_method
  | ClassProperty of class_property
  | ClassStaticBlock of { loc : Location.t; body : statement list }

and class_method = {
  loc : Location.t;
  key : property_key;
  value : function_;
  kind : class_method_kind;
  is_static : bool;
  is_computed : bool;
  is_private : bool;
}

and class_method_kind = MethodKind | ConstructorKind | GetterKind | SetterKind

and class_property = {
  loc : Location.t;
  key : property_key;
  value : expression option;
  is_static : bool;
  is_computed : bool;
  is_private : bool;
}

(** {1 Object properties} *)

and object_property =
  | InitProperty of {
      loc : Location.t;
      key : property_key;
      value : expression;
      shorthand : bool;
    }
  | MethodProperty of {
      loc : Location.t;
      key : property_key;
      value : function_;
      kind : property_method_kind;
      is_computed : bool;
    }
  | SpreadProperty of { loc : Location.t; argument : expression }

and property_key =
  | PKIdentifier of identifier
  | PKStringLiteral of { loc : Location.t; value : string }
  | PKNumberLiteral of { loc : Location.t; value : float; raw : string }
  | PKBigIntLiteral of { loc : Location.t; raw : string }
  | PKComputed of expression
  | PKPrivateName of identifier

and property_method_kind = PMMethod | PMGet | PMSet

(** {1 Arguments} *)

and argument =
  | ArgExpression of expression
  | ArgSpread of { loc : Location.t; argument : expression }

(** {1 Array elements} *)

and array_element =
  | ArrayElement of expression
  | ArraySpread of { loc : Location.t; argument : expression }
  | ArrayHole

(** {1 For-loop helpers} *)

and for_init =
  | ForInitDeclaration of {
      loc : Location.t;
      kind : var_kind;
      declarations : declarator list;
    }
  | ForInitExpression of expression

and for_left =
  | ForLeftDeclaration of { loc : Location.t; kind : var_kind; id : pattern }
  | ForLeftPattern of pattern

and declarator = { loc : Location.t; id : pattern; init : expression option }

(** {1 Switch/Catch helpers} *)

and switch_case = {
  loc : Location.t;
  test : expression option;  (** [None] for the [default] case *)
  consequent : statement list;
}

and catch_clause = {
  loc : Location.t;
  param : pattern option;
  body : statement;  (** must be [BlockStatement] *)
}

(** {1 Template literals} *)

and template_literal = {
  loc : Location.t;
  quasis : template_element list;
  expressions : expression list;
}

and template_element = {
  loc : Location.t;
  raw : string;
  cooked : string option;
  tail : bool;
}

(** {1 Import/Export declarations} *)

and import_declaration = {
  loc : Location.t;
  specifiers : import_specifier list;
  source : string_literal;
  import_kind : import_kind;
}

and string_literal = { loc : Location.t; value : string }
and import_kind = ImportValue | ImportType | ImportTypeof

and import_specifier =
  | ImportDefault of { loc : Location.t; local : identifier }
  | ImportNamed of {
      loc : Location.t;
      local : identifier;
      imported : identifier option;
    }
  | ImportNamespace of { loc : Location.t; local : identifier }

and export_named = {
  loc : Location.t;
  declaration : statement option;
  specifiers : export_specifier list;
  source : string_literal option;
}

and export_specifier = {
  loc : Location.t;
  local : identifier;
  exported : identifier option;
}

and export_default = { loc : Location.t; declaration : export_default_kind }

and export_default_kind =
  | ExportDefaultFunction of {
      loc : Location.t;
      id : identifier option;
      func : function_;
    }
  | ExportDefaultClass of {
      loc : Location.t;
      id : identifier option;
      class_ : class_;
    }
  | ExportDefaultExpression of expression

and export_all = {
  loc : Location.t;
  source : string_literal;
  exported : identifier option;
}

(** {1 Helpers} *)

(** Get the location of a statement. *)
let statement_loc = function
  | ExpressionStatement { loc; _ }
  | BlockStatement { loc; _ }
  | VariableDeclaration { loc; _ }
  | FunctionDeclaration { loc; _ }
  | ClassDeclaration { loc; _ }
  | ReturnStatement { loc; _ }
  | IfStatement { loc; _ }
  | SwitchStatement { loc; _ }
  | WhileStatement { loc; _ }
  | DoWhileStatement { loc; _ }
  | ForStatement { loc; _ }
  | ForInStatement { loc; _ }
  | ForOfStatement { loc; _ }
  | TryStatement { loc; _ }
  | ThrowStatement { loc; _ }
  | BreakStatement { loc; _ }
  | ContinueStatement { loc; _ }
  | LabeledStatement { loc; _ }
  | WithStatement { loc; _ }
  | DebuggerStatement { loc }
  | EmptyStatement { loc } ->
      loc
  | ImportDeclaration { loc; _ } -> loc
  | ExportNamedDeclaration { loc; _ } -> loc
  | ExportDefaultDeclaration { loc; _ } -> loc
  | ExportAllDeclaration { loc; _ } -> loc

(** Get the location of an expression. *)
let expression_loc = function
  | Identifier { loc; _ } -> loc
  | Literal
      ( LNull { loc }
      | LBoolean { loc; _ }
      | LNumber { loc; _ }
      | LString { loc; _ }
      | LBigInt { loc; _ }
      | LRegExp { loc; _ } ) ->
      loc
  | TemplateLiteral { loc; _ }
  | TaggedTemplate { loc; _ }
  | ThisExpression { loc }
  | ArrayExpression { loc; _ }
  | ObjectExpression { loc; _ }
  | FunctionExpression { loc; _ }
  | ArrowFunction { loc; _ }
  | ClassExpression { loc; _ }
  | UnaryExpression { loc; _ }
  | BinaryExpression { loc; _ }
  | LogicalExpression { loc; _ }
  | AssignmentExpression { loc; _ }
  | UpdateExpression { loc; _ }
  | ConditionalExpression { loc; _ }
  | CallExpression { loc; _ }
  | NewExpression { loc; _ }
  | OptionalExpression { loc; _ }
  | SequenceExpression { loc; _ }
  | YieldExpression { loc; _ }
  | AwaitExpression { loc; _ }
  | MetaProperty { loc; _ }
  | ImportExpression { loc; _ } ->
      loc
  | MemberExpression { loc; _ } -> loc
