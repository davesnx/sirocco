(* Bytecode instruction set for the JavaScript engine.

   Based on brimstone's ~140 opcodes with variable-width operand encoding
   (Narrow/Wide/ExtraWide). Register-based architecture with signed register
   indices (positive = arguments, negative = locals). *)

(* {1 Operand Types} *)

type register = int
(** Signed stack slot index relative to frame pointer. Positive values (>= 8) =
    arguments. Negative values (-1 - n) = local registers. Special: 3=scope,
    5=closure, 7=this. *)

type constant_index = int
(** Index into the per-function constant table. *)

(* {1 Register Encoding} *)

let scope_register = 3
let closure_register = 5
let this_register = 7
let first_argument = 8
let encode_argument index = first_argument + index
let encode_local index = -1 - index

(** Get the i-th register in a consecutive block starting at [base]. Since
    locals are encoded as negative values (-1 - index), moving to the next
    consecutive register means SUBTRACTING 1. *)
let consecutive_local base offset = base - offset

let decode_register r =
  if r >= first_argument then `Argument (r - first_argument)
  else if r < 0 then `Local (-1 - r)
  else `Special r

(* {1 Width Encoding} *)

type width = Narrow | Wide | ExtraWide

let width_bytes = function Narrow -> 1 | Wide -> 2 | ExtraWide -> 4

(* {1 Operand Specification} *)

type operand_kind = ORegister | OUInt | OSInt | OConstantIndex

(* {1 Opcode Definition} *)

type opcode =
  (* Width prefixes *)
  | WidePrefix
  | ExtraWidePrefix
  (* Data movement *)
  | Mov
  | LoadImmediate
  | LoadConstant
  | LoadUndefined
  | LoadNull
  | LoadEmpty
  | LoadTrue
  | LoadFalse
  | LoadGlobal
  | LoadGlobalOrUnresolved
  | StoreGlobal
  | LoadDynamic
  | LoadDynamicOrUnresolved
  | StoreDynamic
  (* Calls *)
  | Call
  | CallWithReceiver
  | CallVarargs
  | CallMaybeEval
  | CallMaybeEvalVarargs
  | Construct
  | ConstructVarargs
  | DefaultSuperCall
  | Ret
  (* Arithmetic *)
  | Add
  | Sub
  | Mul
  | Div
  | Rem
  | Exp
  (* Bitwise *)
  | BitAnd
  | BitOr
  | BitXor
  | ShiftLeft
  | ShiftRightArithmetic
  | ShiftRightLogical
  (* Comparison *)
  | LooseEqual
  | LooseNotEqual
  | StrictEqual
  | StrictNotEqual
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual
  (* Unary *)
  | Neg
  | Inc
  | Dec
  | LogNot
  | BitNot
  | TypeOf
  | In
  | InstanceOf
  (* Type conversions *)
  | ToNumber
  | ToNumeric
  | ToString
  | ToPropertyKey
  | ToObject
  (* Jumps *)
  | Jump
  | JumpConstant
  | JumpTrue
  | JumpTrueConstant
  | JumpToBooleanTrue
  | JumpToBooleanTrueConstant
  | JumpFalse
  | JumpFalseConstant
  | JumpToBooleanFalse
  | JumpToBooleanFalseConstant
  | JumpNotUndefined
  | JumpNotUndefinedConstant
  | JumpNullish
  | JumpNullishConstant
  | JumpNotNullish
  | JumpNotNullishConstant
  (* Object/Function creation *)
  | NewClosure
  | NewAsyncClosure
  | NewGenerator
  | NewAsyncGenerator
  | NewObject
  | NewArray
  | NewRegExp
  | NewMappedArguments
  | NewUnmappedArguments
  | NewClass
  | NewAccessor
  | NewPrivateSymbol
  (* Property access *)
  | GetProperty
  | SetProperty
  | DefineProperty
  | GetNamedProperty
  | SetNamedProperty
  | DefineNamedProperty
  | GetSuperProperty
  | GetNamedSuperProperty
  | SetSuperProperty
  | DeleteProperty
  | DeleteBinding
  | GetPrivateProperty
  | SetPrivateProperty
  | DefinePrivateProperty
  | SetArrayProperty
  | SetPrototypeOf
  | CopyDataProperties
  | GetMethod
  (* Scope operations *)
  | PushLexicalScope
  | PushFunctionScope
  | PushWithScope
  | PopScope
  | DupScope
  | LoadFromScope
  | StoreToScope
  | LoadFromModule
  | StoreToModule
  (* Exception handling *)
  | Throw
  | RestParameter
  | GetSuperConstructor
  | CheckTdz
  | CheckThisInitialized
  | CheckSuperAlreadyCalled
  | CheckIteratorResultObject
  | ErrorConst
  | ErrorDeleteSuperProperty
  | ErrorIteratorNoThrowMethod
  (* Iterators *)
  | NewForInIterator
  | ForInNext
  | GetIterator
  | GetAsyncIterator
  | IteratorNext
  | IteratorUnpackResult
  | IteratorClose
  | AsyncIteratorCloseStart
  | AsyncIteratorCloseFinish
  (* Generators and async *)
  | GeneratorStart
  | Yield
  | NewPromise
  | Await
  | ResolvePromise
  | RejectPromise
  (* Modules *)
  | ImportMeta
  | DynamicImport

(* {1 Opcode Encoding} *)

let opcode_to_int = function
  | WidePrefix -> 0
  | ExtraWidePrefix -> 1
  | Mov -> 2
  | LoadImmediate -> 3
  | LoadConstant -> 4
  | LoadUndefined -> 5
  | LoadNull -> 6
  | LoadEmpty -> 7
  | LoadTrue -> 8
  | LoadFalse -> 9
  | LoadGlobal -> 10
  | LoadGlobalOrUnresolved -> 11
  | StoreGlobal -> 12
  | LoadDynamic -> 13
  | LoadDynamicOrUnresolved -> 14
  | StoreDynamic -> 15
  | Call -> 16
  | CallWithReceiver -> 17
  | CallVarargs -> 18
  | CallMaybeEval -> 19
  | CallMaybeEvalVarargs -> 20
  | Construct -> 21
  | ConstructVarargs -> 22
  | DefaultSuperCall -> 23
  | Ret -> 24
  | Add -> 25
  | Sub -> 26
  | Mul -> 27
  | Div -> 28
  | Rem -> 29
  | Exp -> 30
  | BitAnd -> 31
  | BitOr -> 32
  | BitXor -> 33
  | ShiftLeft -> 34
  | ShiftRightArithmetic -> 35
  | ShiftRightLogical -> 36
  | LooseEqual -> 37
  | LooseNotEqual -> 38
  | StrictEqual -> 39
  | StrictNotEqual -> 40
  | LessThan -> 41
  | LessThanOrEqual -> 42
  | GreaterThan -> 43
  | GreaterThanOrEqual -> 44
  | Neg -> 45
  | Inc -> 46
  | Dec -> 47
  | LogNot -> 48
  | BitNot -> 49
  | TypeOf -> 50
  | In -> 51
  | InstanceOf -> 52
  | ToNumber -> 53
  | ToNumeric -> 54
  | ToString -> 55
  | ToPropertyKey -> 56
  | ToObject -> 57
  | Jump -> 58
  | JumpConstant -> 59
  | JumpTrue -> 60
  | JumpTrueConstant -> 61
  | JumpToBooleanTrue -> 62
  | JumpToBooleanTrueConstant -> 63
  | JumpFalse -> 64
  | JumpFalseConstant -> 65
  | JumpToBooleanFalse -> 66
  | JumpToBooleanFalseConstant -> 67
  | JumpNotUndefined -> 68
  | JumpNotUndefinedConstant -> 69
  | JumpNullish -> 70
  | JumpNullishConstant -> 71
  | JumpNotNullish -> 72
  | JumpNotNullishConstant -> 73
  | NewClosure -> 74
  | NewAsyncClosure -> 75
  | NewGenerator -> 76
  | NewAsyncGenerator -> 77
  | NewObject -> 78
  | NewArray -> 79
  | NewRegExp -> 80
  | NewMappedArguments -> 81
  | NewUnmappedArguments -> 82
  | NewClass -> 83
  | NewAccessor -> 84
  | NewPrivateSymbol -> 85
  | GetProperty -> 86
  | SetProperty -> 87
  | DefineProperty -> 88
  | GetNamedProperty -> 89
  | SetNamedProperty -> 90
  | DefineNamedProperty -> 91
  | GetSuperProperty -> 92
  | GetNamedSuperProperty -> 93
  | SetSuperProperty -> 94
  | DeleteProperty -> 95
  | DeleteBinding -> 96
  | GetPrivateProperty -> 97
  | SetPrivateProperty -> 98
  | DefinePrivateProperty -> 99
  | SetArrayProperty -> 100
  | SetPrototypeOf -> 101
  | CopyDataProperties -> 102
  | GetMethod -> 103
  | PushLexicalScope -> 104
  | PushFunctionScope -> 105
  | PushWithScope -> 106
  | PopScope -> 107
  | DupScope -> 108
  | LoadFromScope -> 109
  | StoreToScope -> 110
  | LoadFromModule -> 111
  | StoreToModule -> 112
  | Throw -> 113
  | RestParameter -> 114
  | GetSuperConstructor -> 115
  | CheckTdz -> 116
  | CheckThisInitialized -> 117
  | CheckSuperAlreadyCalled -> 118
  | CheckIteratorResultObject -> 119
  | ErrorConst -> 120
  | ErrorDeleteSuperProperty -> 121
  | ErrorIteratorNoThrowMethod -> 122
  | NewForInIterator -> 123
  | ForInNext -> 124
  | GetIterator -> 125
  | GetAsyncIterator -> 126
  | IteratorNext -> 127
  | IteratorUnpackResult -> 128
  | IteratorClose -> 129
  | AsyncIteratorCloseStart -> 130
  | AsyncIteratorCloseFinish -> 131
  | GeneratorStart -> 132
  | Yield -> 133
  | NewPromise -> 134
  | Await -> 135
  | ResolvePromise -> 136
  | RejectPromise -> 137
  | ImportMeta -> 138
  | DynamicImport -> 139

let num_opcodes = 140

let int_to_opcode_table =
  let tbl = Array.make num_opcodes Mov in
  let set op = tbl.(opcode_to_int op) <- op in
  set WidePrefix;
  set ExtraWidePrefix;
  set Mov;
  set LoadImmediate;
  set LoadConstant;
  set LoadUndefined;
  set LoadNull;
  set LoadEmpty;
  set LoadTrue;
  set LoadFalse;
  set LoadGlobal;
  set LoadGlobalOrUnresolved;
  set StoreGlobal;
  set LoadDynamic;
  set LoadDynamicOrUnresolved;
  set StoreDynamic;
  set Call;
  set CallWithReceiver;
  set CallVarargs;
  set CallMaybeEval;
  set CallMaybeEvalVarargs;
  set Construct;
  set ConstructVarargs;
  set DefaultSuperCall;
  set Ret;
  set Add;
  set Sub;
  set Mul;
  set Div;
  set Rem;
  set Exp;
  set BitAnd;
  set BitOr;
  set BitXor;
  set ShiftLeft;
  set ShiftRightArithmetic;
  set ShiftRightLogical;
  set LooseEqual;
  set LooseNotEqual;
  set StrictEqual;
  set StrictNotEqual;
  set LessThan;
  set LessThanOrEqual;
  set GreaterThan;
  set GreaterThanOrEqual;
  set Neg;
  set Inc;
  set Dec;
  set LogNot;
  set BitNot;
  set TypeOf;
  set In;
  set InstanceOf;
  set ToNumber;
  set ToNumeric;
  set ToString;
  set ToPropertyKey;
  set ToObject;
  set Jump;
  set JumpConstant;
  set JumpTrue;
  set JumpTrueConstant;
  set JumpToBooleanTrue;
  set JumpToBooleanTrueConstant;
  set JumpFalse;
  set JumpFalseConstant;
  set JumpToBooleanFalse;
  set JumpToBooleanFalseConstant;
  set JumpNotUndefined;
  set JumpNotUndefinedConstant;
  set JumpNullish;
  set JumpNullishConstant;
  set JumpNotNullish;
  set JumpNotNullishConstant;
  set NewClosure;
  set NewAsyncClosure;
  set NewGenerator;
  set NewAsyncGenerator;
  set NewObject;
  set NewArray;
  set NewRegExp;
  set NewMappedArguments;
  set NewUnmappedArguments;
  set NewClass;
  set NewAccessor;
  set NewPrivateSymbol;
  set GetProperty;
  set SetProperty;
  set DefineProperty;
  set GetNamedProperty;
  set SetNamedProperty;
  set DefineNamedProperty;
  set GetSuperProperty;
  set GetNamedSuperProperty;
  set SetSuperProperty;
  set DeleteProperty;
  set DeleteBinding;
  set GetPrivateProperty;
  set SetPrivateProperty;
  set DefinePrivateProperty;
  set SetArrayProperty;
  set SetPrototypeOf;
  set CopyDataProperties;
  set GetMethod;
  set PushLexicalScope;
  set PushFunctionScope;
  set PushWithScope;
  set PopScope;
  set DupScope;
  set LoadFromScope;
  set StoreToScope;
  set LoadFromModule;
  set StoreToModule;
  set Throw;
  set RestParameter;
  set GetSuperConstructor;
  set CheckTdz;
  set CheckThisInitialized;
  set CheckSuperAlreadyCalled;
  set CheckIteratorResultObject;
  set ErrorConst;
  set ErrorDeleteSuperProperty;
  set ErrorIteratorNoThrowMethod;
  set NewForInIterator;
  set ForInNext;
  set GetIterator;
  set GetAsyncIterator;
  set IteratorNext;
  set IteratorUnpackResult;
  set IteratorClose;
  set AsyncIteratorCloseStart;
  set AsyncIteratorCloseFinish;
  set GeneratorStart;
  set Yield;
  set NewPromise;
  set Await;
  set ResolvePromise;
  set RejectPromise;
  set ImportMeta;
  set DynamicImport;
  tbl

let int_to_opcode i =
  if i >= 0 && i < num_opcodes then int_to_opcode_table.(i)
  else failwith (Printf.sprintf "Invalid opcode: %d" i)

(* {1 Operand Specifications} *)

(** Returns the operand kinds for each opcode. *)
let operands = function
  | WidePrefix | ExtraWidePrefix -> [||]
  | Mov -> [| ORegister; ORegister |]
  | LoadImmediate -> [| ORegister; OSInt |]
  | LoadConstant -> [| ORegister; OConstantIndex |]
  | LoadUndefined | LoadNull | LoadEmpty | LoadTrue | LoadFalse ->
      [| ORegister |]
  | LoadGlobal | LoadGlobalOrUnresolved -> [| ORegister; OConstantIndex |]
  | StoreGlobal -> [| ORegister; OConstantIndex |]
  | LoadDynamic | LoadDynamicOrUnresolved -> [| ORegister; OConstantIndex |]
  | StoreDynamic -> [| ORegister; OConstantIndex |]
  | Call -> [| ORegister; ORegister; ORegister; OUInt |]
  | CallWithReceiver -> [| ORegister; ORegister; ORegister; ORegister; OUInt |]
  | CallVarargs -> [| ORegister; ORegister; ORegister; ORegister |]
  | CallMaybeEval -> [| ORegister; ORegister; ORegister; OUInt; OUInt |]
  | CallMaybeEvalVarargs -> [| ORegister; ORegister; ORegister; OUInt |]
  | Construct -> [| ORegister; ORegister; ORegister; ORegister; OUInt |]
  | ConstructVarargs -> [| ORegister; ORegister; ORegister; ORegister |]
  | DefaultSuperCall -> [||]
  | Ret -> [| ORegister |]
  | Add | Sub | Mul | Div | Rem | Exp -> [| ORegister; ORegister; ORegister |]
  | BitAnd | BitOr | BitXor | ShiftLeft | ShiftRightArithmetic
  | ShiftRightLogical ->
      [| ORegister; ORegister; ORegister |]
  | LooseEqual | LooseNotEqual | StrictEqual | StrictNotEqual | LessThan
  | LessThanOrEqual | GreaterThan | GreaterThanOrEqual ->
      [| ORegister; ORegister; ORegister |]
  | Neg -> [| ORegister; ORegister |]
  | Inc | Dec -> [| ORegister |]
  | LogNot | BitNot -> [| ORegister; ORegister |]
  | TypeOf -> [| ORegister; ORegister |]
  | In | InstanceOf -> [| ORegister; ORegister; ORegister |]
  | ToNumber | ToNumeric | ToString | ToPropertyKey | ToObject ->
      [| ORegister; ORegister |]
  | Jump -> [| OSInt |]
  | JumpConstant -> [| OConstantIndex |]
  | JumpTrue | JumpFalse | JumpToBooleanTrue | JumpToBooleanFalse
  | JumpNotUndefined | JumpNullish | JumpNotNullish ->
      [| ORegister; OSInt |]
  | JumpTrueConstant | JumpFalseConstant | JumpToBooleanTrueConstant
  | JumpToBooleanFalseConstant | JumpNotUndefinedConstant | JumpNullishConstant
  | JumpNotNullishConstant ->
      [| ORegister; OConstantIndex |]
  | NewClosure | NewAsyncClosure | NewGenerator | NewAsyncGenerator ->
      [| ORegister; OConstantIndex |]
  | NewObject | NewArray -> [| ORegister |]
  | NewRegExp -> [| ORegister; OConstantIndex |]
  | NewMappedArguments | NewUnmappedArguments -> [| ORegister |]
  | NewClass ->
      [| ORegister; OConstantIndex; OConstantIndex; ORegister; ORegister |]
  | NewAccessor -> [| ORegister; ORegister; ORegister |]
  | NewPrivateSymbol -> [| ORegister; OConstantIndex |]
  | GetProperty -> [| ORegister; ORegister; ORegister |]
  | SetProperty -> [| ORegister; ORegister; ORegister |]
  | DefineProperty -> [| ORegister; ORegister; ORegister; OUInt |]
  | GetNamedProperty -> [| ORegister; ORegister; OConstantIndex |]
  | SetNamedProperty -> [| ORegister; OConstantIndex; ORegister |]
  | DefineNamedProperty -> [| ORegister; OConstantIndex; ORegister |]
  | GetSuperProperty -> [| ORegister; ORegister; ORegister; ORegister |]
  | GetNamedSuperProperty ->
      [| ORegister; ORegister; ORegister; OConstantIndex |]
  | SetSuperProperty -> [| ORegister; ORegister; ORegister; ORegister |]
  | DeleteProperty -> [| ORegister; ORegister; ORegister |]
  | DeleteBinding -> [| ORegister; OConstantIndex |]
  | GetPrivateProperty -> [| ORegister; ORegister; ORegister |]
  | SetPrivateProperty -> [| ORegister; ORegister; ORegister |]
  | DefinePrivateProperty -> [| ORegister; ORegister; ORegister; OUInt |]
  | SetArrayProperty -> [| ORegister; ORegister; ORegister |]
  | SetPrototypeOf -> [| ORegister; ORegister |]
  | CopyDataProperties -> [| ORegister; ORegister; ORegister; OUInt |]
  | GetMethod -> [| ORegister; ORegister; OConstantIndex |]
  | PushLexicalScope | PushFunctionScope -> [| OConstantIndex |]
  | PushWithScope -> [| ORegister; OConstantIndex |]
  | PopScope | DupScope -> [||]
  | LoadFromScope | StoreToScope -> [| ORegister; OUInt; OUInt |]
  | LoadFromModule | StoreToModule -> [| ORegister; OUInt; OUInt |]
  | Throw -> [| ORegister |]
  | RestParameter -> [| ORegister |]
  | GetSuperConstructor -> [| ORegister; ORegister |]
  | CheckTdz -> [| ORegister; OConstantIndex |]
  | CheckThisInitialized | CheckSuperAlreadyCalled | CheckIteratorResultObject
    ->
      [| ORegister |]
  | ErrorConst -> [| OConstantIndex |]
  | ErrorDeleteSuperProperty | ErrorIteratorNoThrowMethod -> [||]
  | NewForInIterator -> [| ORegister; ORegister |]
  | ForInNext -> [| ORegister; ORegister |]
  | GetIterator | GetAsyncIterator -> [| ORegister; ORegister; ORegister |]
  | IteratorNext -> [| ORegister; ORegister; ORegister; ORegister |]
  | IteratorUnpackResult -> [| ORegister; ORegister; ORegister |]
  | IteratorClose -> [| ORegister |]
  | AsyncIteratorCloseStart -> [| ORegister; ORegister; ORegister |]
  | AsyncIteratorCloseFinish -> [| ORegister |]
  | GeneratorStart -> [| ORegister |]
  | Yield -> [| ORegister; ORegister; ORegister; ORegister |]
  | NewPromise -> [| ORegister |]
  | Await -> [| ORegister; ORegister; ORegister; ORegister |]
  | ResolvePromise | RejectPromise -> [| ORegister; ORegister |]
  | ImportMeta -> [| ORegister |]
  | DynamicImport -> [| ORegister; ORegister; ORegister |]

(* {1 Opcode Names} *)

let opcode_name = function
  | WidePrefix -> "WidePrefix"
  | ExtraWidePrefix -> "ExtraWidePrefix"
  | Mov -> "Mov"
  | LoadImmediate -> "LoadImmediate"
  | LoadConstant -> "LoadConstant"
  | LoadUndefined -> "LoadUndefined"
  | LoadNull -> "LoadNull"
  | LoadEmpty -> "LoadEmpty"
  | LoadTrue -> "LoadTrue"
  | LoadFalse -> "LoadFalse"
  | LoadGlobal -> "LoadGlobal"
  | LoadGlobalOrUnresolved -> "LoadGlobalOrUnresolved"
  | StoreGlobal -> "StoreGlobal"
  | LoadDynamic -> "LoadDynamic"
  | LoadDynamicOrUnresolved -> "LoadDynamicOrUnresolved"
  | StoreDynamic -> "StoreDynamic"
  | Call -> "Call"
  | CallWithReceiver -> "CallWithReceiver"
  | CallVarargs -> "CallVarargs"
  | CallMaybeEval -> "CallMaybeEval"
  | CallMaybeEvalVarargs -> "CallMaybeEvalVarargs"
  | Construct -> "Construct"
  | ConstructVarargs -> "ConstructVarargs"
  | DefaultSuperCall -> "DefaultSuperCall"
  | Ret -> "Ret"
  | Add -> "Add"
  | Sub -> "Sub"
  | Mul -> "Mul"
  | Div -> "Div"
  | Rem -> "Rem"
  | Exp -> "Exp"
  | BitAnd -> "BitAnd"
  | BitOr -> "BitOr"
  | BitXor -> "BitXor"
  | ShiftLeft -> "ShiftLeft"
  | ShiftRightArithmetic -> "ShiftRightArithmetic"
  | ShiftRightLogical -> "ShiftRightLogical"
  | LooseEqual -> "LooseEqual"
  | LooseNotEqual -> "LooseNotEqual"
  | StrictEqual -> "StrictEqual"
  | StrictNotEqual -> "StrictNotEqual"
  | LessThan -> "LessThan"
  | LessThanOrEqual -> "LessThanOrEqual"
  | GreaterThan -> "GreaterThan"
  | GreaterThanOrEqual -> "GreaterThanOrEqual"
  | Neg -> "Neg"
  | Inc -> "Inc"
  | Dec -> "Dec"
  | LogNot -> "LogNot"
  | BitNot -> "BitNot"
  | TypeOf -> "TypeOf"
  | In -> "In"
  | InstanceOf -> "InstanceOf"
  | ToNumber -> "ToNumber"
  | ToNumeric -> "ToNumeric"
  | ToString -> "ToString"
  | ToPropertyKey -> "ToPropertyKey"
  | ToObject -> "ToObject"
  | Jump -> "Jump"
  | JumpConstant -> "JumpConstant"
  | JumpTrue -> "JumpTrue"
  | JumpTrueConstant -> "JumpTrueConstant"
  | JumpToBooleanTrue -> "JumpToBooleanTrue"
  | JumpToBooleanTrueConstant -> "JumpToBooleanTrueConstant"
  | JumpFalse -> "JumpFalse"
  | JumpFalseConstant -> "JumpFalseConstant"
  | JumpToBooleanFalse -> "JumpToBooleanFalse"
  | JumpToBooleanFalseConstant -> "JumpToBooleanFalseConstant"
  | JumpNotUndefined -> "JumpNotUndefined"
  | JumpNotUndefinedConstant -> "JumpNotUndefinedConstant"
  | JumpNullish -> "JumpNullish"
  | JumpNullishConstant -> "JumpNullishConstant"
  | JumpNotNullish -> "JumpNotNullish"
  | JumpNotNullishConstant -> "JumpNotNullishConstant"
  | NewClosure -> "NewClosure"
  | NewAsyncClosure -> "NewAsyncClosure"
  | NewGenerator -> "NewGenerator"
  | NewAsyncGenerator -> "NewAsyncGenerator"
  | NewObject -> "NewObject"
  | NewArray -> "NewArray"
  | NewRegExp -> "NewRegExp"
  | NewMappedArguments -> "NewMappedArguments"
  | NewUnmappedArguments -> "NewUnmappedArguments"
  | NewClass -> "NewClass"
  | NewAccessor -> "NewAccessor"
  | NewPrivateSymbol -> "NewPrivateSymbol"
  | GetProperty -> "GetProperty"
  | SetProperty -> "SetProperty"
  | DefineProperty -> "DefineProperty"
  | GetNamedProperty -> "GetNamedProperty"
  | SetNamedProperty -> "SetNamedProperty"
  | DefineNamedProperty -> "DefineNamedProperty"
  | GetSuperProperty -> "GetSuperProperty"
  | GetNamedSuperProperty -> "GetNamedSuperProperty"
  | SetSuperProperty -> "SetSuperProperty"
  | DeleteProperty -> "DeleteProperty"
  | DeleteBinding -> "DeleteBinding"
  | GetPrivateProperty -> "GetPrivateProperty"
  | SetPrivateProperty -> "SetPrivateProperty"
  | DefinePrivateProperty -> "DefinePrivateProperty"
  | SetArrayProperty -> "SetArrayProperty"
  | SetPrototypeOf -> "SetPrototypeOf"
  | CopyDataProperties -> "CopyDataProperties"
  | GetMethod -> "GetMethod"
  | PushLexicalScope -> "PushLexicalScope"
  | PushFunctionScope -> "PushFunctionScope"
  | PushWithScope -> "PushWithScope"
  | PopScope -> "PopScope"
  | DupScope -> "DupScope"
  | LoadFromScope -> "LoadFromScope"
  | StoreToScope -> "StoreToScope"
  | LoadFromModule -> "LoadFromModule"
  | StoreToModule -> "StoreToModule"
  | Throw -> "Throw"
  | RestParameter -> "RestParameter"
  | GetSuperConstructor -> "GetSuperConstructor"
  | CheckTdz -> "CheckTdz"
  | CheckThisInitialized -> "CheckThisInitialized"
  | CheckSuperAlreadyCalled -> "CheckSuperAlreadyCalled"
  | CheckIteratorResultObject -> "CheckIteratorResultObject"
  | ErrorConst -> "ErrorConst"
  | ErrorDeleteSuperProperty -> "ErrorDeleteSuperProperty"
  | ErrorIteratorNoThrowMethod -> "ErrorIteratorNoThrowMethod"
  | NewForInIterator -> "NewForInIterator"
  | ForInNext -> "ForInNext"
  | GetIterator -> "GetIterator"
  | GetAsyncIterator -> "GetAsyncIterator"
  | IteratorNext -> "IteratorNext"
  | IteratorUnpackResult -> "IteratorUnpackResult"
  | IteratorClose -> "IteratorClose"
  | AsyncIteratorCloseStart -> "AsyncIteratorCloseStart"
  | AsyncIteratorCloseFinish -> "AsyncIteratorCloseFinish"
  | GeneratorStart -> "GeneratorStart"
  | Yield -> "Yield"
  | NewPromise -> "NewPromise"
  | Await -> "Await"
  | ResolvePromise -> "ResolvePromise"
  | RejectPromise -> "RejectPromise"
  | ImportMeta -> "ImportMeta"
  | DynamicImport -> "DynamicImport"

(* {1 Flag Types} *)

module DefinePropertyFlags = struct
  let needs_name = 0x1
  let getter = 0x2
  let setter = 0x4
end

module DefinePrivatePropertyFlags = struct
  let method_ = 0x1
  let getter = 0x2
  let setter = 0x4
end

module EvalFlags = struct
  let in_function = 0x1
  let in_method = 0x2
  let in_static = 0x4
  let in_derived_constructor = 0x8
  let in_static_initializer = 0x10
  let in_class_field_initializer = 0x20
end
