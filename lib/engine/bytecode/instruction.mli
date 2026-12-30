(** Bytecode instruction set for the JavaScript engine.

    Based on brimstone's ~140 opcodes with variable-width operand encoding
    (Narrow/Wide/ExtraWide). Register-based architecture with signed register
    indices (positive = arguments, negative = locals). *)

(** {1 Operand Types} *)

type register = int
(** Signed stack slot index relative to frame pointer. Positive values (>= 8) =
    arguments. Negative values (-1 - n) = local registers. Special: 3=scope,
    5=closure, 7=this. *)

type constant_index = int
(** Index into the per-function constant table. *)

(** {1 Register Encoding} *)

val scope_register : int
val closure_register : int
val this_register : int
val first_argument : int
val encode_argument : int -> register
val encode_local : int -> register
val consecutive_local : register -> int -> register

val decode_register :
  register -> [ `Argument of int | `Local of int | `Special of int ]

(** {1 Width Encoding} *)

type width = Narrow | Wide | ExtraWide

val width_bytes : width -> int

(** {1 Operand Specification} *)

type operand_kind = ORegister | OUInt | OSInt | OConstantIndex

(** {1 Opcode Definition} *)

type opcode =
  | WidePrefix
  | ExtraWidePrefix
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
  | Call
  | CallWithReceiver
  | CallVarargs
  | CallMaybeEval
  | CallMaybeEvalVarargs
  | Construct
  | ConstructVarargs
  | DefaultSuperCall
  | Ret
  | Add
  | Sub
  | Mul
  | Div
  | Rem
  | Exp
  | BitAnd
  | BitOr
  | BitXor
  | ShiftLeft
  | ShiftRightArithmetic
  | ShiftRightLogical
  | LooseEqual
  | LooseNotEqual
  | StrictEqual
  | StrictNotEqual
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual
  | Neg
  | Inc
  | Dec
  | LogNot
  | BitNot
  | TypeOf
  | In
  | InstanceOf
  | ToNumber
  | ToNumeric
  | ToString
  | ToPropertyKey
  | ToObject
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
  | PushLexicalScope
  | PushFunctionScope
  | PushWithScope
  | PopScope
  | DupScope
  | LoadFromScope
  | StoreToScope
  | LoadFromModule
  | StoreToModule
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
  | NewForInIterator
  | ForInNext
  | GetIterator
  | GetAsyncIterator
  | IteratorNext
  | IteratorUnpackResult
  | IteratorClose
  | AsyncIteratorCloseStart
  | AsyncIteratorCloseFinish
  | GeneratorStart
  | Yield
  | NewPromise
  | Await
  | ResolvePromise
  | RejectPromise
  | ImportMeta
  | DynamicImport

(** {1 Opcode Encoding} *)

val opcode_to_int : opcode -> int
val int_to_opcode : int -> opcode
val num_opcodes : int

(** {1 Operand Specifications} *)

val operands : opcode -> operand_kind array
(** Returns the operand kinds for each opcode. *)

(** {1 Opcode Names} *)

val opcode_name : opcode -> string

(** {1 Flag Types} *)

module DefinePropertyFlags : sig
  val needs_name : int
  val getter : int
  val setter : int
end

module DefinePrivatePropertyFlags : sig
  val method_ : int
  val getter : int
  val setter : int
end

module EvalFlags : sig
  val in_function : int
  val in_method : int
  val in_static : int
  val in_derived_constructor : int
  val in_static_initializer : int
  val in_class_field_initializer : int
end
