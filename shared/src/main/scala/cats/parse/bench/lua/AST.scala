package cats.parse.bench.lua

object AST {

  // Top-level
  case class Chunk(block: Block)
  case class Block(stats: List[Stat], retstat: Option[RetStat])
  case class RetStat(exps: List[Exp])

  // Statements
  enum Stat {
    case Assign(vars: List[Var], exps: List[Exp])
    case FunctionCallStat(call: FunctionCall)
    case DoBlock(body: Block)
    case WhileLoop(cond: Exp, body: Block)
    case RepeatLoop(body: Block, cond: Exp)
    case IfStat(cond: Exp, thenBody: Block, elseIfs: List[(Exp, Block)], elseBody: Option[Block])
    case NumericFor(name: String, init: Exp, limit: Exp, step: Option[Exp], body: Block)
    case GenericFor(names: List[String], exps: List[Exp], body: Block)
    case FunctionDef(name: FuncName, body: FuncBody)
    case LocalFunctionDef(name: String, body: FuncBody)
    case LocalAssign(names: List[AttName], exps: Option[List[Exp]])
    case Label(name: String)
    case Break
    case Goto(name: String)
    case Empty
  }

  case class AttName(name: String, attrib: Option[String])
  case class FuncName(names: List[String], method: Option[String])
  case class FuncBody(params: ParList, body: Block)
  case class ParList(names: List[String], hasVarArgs: Boolean)

  // Variables
  enum Var {
    case NameVar(name: String)
    case IndexVar(obj: PrefixExp, index: Exp)
    case FieldVar(obj: PrefixExp, name: String)
  }

  // Expressions
  enum Exp {
    case NilLit
    case FalseLit
    case TrueLit
    case Numeral(value: String)
    case LiteralString(value: String)
    case VarArgs
    case FunctionDefExp(body: FuncBody)
    case PrefixExpExp(pe: PrefixExp)
    case TableConstructor(fields: List[Field])
    case BinOp(op: BinaryOp, left: Exp, right: Exp)
    case UnOp(op: UnaryOp, operand: Exp)
  }

  // Prefix expressions
  enum PrefixExp {
    case VarPE(v: Var)
    case FunctionCallPE(call: FunctionCall)
    case Parens(exp: Exp)
  }

  // Function calls
  enum FunctionCall {
    case NormalCall(func: PrefixExp, args: Args)
    case MethodCall(obj: PrefixExp, method: String, args: Args)
  }

  // Function arguments
  enum Args {
    case ExpArgs(exps: List[Exp])
    case TableArg(fields: List[Field])
    case StringArg(value: String)
  }

  // Table fields
  enum Field {
    case IndexedField(key: Exp, value: Exp)
    case NamedField(name: String, value: Exp)
    case PositionalField(value: Exp)
  }

  // Operators
  enum BinaryOp {
    case Add, Sub, Mul, Div, IDiv, Pow, Mod
    case BAnd, BXor, BOr, Shr, Shl
    case Concat
    case Lt, Le, Gt, Ge, Eq, Ne
    case And, Or
  }

  enum UnaryOp {
    case Neg, Not, Len, BNot
  }
}
