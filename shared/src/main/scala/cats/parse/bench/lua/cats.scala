package cats.parse.bench.lua

import _root_.cats.parse.{Parser as P, Parser0 as P0}
import AST.*

object cats {
  private def repSepNonCommittal[A](element: P[A], sep: P[?]): P[List[A]] =
    (element ~ (sep *> element).backtrack.rep0).map {
      case (head, tail) => head :: tail
    }

  // Character classes
  private val alphaChar: P[Char] = P.charIn('a' to 'z') | P.charIn('A' to 'Z')
  private val digitChar: P[Char] = P.charIn('0' to '9')
  private val hexDigitChar: P[Char] = digitChar | P.charIn('a' to 'f') | P.charIn('A' to 'F')
  private val identStartChar: P[Char] = alphaChar | P.charIn('_')
  private val identContChar: P[Char] = identStartChar | digitChar

  // Whitespace and comments
  private val lineComment: P[Unit] = P.string("--") *> P.charsWhile0(c => c != '\n').void
  private val longBracketOpen: P[String] = (P.char('[') *> P.char('=').rep0.string <* P.char('[')).backtrack
  private def longBracketClose(level: String): P[Unit] = P.string("]" + level + "]").void
  private val longComment: P[Unit] = (P.string("--") *> longBracketOpen).backtrack.flatMap { level =>
    ((!longBracketClose(level)).with1 *> P.anyChar).rep0.void *> longBracketClose(level)
  }
  private val wsChars: P0[Unit] = P.charIn(" \t\r\n").rep0.void
  private val comment: P[Unit] = longComment | lineComment
  private val ws: P0[Unit] = (wsChars *> (comment *> wsChars).rep0).void

  private val keywords: Set[String] = Set(
    "and", "break", "do", "else", "elseif", "end",
    "false", "for", "function", "goto", "if", "in",
    "local", "nil", "not", "or", "repeat", "return",
    "then", "true", "until", "while"
  )

  private def kw(s: String): P[Unit] = (P.string(s) <* (!identContChar)).backtrack
  private def W(s: String): P[Unit] = P.string(s) <* ws

  // Names (identifiers)
  private val name: P[String] =
    ((identStartChar ~ identContChar.rep0).string.filter(!keywords.contains(_)) <* ws).backtrack

  // Numerals
  private val hexNumber: P[Unit] = (
    (P.char('0') *> P.charIn("xX")).backtrack *> (hexDigitChar | P.char('_')).rep.void *>
    (P.char('.') *> (hexDigitChar | P.char('_')).rep.void).? *>
    (P.charIn("pP") *> P.charIn("+-").? *> digitChar.rep.void).?
  ).void

  private val decNumber: P[Unit] = (
    (digitChar.rep.void *>
      (P.char('.') *> digitChar.rep.void).? *>
      (P.charIn("eE") *> P.charIn("+-").? *> digitChar.rep.void).?) |
    (P.char('.') *> digitChar.rep.void *>
      (P.charIn("eE") *> P.charIn("+-").? *> digitChar.rep.void).?)
  ).void

  private val numeral: P[Exp] = (hexNumber | decNumber).string.map(Exp.Numeral.apply) <* ws

  // Strings
  private val shortStringDouble: P[String] =
    P.char('"') *> ((P.char('\\') *> P.anyChar) | P.charWhere(c => c != '"' && c != '\\')).rep0.string <* P.char('"')

  private val shortStringSingle: P[String] =
    P.char('\'') *> ((P.char('\\') *> P.anyChar) | P.charWhere(c => c != '\'' && c != '\\')).rep0.string <* P.char('\'')

  private val shortString: P[String] = shortStringDouble | shortStringSingle

  private val longString: P[String] = longBracketOpen.flatMap { level =>
    ((!longBracketClose(level)).with1 *> P.anyChar).rep0.string <* longBracketClose(level)
  }

  private val literalString: P[String] = (shortString | longString) <* ws

  // Type alias for suffix chain
  private type Suffix = PrefixExp => PrefixExp

  // Mutually recursive parsers using lazy val + P.defer
  private lazy val exp: P[Exp] = P.defer(orExp)
  private lazy val prefixExp: P[PrefixExp] = P.defer(prefixExpImpl)
  private lazy val block: P0[Block] = P.defer0(blockImpl)

  // Block
  private lazy val blockImpl: P0[Block] =
    (ws *> stat.rep0 ~ retStat.?).map { case (stats, ret) => Block(stats, ret) }

  private lazy val retStat: P[RetStat] =
    (kw("return") *> ws *> exp.repSep0(W(",")) <* (P.char(';') <* ws).?).map(exps => RetStat(exps))

  // Statements
  private lazy val stat: P[Stat] = P.oneOf(List(
    W(";").as(Stat.Empty),
    ifStat,
    whileStat,
    doStat,
    forStat,
    repeatStat,
    functionDefStat,
    localStat,
    labelStat,
    (kw("break") <* ws).as(Stat.Break),
    gotoStat,
    assignOrCallStat
  ))

  private lazy val ifStat: P[Stat] =
    ((kw("if") *> ws *> exp) ~ (kw("then") *> ws *> block) ~
      (kw("elseif") *> ws *> exp ~ (kw("then") *> ws *> block)).rep0 ~
      (kw("else") *> ws *> block).? <*
      kw("end") <* ws).map { case (((cond, body), elseIfs), elseBody) =>
      Stat.IfStat(cond, body, elseIfs, elseBody)
    }

  private lazy val whileStat: P[Stat] =
    ((kw("while") *> ws *> exp) ~ (kw("do") *> ws *> block) <* kw("end") <* ws)
      .map { case (cond, body) => Stat.WhileLoop(cond, body) }

  private lazy val doStat: P[Stat] =
    (kw("do") *> ws *> block <* kw("end") <* ws).map(Stat.DoBlock.apply)

  private lazy val repeatStat: P[Stat] =
    ((kw("repeat") *> ws *> block) ~ (kw("until") *> ws *> exp))
      .map { case (body, cond) => Stat.RepeatLoop(body, cond) }

  private lazy val numericForBody: P[Stat] =
    (((name <* W("=")).backtrack ~ exp) ~ (W(",") *> exp) ~ (W(",") *> exp).? ~ (kw("do") *> ws *> block))
      .map { case ((((n, init), limit), step), body) => Stat.NumericFor(n, init, limit, step, body) }

  private lazy val genericForBody: P[Stat] =
    (name.repSep(W(",")) ~ (kw("in") *> ws *> exp.repSep(W(","))) ~ (kw("do") *> ws *> block))
      .map { case ((names, exps), body) => Stat.GenericFor(names.toList, exps.toList, body) }

  private lazy val forStat: P[Stat] =
    kw("for") *> ws *> (numericForBody | genericForBody) <* kw("end") <* ws

  private lazy val functionDefStat: P[Stat] =
    (kw("function") *> ws *> funcName ~ funcBody)
      .map { case (n, b) => Stat.FunctionDef(n, b) }

  private lazy val localFunctionDef: P[Stat] =
    (kw("function") *> ws *> name ~ funcBody)
      .map { case (n, b) => Stat.LocalFunctionDef(n, b) }

  private lazy val attName: P[AttName] =
    (name ~ (W("<") *> name <* W(">")).?)
      .map { case (n, a) => AttName(n, a) }

  private lazy val localAssign: P[Stat] =
    (attName.repSep(W(",")) ~ (W("=") *> exp.repSep(W(","))).?)
      .map { case (names, exps) => Stat.LocalAssign(names.toList, exps.map(_.toList)) }

  private lazy val localStat: P[Stat] =
    kw("local") *> ws *> (localFunctionDef | localAssign)

  private lazy val labelStat: P[Stat] =
    (W("::") *> name <* W("::")).map(Stat.Label.apply)

  private lazy val gotoStat: P[Stat] =
    (kw("goto") *> ws *> name).map(Stat.Goto.apply)

  // Assignment or function call
  private lazy val assignOrCallStat: P[Stat] =
    (prefixExp ~ (W(",") *> varExpr).rep0 ~ (W("=") *> exp.repSep(W(","))).?).mapFilter {
      case ((pe, extraVars), Some(exps)) =>
        pe match {
          case PrefixExp.VarPE(v) =>
            Some(Stat.Assign((v :: extraVars), exps.toList))
          case _ => None
        }
      case ((PrefixExp.FunctionCallPE(fc), extraVars), None) if extraVars.isEmpty =>
        Some(Stat.FunctionCallStat(fc))
      case _ => None
    }

  // Var from prefixExp
  private lazy val varExpr: P[Var] = prefixExp.mapFilter {
    case PrefixExp.VarPE(v) => Some(v)
    case _ => None
  }

  // Args
  private lazy val args: P[Args] = P.oneOf(List(
    (W("(") *> exp.repSep0(W(",")) <* W(")")).map(exps => Args.ExpArgs(exps)),
    tableConstructor.map(Args.TableArg.apply),
    literalString.map(Args.StringArg.apply)
  ))

  // Table constructors
  private lazy val fieldSep: P[Unit] = W(",") | W(";")

  private lazy val field: P[Field] = P.oneOf(List(
    ((name <* W("=")).backtrack ~ exp).map {
      case (n, v) => Field.NamedField(n, v)
    },
    exp.map(Field.PositionalField.apply),
    ((W("[") *> exp <* W("]") <* W("=")) ~ exp).map {
      case (k, v) => Field.IndexedField(k, v)
    }
  ))

  private lazy val fieldList: P[List[Field]] =
    (repSepNonCommittal(field, fieldSep) <* fieldSep.?).map(_.toList)

  private lazy val tableConstructor: P[List[Field]] =
    (W("{") *> fieldList.? <* W("}")).map(_.getOrElse(Nil))

  // Function body
  private lazy val funcBody: P[FuncBody] =
    ((W("(") *> parList <* W(")")) ~ block <* kw("end") <* ws)
      .map { case (pl, b) => FuncBody(pl, b) }

  private lazy val parList: P0[ParList] = P.oneOf0(List(
    (repSepNonCommittal(name, W(",")) ~ (W(",") ~ W("...")).void.?).map { case (names, varargs) => ParList(names, varargs.isDefined) },
    W("...").as(ParList(Nil, true)),
    P.pure(ParList(Nil, false))
  ))

  // Function name
  private lazy val funcName: P[FuncName] =
    (name ~ (W(".") *> name).rep0 ~ (W(":") *> name).?)
      .map { case ((first, rest), method) => FuncName(first :: rest, method) }

  // Prefix expressions - handle left recursion via suffix chain
  private lazy val prefixExpBase: P[PrefixExp] = P.oneOf(List(
    (W("(") *> exp <* W(")")).map(e => PrefixExp.Parens(e)),
    name.map(n => PrefixExp.VarPE(Var.NameVar(n)))
  ))

  private lazy val suffix: P[Suffix] = P.oneOf(List(
    // Method call: ':' Name args
    ((P.char(':') *> !P.char(':')).backtrack *> ws *> name ~ args).map { case (m, a) =>
      (pe: PrefixExp) => PrefixExp.FunctionCallPE(FunctionCall.MethodCall(pe, m, a))
    },
    // Function call: args
    args.map { a =>
      (pe: PrefixExp) => PrefixExp.FunctionCallPE(FunctionCall.NormalCall(pe, a))
    },
    // Index: '[' exp ']'
    (W("[") *> exp <* W("]")).map { idx =>
      (pe: PrefixExp) => PrefixExp.VarPE(Var.IndexVar(pe, idx))
    },
    // Field access: '.' Name
    ((P.char('.') *> !P.char('.')).backtrack *> ws *> name).map { n =>
      (pe: PrefixExp) => PrefixExp.VarPE(Var.FieldVar(pe, n))
    }
  ))

  private lazy val prefixExpImpl: P[PrefixExp] =
    (prefixExpBase ~ suffix.rep0).map { case (base, suffixes) =>
      suffixes.foldLeft(base) { (pe, s) => s(pe) }
    }

  // Expressions with operator precedence
  private lazy val orExp: P[Exp] =
    (andExp ~ (kw("or") *> ws *> andExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.Or, l, r))
    }

  private lazy val andExp: P[Exp] =
    (compExp ~ (kw("and") *> ws *> compExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.And, l, r))
    }

  private lazy val compOp: P[BinaryOp] = P.oneOf(List(
    W("<=").as(BinaryOp.Le),
    W(">=").as(BinaryOp.Ge),
    W("~=").as(BinaryOp.Ne),
    W("==").as(BinaryOp.Eq),
    W("<").as(BinaryOp.Lt),
    W(">").as(BinaryOp.Gt)
  ))

  private lazy val compExp: P[Exp] =
    (borExp ~ (compOp ~ borExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  private lazy val borExp: P[Exp] =
    (bxorExp ~ (W("|") *> bxorExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BOr, l, r))
    }

  private lazy val bxorExp: P[Exp] =
    (bandExp ~ ((P.char('~').soft <* (!P.char('=')) <* ws) *> bandExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BXor, l, r))
    }

  private lazy val bandExp: P[Exp] =
    (shiftExp ~ (W("&") *> shiftExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BAnd, l, r))
    }

  private lazy val shiftOp: P[BinaryOp] = P.oneOf(List(
    W("<<").as(BinaryOp.Shl),
    W(">>").as(BinaryOp.Shr)
  ))

  private lazy val shiftExp: P[Exp] =
    (concatExp ~ (shiftOp ~ concatExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  // Right-associative concat
  private lazy val concatExp: P[Exp] =
    (addExp ~ (W("..") *> P.defer(concatExp)).?).map {
      case (left, Some(right)) => Exp.BinOp(BinaryOp.Concat, left, right)
      case (left, None) => left
    }

  private lazy val addOp: P[BinaryOp] = P.oneOf(List(
    W("+").as(BinaryOp.Add),
    (P.char('-').soft <* (!P.char('-')) <* ws).as(BinaryOp.Sub)
  ))

  private lazy val addExp: P[Exp] =
    (mulExp ~ (addOp ~ mulExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  private lazy val mulOp: P[BinaryOp] = P.oneOf(List(
    W("//").as(BinaryOp.IDiv),
    W("*").as(BinaryOp.Mul),
    W("/").as(BinaryOp.Div),
    W("%").as(BinaryOp.Mod)
  ))

  private lazy val mulExp: P[Exp] =
    (unaryExp ~ (mulOp ~ unaryExp).rep0).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  private lazy val unaryExp: P[Exp] = P.oneOf(List(
    ((P.char('-').soft <* (!P.char('-')) <* ws) *> P.defer(unaryExp)).map(e => Exp.UnOp(UnaryOp.Neg, e)),
    (kw("not") *> ws *> P.defer(unaryExp)).map(e => Exp.UnOp(UnaryOp.Not, e)),
    (W("#") *> P.defer(unaryExp)).map(e => Exp.UnOp(UnaryOp.Len, e)),
    ((P.char('~').soft <* (!P.char('='))) *> ws *> P.defer(unaryExp)).map(e => Exp.UnOp(UnaryOp.BNot, e)),
    powExp
  ))

  // Right-associative power
  private lazy val powExp: P[Exp] =
    (atomExp ~ (W("^") *> P.defer(unaryExp)).?).map {
      case (left, Some(right)) => Exp.BinOp(BinaryOp.Pow, left, right)
      case (left, None) => left
    }

  private lazy val atomExp: P[Exp] = P.oneOf(List(
    (kw("nil") *> ws.as(Exp.NilLit)),
    (kw("false") *> ws.as(Exp.FalseLit)),
    (kw("true") *> ws.as(Exp.TrueLit)),
    W("...").as(Exp.VarArgs),
    numeral,
    literalString.map(Exp.LiteralString.apply),
    (kw("function") *> ws *> funcBody).map(Exp.FunctionDefExp.apply),
    tableConstructor.map(fs => Exp.TableConstructor(fs)),
    prefixExp.map(Exp.PrefixExpExp.apply)
  ))

  // Chunk = ws block End
  private lazy val chunk: P0[Chunk] = (ws *> block <* P.end).map(Chunk.apply)

  // Public parse method
  def parse(input: String): Either[String, Chunk] = {
    chunk.parseAll(input).left.map(_.toString())
  }
}
