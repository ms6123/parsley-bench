package cats.parse.bench.lua

import _root_.fastparse.*
import _root_.fastparse.NoWhitespace.*
import AST.*

import scala.io.Source

object fastparse {

  // Whitespace and comments
  private def lineComment[$: P] = P("--" ~ (!"\n" ~ AnyChar).rep)
  private def longBracketOpen[$: P] = P("[" ~ "=".rep.! ~ "[")
  private def longBracketClose(level: String)(using P[Any]) = P("]" ~ level ~ "]")
  private def longComment[$: P] = P("--" ~ longBracketOpen.flatMap { level =>
    (!longBracketClose(level) ~ AnyChar).rep ~ longBracketClose(level)
  })
  private def ws[$: P] = P((CharsWhileIn(" \t\r\n", 0) ~ (longComment | lineComment) ~ CharsWhileIn(" \t\r\n", 0)).rep ~ CharsWhileIn(" \t\r\n", 0))

  private def kw[$: P](s: String) = P(s ~ !CharIn("a-zA-Z0-9_"))
  private def W[$: P](s: String) = P(s ~ ws)

  // Names (identifiers)
  private def name[$: P]: P[String] =
    P(!kw("and") ~ !kw("break") ~ !kw("do") ~ !kw("else") ~ !kw("elseif") ~ !kw("end") ~
      !kw("false") ~ !kw("for") ~ !kw("function") ~ !kw("goto") ~ !kw("if") ~ !kw("in") ~
      !kw("local") ~ !kw("nil") ~ !kw("not") ~ !kw("or") ~ !kw("repeat") ~ !kw("return") ~
      !kw("then") ~ !kw("true") ~ !kw("until") ~ !kw("while") ~
      (CharIn("a-zA-Z_") ~ CharsWhileIn("a-zA-Z0-9_", 0)).! ~ ws)

  // Numerals
  private def hexNumber[$: P] = P("0" ~ CharIn("xX") ~ CharsWhileIn("0-9a-fA-F_") ~ ("." ~ CharsWhileIn("0-9a-fA-F_")).? ~ (CharIn("pP") ~ CharIn("+\\-").? ~ CharsWhileIn("0-9")).?)
  private def decNumber[$: P] = P(CharsWhileIn("0-9") ~ ("." ~ CharsWhileIn("0-9")).? ~ (CharIn("eE") ~ CharIn("+\\-").? ~ CharsWhileIn("0-9")).? | "." ~ CharsWhileIn("0-9") ~ (CharIn("eE") ~ CharIn("+\\-").? ~ CharsWhileIn("0-9")).?)
  private def numeral[$: P]: P[Exp] = P((hexNumber | decNumber).! ~ ws).map(Exp.Numeral.apply)

  // Strings
  private def shortString[$: P]: P[String] = P(
    ("\"" ~/ (("\\" ~ AnyChar) | (!CharIn("\"\\\\") ~ AnyChar)).rep.! ~ "\"") |
    ("'" ~/ (("\\" ~ AnyChar) | (!CharIn("'\\\\") ~ AnyChar)).rep.! ~ "'")
  )

  private def longString[$: P]: P[String] = P(
    longBracketOpen.flatMap { level =>
      (!longBracketClose(level) ~ AnyChar).rep.! ~ longBracketClose(level)
    }
  )

  private def literalString[$: P]: P[String] = P((shortString | longString) ~ ws)

  // Expressions - operator precedence parsing
  // Precedence (low to high):
  //  1: or
  //  2: and
  //  3: < > <= >= ~= ==
  //  4: |
  //  5: ~
  //  6: &
  //  7: << >>
  //  8: .. (right assoc)
  //  9: + -
  // 10: * / // %
  // 11: unary (not # - ~)
  // 12: ^ (right assoc)

  private def exp[$: P]: P[Exp] = P(orExp)

  private def orExp[$: P]: P[Exp] = P(andExp ~ (W("or") ~/ andExp).rep).map {
    case (head, tail) => tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.Or, l, r))
  }

  private def andExp[$: P]: P[Exp] = P(compExp ~ (W("and") ~/ compExp).rep).map {
    case (head, tail) => tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.And, l, r))
  }

  private def compOp[$: P]: P[BinaryOp] = P(
    W("<=").map(_ => BinaryOp.Le) |
    W(">=").map(_ => BinaryOp.Ge) |
    W("~=").map(_ => BinaryOp.Ne) |
    W("==").map(_ => BinaryOp.Eq) |
    W("<").map(_ => BinaryOp.Lt) |
    W(">").map(_ => BinaryOp.Gt)
  )
  private def compExp[$: P]: P[Exp] = P(borExp ~ (compOp ~ borExp).rep).map {
    case (head, tail) => tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
  }

  private def borExp[$: P]: P[Exp] = P(bxorExp ~ (W("|") ~/ bxorExp).rep).map {
    case (head, tail) => tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BOr, l, r))
  }

  private def bxorExp[$: P]: P[Exp] = P(bandExp ~ (("~" ~ !"=" ~ ws) ~/ bandExp).rep).map {
    case (head, tail) => tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BXor, l, r))
  }

  private def bandExp[$: P]: P[Exp] = P(shiftExp ~ (W("&") ~/ shiftExp).rep).map {
    case (head, tail) => tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BAnd, l, r))
  }

  private def shiftOp[$: P]: P[BinaryOp] = P(
    W("<<").map(_ => BinaryOp.Shl) |
    W(">>").map(_ => BinaryOp.Shr)
  )
  private def shiftExp[$: P]: P[Exp] = P(concatExp ~ (shiftOp ~ concatExp).rep).map {
    case (head, tail) => tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
  }

  // Right-associative concat
  private def concatExp[$: P]: P[Exp] = P(addExp ~ (W("..") ~/ concatExp).?).map {
    case (left, Some(right)) => Exp.BinOp(BinaryOp.Concat, left, right)
    case (left, None) => left
  }

  private def addOp[$: P]: P[BinaryOp] = P(
    W("+").map(_ => BinaryOp.Add) |
    (W("-") ~ !W("-")).map(_ => BinaryOp.Sub)
  )
  private def addExp[$: P]: P[Exp] = P(mulExp ~ (addOp ~ mulExp).rep).map {
    case (head, tail) => tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
  }

  private def mulOp[$: P]: P[BinaryOp] = P(
    W("//").map(_ => BinaryOp.IDiv) |
    W("*").map(_ => BinaryOp.Mul) |
    W("/").map(_ => BinaryOp.Div) |
    W("%").map(_ => BinaryOp.Mod)
  )
  private def mulExp[$: P]: P[Exp] = P(unaryExp ~ (mulOp ~ unaryExp).rep).map {
    case (head, tail) => tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
  }

  private def unaryExp[$: P]: P[Exp] = P(
    (W("-") ~ !W("-") ~ unaryExp).map(e => Exp.UnOp(UnaryOp.Neg, e)) |
    (kw("not") ~ ws ~/ unaryExp).map(e => Exp.UnOp(UnaryOp.Not, e)) |
    (W("#") ~ unaryExp).map(e => Exp.UnOp(UnaryOp.Len, e)) |
    (W("~") ~ unaryExp).map(e => Exp.UnOp(UnaryOp.BNot, e)) |
    powExp
  )

  // Right-associative power
  private def powExp[$: P]: P[Exp] = P(atomExp ~ (W("^") ~/ unaryExp).?).map {
    case (left, Some(right)) => Exp.BinOp(BinaryOp.Pow, left, right)
    case (left, None) => left
  }

  private def atomExp[$: P]: P[Exp] = P(
    kw("nil") ~ ws ~/ Pass.map(_ => Exp.NilLit) |
    kw("false") ~ ws ~/ Pass.map(_ => Exp.FalseLit) |
    kw("true") ~ ws ~/ Pass.map(_ => Exp.TrueLit) |
    W("...").map(_ => Exp.VarArgs) |
    numeral |
    literalString.map(Exp.LiteralString.apply) |
    (kw("function") ~ ws ~/ funcBody).map(Exp.FunctionDefExp.apply) |
    tableConstructor.map(fs => Exp.TableConstructor(fs)) |
    prefixExp.map(Exp.PrefixExpExp.apply)
  )

  // Prefix expressions and function calls - mutual left recursion handled via suffix chain
  private def prefixExp[$: P]: P[PrefixExp] = P(
    prefixExpBase ~ suffixChain
  ).map { case (base, suffixes) =>
    suffixes.foldLeft(base) { (pe, suffix) => suffix(pe) }
  }

  private def prefixExpBase[$: P]: P[PrefixExp] = P(
    (W("(") ~/ exp ~ W(")")).map(e => PrefixExp.Parens(e)) |
    name.map(n => PrefixExp.VarPE(Var.NameVar(n)))
  )

  private type Suffix = PrefixExp => PrefixExp

  private def suffixChain[$: P]: P[Seq[Suffix]] = P(suffix.rep)

  private def suffix[$: P]: P[Suffix] = P(
    // Method call: ':' Name args
    (W(":") ~ name ~ args).map { case (m, a) =>
      (pe: PrefixExp) => PrefixExp.FunctionCallPE(FunctionCall.MethodCall(pe, m, a))
    } |
    // Function call: args
    args.map { a =>
      (pe: PrefixExp) => PrefixExp.FunctionCallPE(FunctionCall.NormalCall(pe, a))
    } |
    // Index: '[' exp ']'
    (W("[") ~ exp ~ W("]")).map { idx =>
      (pe: PrefixExp) => PrefixExp.VarPE(Var.IndexVar(pe, idx))
    } |
    // Field access: '.' Name
    (W(".") ~ name).map { n =>
      (pe: PrefixExp) => PrefixExp.VarPE(Var.FieldVar(pe, n))
    }
  )

  // Extract var from prefixExp
  private def varExpr[$: P]: P[Var] = P(prefixExp).flatMap {
    case PrefixExp.VarPE(v) => Pass.map(_ => v)
    case _ => Fail
  }

  // Args
  private def args[$: P]: P[Args] = P(
    (W("(") ~ exp.rep(sep = W(",")) ~ W(")")).map(exps => Args.ExpArgs(exps.toList)) |
    tableConstructor.map(Args.TableArg.apply) |
    literalString.map(Args.StringArg.apply)
  )

  // Table constructors
  private def tableConstructor[$: P]: P[List[Field]] = P(
    W("{") ~/ fieldList.? ~ W("}")
  ).map(_.getOrElse(Nil))

  private def fieldList[$: P]: P[List[Field]] = P(
    field.rep(1, sep = fieldSep) ~ fieldSep.?
  ).map(_.toList)

  private def fieldSep[$: P] = P(W(",") | W(";"))

  private def field[$: P]: P[Field] = P(
    (W("[") ~ exp ~ W("]") ~ W("=") ~ exp).map { case (k, v) => Field.IndexedField(k, v) } |
    (name ~ W("=") ~ exp).map { case (n, v) => Field.NamedField(n, v) } |
    exp.map(Field.PositionalField.apply)
  )

  // Function body
  private def funcBody[$: P]: P[FuncBody] = P(
    W("(") ~/ parList ~ W(")") ~ block ~ kw("end") ~ ws
  ).map { case (pl, b) => FuncBody(pl, b) }

  private def parList[$: P]: P[ParList] = P(
    (name.rep(1, sep = W(",")) ~ W(",") ~ W("...")).map { names =>
      ParList(names.toList, true)
    } |
    (name.rep(1, sep = W(","))).map { names =>
      ParList(names.toList, false)
    } |
    W("...").map(_ => ParList(Nil, true)) |
    Pass.map(_ => ParList(Nil, false))
  )

  // Function name
  private def funcName[$: P]: P[FuncName] = P(
    name ~ (W(".") ~ name).rep ~ (W(":") ~ name).?
  ).map { case (first, rest, method) =>
    FuncName((first +: rest).toList, method)
  }

  // Block
  private def block[$: P]: P[Block] = P(
    ws ~ stat.rep ~ retStat.?
  ).map { case (stats, ret) => Block(stats.toList, ret) }

  private def retStat[$: P]: P[RetStat] = P(
    kw("return") ~ ws ~/ exp.rep(sep = W(",")) ~ W(";").?
  ).map(exps => RetStat(exps.toList))

  // Statements
  private def stat[$: P]: P[Stat] = P(
    W(";").map(_ => Stat.Empty) |
    ifStat |
    whileStat |
    doStat |
    forStat |
    repeatStat |
    functionDefStat |
    localStat |
    labelStat |
    (kw("break") ~ ws).map(_ => Stat.Break) |
    gotoStat |
    assignOrCallStat
  )

  private def ifStat[$: P]: P[Stat] = P(
    kw("if") ~ ws ~/ exp ~ kw("then") ~ ws ~ block ~
    (kw("elseif") ~ ws ~ exp ~ kw("then") ~ ws ~ block).rep ~
    (kw("else") ~ ws ~ block).? ~
    kw("end") ~ ws
  ).map { case (cond, body, elseIfs, elseBody) =>
    Stat.IfStat(cond, body, elseIfs.map { case (e, b) => (e, b) }.toList, elseBody)
  }

  private def whileStat[$: P]: P[Stat] = P(
    kw("while") ~ ws ~/ exp ~ kw("do") ~ ws ~ block ~ kw("end") ~ ws
  ).map { case (cond, body) => Stat.WhileLoop(cond, body) }

  private def doStat[$: P]: P[Stat] = P(
    kw("do") ~ ws ~/ block ~ kw("end") ~ ws
  ).map(Stat.DoBlock.apply)

  private def repeatStat[$: P]: P[Stat] = P(
    kw("repeat") ~ ws ~/ block ~ kw("until") ~ ws ~ exp
  ).map { case (body, cond) => Stat.RepeatLoop(body, cond) }

  private def forStat[$: P]: P[Stat] = P(
    kw("for") ~ ws ~/ (numericForBody | genericForBody) ~ kw("end") ~ ws
  )

  private def numericForBody[$: P]: P[Stat] = P(
    name ~ W("=") ~ exp ~ W(",") ~ exp ~ (W(",") ~ exp).? ~ kw("do") ~ ws ~ block
  ).map { case (n, init, limit, step, body) => Stat.NumericFor(n, init, limit, step, body) }

  private def genericForBody[$: P]: P[Stat] = P(
    name.rep(1, sep = W(",")) ~ kw("in") ~ ws ~ exp.rep(1, sep = W(",")) ~ kw("do") ~ ws ~ block
  ).map { case (names, exps, body) => Stat.GenericFor(names.toList, exps.toList, body) }

  private def functionDefStat[$: P]: P[Stat] = P(
    kw("function") ~ ws ~/ funcName ~ funcBody
  ).map { case (n, b) => Stat.FunctionDef(n, b) }

  private def localStat[$: P]: P[Stat] = P(
    kw("local") ~ ws ~/ (localFunctionDef | localAssign)
  )

  private def localFunctionDef[$: P]: P[Stat] = P(
    kw("function") ~ ws ~/ name ~ funcBody
  ).map { case (n, b) => Stat.LocalFunctionDef(n, b) }

  private def attName[$: P]: P[AttName] = P(
    name ~ (W("<") ~ name ~ W(">")).?
  ).map { case (n, a) => AttName(n, a) }

  private def localAssign[$: P]: P[Stat] = P(
    attName.rep(1, sep = W(",")) ~ (W("=") ~ exp.rep(1, sep = W(","))).?
  ).map { case (names, exps) =>
    Stat.LocalAssign(names.toList, exps.map(_.toList))
  }

  private def labelStat[$: P]: P[Stat] = P(
    W("::") ~ name ~ W("::")
  ).map(Stat.Label.apply)

  private def gotoStat[$: P]: P[Stat] = P(
    kw("goto") ~ ws ~/ name
  ).map(Stat.Goto.apply)

  // Assignment or function call (both start with prefixExp)
  private def assignOrCallStat[$: P]: P[Stat] = P(
    prefixExp ~ (W(",") ~ varExpr).rep ~ (W("=") ~ exp.rep(1, sep = W(","))).?
  ).flatMap {
    case (pe, extraVars, Some(exps)) =>
      pe match {
        case PrefixExp.VarPE(v) =>
          Pass.map(_ => Stat.Assign((v +: extraVars).toList, exps.toList))
        case _ => Fail
      }
    case (PrefixExp.FunctionCallPE(fc), extraVars, None) if extraVars.isEmpty =>
      Pass.map(_ => Stat.FunctionCallStat(fc))
    case _ => Fail
  }

  // Top-level chunk
  def chunk[$: P]: P[Chunk] = P(
    ws ~ block ~ End
  ).map(Chunk.apply)

  // Public parse method
  def parse(input: String): Either[String, Chunk] = {
    _root_.fastparse.parse(input, chunk(using _)) match {
      case Parsed.Success(value, _) => Right(value)
      case f: Parsed.Failure => Left(f.msg)
    }
  }
}