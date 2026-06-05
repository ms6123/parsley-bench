package cats.parse.bench.lua

import org.parboiled2._
import AST._

private class LuaParser(val input: ParserInput) extends Parser {

  // --- Characters & Helpers ---
  private val IdentStart = CharPredicate.Alpha ++ '_'
  private val IdentPart = CharPredicate.AlphaNum ++ '_'
  private val HexChars = CharPredicate.HexDigit ++ '_'
  private val DecChars = CharPredicate.Digit

  private val keywords = Set(
    "and", "break", "do", "else", "elseif", "end",
    "false", "for", "function", "goto", "if", "in",
    "local", "nil", "not", "or", "repeat", "return",
    "then", "true", "until", "while"
  )

  // --- Whitespace & Comments ---
  private def lineComment = rule { "--" ~ zeroOrMore(noneOf("\n")) }

  private def longBracketOpen: Rule1[String] = rule { "[" ~ capture(zeroOrMore('=')) ~ "[" }

  private def longBracketClose(level: String): Rule0 = rule { "]" ~ level ~ "]" }

  private def longComment = rule {
    "--" ~ longBracketOpen ~> { (level: String) =>
      zeroOrMore(!longBracketClose(level) ~ ANY) ~ longBracketClose(level)
    }
  }

  def ws: Rule0 = rule {
    zeroOrMore(
      anyOf(" \t\r\n") | longComment | lineComment
    )
  }

  private def kw(s: String) = rule { s ~ !IdentPart ~ ws }
  private def W(s: String)  = rule { s ~ ws }

  // --- Names (Identifiers) ---
  private def name: Rule1[String] = rule {
    capture(IdentStart ~ zeroOrMore(IdentPart)) ~> { (s: String) =>
      test(!keywords.contains(s)) ~ push(s)
    } ~ ws
  }

  // --- Numerals ---
  private def hexNumber = rule {
    "0" ~ anyOf("xX") ~ oneOrMore(HexChars) ~ optional("." ~ zeroOrMore(HexChars)) ~ optional(anyOf("pP") ~ optional(anyOf("+-")) ~ oneOrMore(DecChars))
  }

  private def decNumber = rule {
    (oneOrMore(DecChars) ~ optional("." ~ zeroOrMore(DecChars)) ~ optional(anyOf("eE") ~ optional(anyOf("+-")) ~ oneOrMore(DecChars))) |
        ("." ~ oneOrMore(DecChars) ~ optional(anyOf("eE") ~ optional(anyOf("+-")) ~ oneOrMore(DecChars)))
  }

  private def numeral: Rule1[Exp] = rule {
    capture(hexNumber | decNumber) ~ ws ~> ((s: String) => Exp.Numeral(s))
  }

  // --- Strings ---
  private def shortString: Rule1[String] = rule {
    ("\"" ~ capture(zeroOrMore("\\" ~ ANY | noneOf("\"\\"))) ~ "\"") |
        ("'" ~ capture(zeroOrMore("\\" ~ ANY | noneOf("'\\"))) ~ "'")
  }

  private def longString: Rule1[String] = rule {
    longBracketOpen ~> { (level: String) =>
      capture(zeroOrMore(!longBracketClose(level) ~ ANY)) ~ longBracketClose(level)
    }
  }

  private def literalString: Rule1[String] = rule { (shortString | longString) ~ ws }

  // --- Expressions (Precedence Parsing) ---
  private def exp: Rule1[Exp] = rule { orExp }

  private def orExp: Rule1[Exp] = rule {
    andExp ~ zeroOrMore(W("or") ~ andExp ~> ((l: Exp, r: Exp) => Exp.BinOp(BinaryOp.Or, l, r)))
  }

  private def andExp: Rule1[Exp] = rule {
    compExp ~ zeroOrMore(W("and") ~ compExp ~> ((l: Exp, r: Exp) => Exp.BinOp(BinaryOp.And, l, r)))
  }

  private def compOp: Rule1[BinaryOp] = rule {
    W("<=") ~ push(BinaryOp.Le) | W(">=") ~ push(BinaryOp.Ge) |
        W("~=") ~ push(BinaryOp.Ne) | W("==") ~ push(BinaryOp.Eq) |
        W("<")  ~ push(BinaryOp.Lt) | W(">")  ~ push(BinaryOp.Gt)
  }

  private def compExp: Rule1[Exp] = rule {
    borExp ~ zeroOrMore(compOp ~ borExp ~> ((l: Exp, op: BinaryOp, r: Exp) => Exp.BinOp(op, l, r)))
  }

  private def borExp: Rule1[Exp] = rule {
    bxorExp ~ zeroOrMore(W("|") ~ bxorExp ~> ((l: Exp, r: Exp) => Exp.BinOp(BinaryOp.BOr, l, r)))
  }

  private def bxorExp: Rule1[Exp] = rule {
    bandExp ~ zeroOrMore("~" ~ !"=" ~ ws ~ bandExp ~> ((l: Exp, r: Exp) => Exp.BinOp(BinaryOp.BXor, l, r)))
  }

  private def bandExp: Rule1[Exp] = rule {
    shiftExp ~ zeroOrMore(W("&") ~ shiftExp ~> ((l: Exp, r: Exp) => Exp.BinOp(BinaryOp.BAnd, l, r)))
  }

  private def shiftOp: Rule1[BinaryOp] = rule {
    W("<<") ~ push(BinaryOp.Shl) | W(">>") ~ push(BinaryOp.Shr)
  }

  private def shiftExp: Rule1[Exp] = rule {
    concatExp ~ zeroOrMore(shiftOp ~ concatExp ~> ((l: Exp, op: BinaryOp, r: Exp) => Exp.BinOp(op, l, r)))
  }

  // Right-associative concat
  private def concatExp: Rule1[Exp] = rule {
    addExp ~ optional(W("..") ~ concatExp ~> ((l: Exp, r: Exp) => Exp.BinOp(BinaryOp.Concat, l, r)))
  }

  private def addOp: Rule1[BinaryOp] = rule {
    W("+") ~ push(BinaryOp.Add) | W("-") ~ !W("-") ~ push(BinaryOp.Sub)
  }

  private def addExp: Rule1[Exp] = rule {
    mulExp ~ zeroOrMore(addOp ~ mulExp ~> ((l: Exp, op: BinaryOp, r: Exp) => Exp.BinOp(op, l, r)))
  }

  private def mulOp: Rule1[BinaryOp] = rule {
    W("//") ~ push(BinaryOp.IDiv) | W("*") ~ push(BinaryOp.Mul) |
        W("/")  ~ push(BinaryOp.Div)  | W("%") ~ push(BinaryOp.Mod)
  }

  private def mulExp: Rule1[Exp] = rule {
    unaryExp ~ zeroOrMore(mulOp ~ unaryExp ~> ((l: Exp, op: BinaryOp, r: Exp) => Exp.BinOp(op, l, r)))
  }

  private def unaryExp: Rule1[Exp] = rule {
    (W("-") ~ !W("-") ~ unaryExp ~> ((e: Exp) => Exp.UnOp(UnaryOp.Neg, e))) |
        (kw("not") ~ unaryExp ~> ((e: Exp) => Exp.UnOp(UnaryOp.Not, e))) |
        (W("#") ~ unaryExp ~> ((e: Exp) => Exp.UnOp(UnaryOp.Len, e))) |
        (W("~") ~ unaryExp ~> ((e: Exp) => Exp.UnOp(UnaryOp.BNot, e))) |
        powExp
  }

  // Right-associative power
  private def powExp: Rule1[Exp] = rule {
    atomExp ~ optional(W("^") ~ unaryExp ~> ((l: Exp, r: Exp) => Exp.BinOp(BinaryOp.Pow, l, r)))
  }

  private def atomExp: Rule1[Exp] = rule {
    kw("nil") ~ push(Exp.NilLit) |
        kw("false") ~ push(Exp.FalseLit) |
        kw("true") ~ push(Exp.TrueLit) |
        W("...") ~ push(Exp.VarArgs) |
        numeral |
        literalString ~> (Exp.LiteralString(_)) |
        (kw("function") ~ funcBody) ~> (Exp.FunctionDefExp(_)) |
        tableConstructor ~> (Exp.TableConstructor(_)) |
        prefixExp ~> (Exp.PrefixExpExp(_))
  }

  // Prefix expressions / function calls
  private def prefixExpBase: Rule1[PrefixExp] = rule {
    (W("(") ~ exp ~ W(")")) ~> (PrefixExp.Parens(_)) |
        name ~> ((n: String) => PrefixExp.VarPE(Var.NameVar(n)))
  }

  private def prefixExp: Rule1[PrefixExp] = rule {
    prefixExpBase ~ zeroOrMore(
      W(":") ~ name ~ args ~> ((pe: PrefixExp, m: String, a: Args) => PrefixExp.FunctionCallPE(FunctionCall.MethodCall(pe, m, a))) |
          args ~> ((pe: PrefixExp, a: Args) => PrefixExp.FunctionCallPE(FunctionCall.NormalCall(pe, a))) |
          W("[") ~ exp ~ W("]") ~> ((pe: PrefixExp, idx: Exp) => PrefixExp.VarPE(Var.IndexVar(pe, idx))) |
          W(".") ~ name ~> ((pe: PrefixExp, n: String) => PrefixExp.VarPE(Var.FieldVar(pe, n)))
    )
  }

  // Extract Var strictly
  private def varExpr: Rule1[Var] = rule {
    prefixExp ~> { (pe: PrefixExp) =>
      run {
        pe match {
          case PrefixExp.VarPE(v) => push(v)
          case _ => test(false) ~ push(null.asInstanceOf[Var])
        }
      }
    }
  }

  // --- Arguments ---
  private def args: Rule1[Args] = rule {
    (W("(") ~ optional(oneOrMore(exp).separatedBy(W(","))) ~ W(")")) ~> ((exps: Option[Seq[Exp]]) => Args.ExpArgs(exps.map(_.toList).getOrElse(Nil))) |
        tableConstructor ~> (Args.TableArg(_)) |
        literalString ~> (Args.StringArg(_))
  }

  // --- Table Constructors ---
  private def tableConstructor: Rule1[List[Field]] = rule {
    W("{") ~ optional(fieldList) ~ W("}") ~> ((fs: Option[Seq[Field]]) => fs.map(_.toList).getOrElse(Nil))
  }

  private def fieldList: Rule1[Seq[Field]] = rule {
    oneOrMore(field).separatedBy(fieldSep) ~ optional(fieldSep)
  }

  private def fieldSep = rule { W(",") | W(";") }

  private def field: Rule1[Field] = rule {
    (W("[") ~ exp ~ W("]") ~ W("=") ~ exp) ~> (Field.IndexedField(_, _)) |
        (name ~ W("=") ~ exp) ~> (Field.NamedField(_, _)) |
        exp ~> (Field.PositionalField(_))
  }

  // --- Functions ---
  private def funcBody: Rule1[FuncBody] = rule {
    W("(") ~ parList ~ W(")") ~ block ~ kw("end") ~> (FuncBody(_, _))
  }

  private def parList: Rule1[ParList] = rule {
    (oneOrMore(name).separatedBy(W(",")) ~ W(",") ~ W("...")) ~> ((names: Seq[String]) => ParList(names.toList, true)) |
        oneOrMore(name).separatedBy(W(",")) ~> ((names: Seq[String]) => ParList(names.toList, false)) |
        W("...") ~ push(ParList(Nil, true)) |
        push(ParList(Nil, false))
  }

  private def funcName: Rule1[FuncName] = rule {
    name ~ zeroOrMore(W(".") ~ name) ~ optional(W(":") ~ name) ~> {
      (first: String, rest: Seq[String], method: Option[String]) => FuncName((first +: rest).toList, method)
    }
  }

  // --- Blocks and Statements ---
  private def block: Rule1[Block] = rule {
    ws ~ zeroOrMore(stat) ~ optional(retStat) ~> ((stats: Seq[Stat], ret: Option[RetStat]) => Block(stats.toList, ret))
  }

  private def retStat: Rule1[RetStat] = rule {
    kw("return") ~ optional(oneOrMore(exp).separatedBy(W(","))) ~ optional(W(";")) ~> ((exps: Option[Seq[Exp]]) => RetStat(exps.map(_.toList).getOrElse(Nil)))
  }

  private def stat: Rule1[Stat] = rule {
    W(";") ~ push(Stat.Empty) |
        ifStat | whileStat | doStat | forStat | repeatStat |
        functionDefStat | localStat | labelStat |
        kw("break") ~ push(Stat.Break) | gotoStat | assignOrCallStat
  }

  private def ifStat: Rule1[Stat] = rule {
    kw("if") ~ exp ~ kw("then") ~ block ~
        zeroOrMore(kw("elseif") ~ exp ~ kw("then") ~ block ~> ((e: Exp, b: Block) => (e, b))) ~
        optional(kw("else") ~ block) ~
        kw("end") ~> { (cond: Exp, body: Block, elseIfs: Seq[(Exp, Block)], elseBody: Option[Block]) =>
      Stat.IfStat(cond, body, elseIfs.toList, elseBody)
    }
  }

  private def whileStat: Rule1[Stat] = rule {
    kw("while") ~ exp ~ kw("do") ~ block ~ kw("end") ~> (Stat.WhileLoop(_, _))
  }

  private def doStat: Rule1[Stat] = rule {
    kw("do") ~ block ~ kw("end") ~> (Stat.DoBlock(_))
  }

  private def repeatStat: Rule1[Stat] = rule {
    kw("repeat") ~ block ~ kw("until") ~ exp ~> (Stat.RepeatLoop(_, _))
  }

  private def forStat: Rule1[Stat] = rule {
    kw("for") ~ (numericForBody | genericForBody) ~ kw("end")
  }

  private def numericForBody: Rule1[Stat] = rule {
    name ~ W("=") ~ exp ~ W(",") ~ exp ~ optional(W(",") ~ exp) ~ kw("do") ~ block ~> (Stat.NumericFor(_, _, _, _, _))
  }

  private def genericForBody: Rule1[Stat] = rule {
    oneOrMore(name).separatedBy(W(",")) ~ kw("in") ~ oneOrMore(exp).separatedBy(W(",")) ~ kw("do") ~ block ~> {
      (names: Seq[String], exps: Seq[Exp], body: Block) => Stat.GenericFor(names.toList, exps.toList, body)
    }
  }

  private def functionDefStat: Rule1[Stat] = rule {
    kw("function") ~ funcName ~ funcBody ~> (Stat.FunctionDef(_, _))
  }

  private def localStat: Rule1[Stat] = rule {
    kw("local") ~ (localFunctionDef | localAssign)
  }

  private def localFunctionDef: Rule1[Stat] = rule {
    kw("function") ~ name ~ funcBody ~> (Stat.LocalFunctionDef(_, _))
  }

  private def attName: Rule1[AttName] = rule {
    name ~ optional(W("<") ~ name ~ W(">")) ~> (AttName(_, _))
  }

  private def localAssign: Rule1[Stat] = rule {
    oneOrMore(attName).separatedBy(W(",")) ~ optional(W("=") ~ oneOrMore(exp).separatedBy(W(","))) ~> {
      (names: Seq[AttName], exps: Option[Seq[Exp]]) => Stat.LocalAssign(names.toList, exps.map(_.toList))
    }
  }

  private def labelStat: Rule1[Stat] = rule {
    W("::") ~ name ~ W("::") ~> (Stat.Label(_))
  }

  private def gotoStat: Rule1[Stat] = rule {
    kw("goto") ~ name ~> (Stat.Goto(_))
  }

  private def assignOrCallStat: Rule1[Stat] = rule {
    prefixExp ~ zeroOrMore(W(",") ~ varExpr) ~ optional(W("=") ~ oneOrMore(exp).separatedBy(W(","))) ~> {
      (pe: PrefixExp, extraVars: Seq[Var], exps: Option[Seq[Exp]]) =>
        run {
          (pe, extraVars, exps) match {
            case (PrefixExp.VarPE(v), ev, Some(e)) =>
              push(Stat.Assign((v +: ev).toList, e.toList))
            case (PrefixExp.FunctionCallPE(fc), ev, None) if ev.isEmpty =>
              push(Stat.FunctionCallStat(fc))
            case _ =>
              test(false) ~ push(Stat.Empty) // Fails smoothly, forcing backtracking
          }
        }
    }
  }

  // --- Top-level Chunk ---
  def chunk: Rule1[Chunk] = rule { ws ~ block ~ EOI ~> (Chunk(_)) }
}

// --- Public Access Object ---
object parboiled2 {
  def parse(input: String): Either[String, Chunk] = {
    val parser = new LuaParser(input)
    parser.chunk.run() match {
      case scala.util.Success(ast) => Right(ast)
      case scala.util.Failure(e: ParseError) => Left(parser.formatError(e))
      case scala.util.Failure(e) => Left(e.getMessage)
    }
  }
}