package cats.parse.bench.lua

import AST.*
import parsley.quick.*
import parsley.state.{Ref, StateCombinators}

object ParsleyLua {
  private def repSepNonCommittal[A](element: Parsley[A], sep: Parsley[?]): Parsley[List[A]] =
    (element <~> many(atomic(sep *> element))).map {
      case (head, tail) => head :: tail
    }

  private def atomicString(s: String): Parsley[String] = atomic(string(s))
  private def length(p: Parsley[?]): Parsley[Int] = ((offset <~ p) <~> offset).map { case (start, end) => end - start }

  // Character classes
  private val digitChar: Parsley[Char] = satisfy(c => '0' <= c && c <= '9')
  private val hexDigitChar: Parsley[Char] = satisfy(c => '0' <= c && c <= '9' || 'a' <= c && c <= 'f' || 'A' <= c && c <= 'F')
  private val identStartChar: Parsley[Char] = satisfy(c => 'a' <= c && c <= 'z' || 'A' <= c && c <= 'Z' || c == '_')
  private val identContChar: Parsley[Char] = identStartChar | digitChar
  private val decimalExpLead: Parsley[Char] = satisfy(c => c == 'e' || c == 'E')
  private val hexExpLead: Parsley[Char] = satisfy(c => c == 'p' || c == 'P')
  private val sign: Parsley[Char] = satisfy(c => c == '+' || c == '-')

  // Whitespace and comments
  private val lineComment: Parsley[Unit] = atomicString("--") *> stringOfMany(c => c != '\n').void
  private val longBracketOpen: Parsley[Int] = atomic(char('[') *> length(many(char('='))) <* char('['))
  private def longBracketClose(level: Ref[Int]): Parsley[Unit] =
     atomic(char(']') *> length(many(char('='))).zip(level.get).filter(_ == _) *> char(']')).void
  private val longComment: Parsley[Unit] = atomic(string("--") *> longBracketOpen).fillRef { level =>
    val closing = longBracketClose(level)
    many(notFollowedBy(closing) *> item).void *> closing
  }
  private val wsChars: Parsley[Unit] = many(satisfy(c => c == ' ' || c == '\t' || c == '\r' || c == '\n')).void
  private val comment: Parsley[Unit] = longComment | lineComment
  private val ws: Parsley[Unit] = (wsChars *> many(comment *> wsChars)).void

  private val keywords: Set[String] = Set(
    "and", "break", "do", "else", "elseif", "end",
    "false", "for", "function", "goto", "if", "in",
    "local", "nil", "not", "or", "repeat", "return",
    "then", "true", "until", "while"
  )

  private def kw(s: String): Parsley[Unit] = atomic(string(s) <* notFollowedBy(identContChar)).void
  private def W(s: String): Parsley[Unit] = (atomicString(s) <* ws).void

  // Names (identifiers)
  private val name: Parsley[String] =
    atomic((identStartChar <~> many(identContChar)).span.filter(!keywords.contains(_)) <* ws)

  // Numerals
  private val hexNumber: Parsley[Unit] = (
    atomic(char('0') *> satisfy(c => c == 'x' || c == 'X')) *> some(hexDigitChar | char('_')).void *>
    option(char('.') *> some(hexDigitChar | char('_')).void) *>
    option(hexExpLead *> option(sign) *> some(digitChar).void)
  ).void

  private val decNumber: Parsley[Unit] = (
    (some(digitChar).void *>
      option(char('.') *> some(digitChar).void) *>
      option(decimalExpLead *> option(sign) *> some(digitChar).void)) |
    (char('.') *> some(digitChar).void *>
      option(decimalExpLead *> option(sign) *> some(digitChar).void))
  ).void

  private val numeral: Parsley[Exp] = (hexNumber | decNumber).span.map(Exp.Numeral.apply) <* ws

  // Strings
  private val shortStringDouble: Parsley[String] =
    char('"') *> many((char('\\') *> item) | satisfy(c => c != '"' && c != '\\')).span <* char('"')

  private val shortStringSingle: Parsley[String] =
    char('\'') *> many((char('\\') *> item) | satisfy(c => c != '\'' && c != '\\')).span <* char('\'')

  private val shortString: Parsley[String] = shortStringDouble | shortStringSingle

  private val longString: Parsley[String] = longBracketOpen.fillRef { level =>
    val closing = longBracketClose(level)
    many(notFollowedBy(closing) *> item).span <* closing
  }

  private val literalString: Parsley[String] = (shortString | longString) <* ws

  // Type alias for suffix chain
  private type Suffix = PrefixExp => PrefixExp

  // Mutually recursive parsers using lazy val + P.defer
  private lazy val exp: Parsley[Exp] = ~orExp
  private lazy val prefixExp: Parsley[PrefixExp] = ~prefixExpImpl
  private lazy val block: Parsley[Block] = ~blockImpl

  // Block
  private lazy val blockImpl: Parsley[Block] =
    (ws *> many(stat) <~> option(retStat)).map { case (stats, ret) => Block(stats, ret) }

  private lazy val retStat: Parsley[RetStat] =
    (kw("return") *> ws *> sepBy(exp, W(",")) <* option(char(';') <* ws)).map(exps => RetStat(exps))

  // Statements
  private lazy val stat: Parsley[Stat] = choice(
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
  )

  private lazy val ifStat: Parsley[Stat] =
    ((kw("if") *> ws *> exp) <~> (kw("then") *> ws *> block) <~>
      many(kw("elseif") *> ws *> exp <~> (kw("then") *> ws *> block)) <~>
      option(kw("else") *> ws *> block) <*
      kw("end") <* ws).map { case (((cond, body), elseIfs), elseBody) =>
      Stat.IfStat(cond, body, elseIfs, elseBody)
    }

  private lazy val whileStat: Parsley[Stat] =
    ((kw("while") *> ws *> exp) <~> (kw("do") *> ws *> block) <* kw("end") <* ws)
      .map { case (cond, body) => Stat.WhileLoop(cond, body) }

  private lazy val doStat: Parsley[Stat] =
    (kw("do") *> ws *> block <* kw("end") <* ws).map(Stat.DoBlock.apply)

  private lazy val repeatStat: Parsley[Stat] =
    ((kw("repeat") *> ws *> block) <~> (kw("until") *> ws *> exp))
      .map { case (body, cond) => Stat.RepeatLoop(body, cond) }

  private lazy val numericForBody: Parsley[Stat] =
    ((atomic(name <* W("=")) <~> exp) <~> (W(",") *> exp) <~> option(W(",") *> exp) <~> (kw("do") *> ws *> block))
      .map { case ((((n, init), limit), step), body) => Stat.NumericFor(n, init, limit, step, body) }

  private lazy val genericForBody: Parsley[Stat] =
    (sepBy1(name, W(",")) <~> (kw("in") *> ws *> sepBy1(exp, W(","))) <~> (kw("do") *> ws *> block))
      .map { case ((names, exps), body) => Stat.GenericFor(names, exps, body) }

  private lazy val forStat: Parsley[Stat] =
    kw("for") *> ws *> (numericForBody | genericForBody) <* kw("end") <* ws

  private lazy val functionDefStat: Parsley[Stat] =
    (kw("function") *> ws *> funcName <~> funcBody)
      .map { case (n, b) => Stat.FunctionDef(n, b) }

  private lazy val localFunctionDef: Parsley[Stat] =
    (kw("function") *> ws *> name <~> funcBody)
      .map { case (n, b) => Stat.LocalFunctionDef(n, b) }

  private lazy val attName: Parsley[AttName] =
    (name <~> option(W("<") *> name <* W(">")))
      .map { case (n, a) => AttName(n, a) }

  private lazy val localAssign: Parsley[Stat] =
    (sepBy1(attName, W(",")) <~> option(W("=") *> sepBy1(exp, W(","))))
      .map { case (names, exps) => Stat.LocalAssign(names, exps.map(_.toList)) }

  private lazy val localStat: Parsley[Stat] =
    kw("local") *> ws *> (localFunctionDef | localAssign)

  private lazy val labelStat: Parsley[Stat] =
    (W("::") *> name <* W("::")).map(Stat.Label.apply)

  private lazy val gotoStat: Parsley[Stat] =
    (kw("goto") *> ws *> name).map(Stat.Goto.apply)

  // Assignment or function call
  private lazy val assignOrCallStat: Parsley[Stat] =
    (prefixExp <~> many(W(",") *> varExpr) <~> option(W("=") *> sepBy1(exp, W(",")))).mapFilter {
      case ((pe, extraVars), Some(exps)) =>
        pe match {
          case PrefixExp.VarPE(v) =>
            Some(Stat.Assign((v :: extraVars), exps))
          case _ => None
        }
      case ((PrefixExp.FunctionCallPE(fc), extraVars), None) if extraVars.isEmpty =>
        Some(Stat.FunctionCallStat(fc))
      case _ => None
    }

  // Var from prefixExp
  private lazy val varExpr: Parsley[Var] = prefixExp.mapFilter {
    case PrefixExp.VarPE(v) => Some(v)
    case _ => None
  }

  // Args
  private lazy val args: Parsley[Args] = choice(
    (W("(") *> sepBy(exp, W(",")) <* W(")")).map(exps => Args.ExpArgs(exps)),
    tableConstructor.map(Args.TableArg.apply),
    literalString.map(Args.StringArg.apply)
  )

  // Table constructors
  private lazy val fieldSep: Parsley[Unit] = W(",") | W(";")

  private lazy val field: Parsley[Field] = choice(
    (atomic(name <* W("=")) <~> exp).map {
      case (n, v) => Field.NamedField(n, v)
    },
    exp.map(Field.PositionalField.apply),
    ((W("[") *> exp <* W("]") <* W("=")) <~> exp).map {
      case (k, v) => Field.IndexedField(k, v)
    },
  )

  private lazy val fieldList: Parsley[List[Field]] =
    sepEndBy1(field, fieldSep)

  private lazy val tableConstructor: Parsley[List[Field]] =
    (W("{") *> option(fieldList) <* W("}")).map(_.getOrElse(Nil))

  // Function body
  private lazy val funcBody: Parsley[FuncBody] =
    ((W("(") *> parList <* W(")")) <~> block <* kw("end") <* ws)
      .map { case (pl, b) => FuncBody(pl, b) }

  private lazy val parList: Parsley[ParList] = choice(
    (repSepNonCommittal(name, W(",")) <~> option(W(",") <~> W("...").void)).map { case (names, varargs) => ParList(names, varargs.isDefined) },
    W("...").as(ParList(Nil, true)),
    pure(ParList(Nil, false))
  )

  // Function name
  private lazy val funcName: Parsley[FuncName] =
    (name <~> many(W(".") *> name) <~> option(W(":") *> name))
      .map { case ((first, rest), method) => FuncName(first :: rest, method) }

  // Prefix expressions - handle left recursion via suffix chain
  private lazy val prefixExpBase: Parsley[PrefixExp] = choice(
    (W("(") *> exp <* W(")")).map(e => PrefixExp.Parens(e)),
    name.map(n => PrefixExp.VarPE(Var.NameVar(n)))
  )

  private lazy val suffix: Parsley[Suffix] = choice(
    // Method call: ':' Name args
    (atomic(char(':') *> notFollowedBy(char(':'))) *> ws *> name <~> args).map { case (m, a) =>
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
    (atomic(char('.') *> notFollowedBy(char('.'))) *> ws *> name).map { n =>
      (pe: PrefixExp) => PrefixExp.VarPE(Var.FieldVar(pe, n))
    }
  )

  private lazy val prefixExpImpl: Parsley[PrefixExp] =
    (prefixExpBase <~> many(suffix)).map { case (base, suffixes) =>
      suffixes.foldLeft(base) { (pe, s) => s(pe) }
    }

  // Expressions with operator precedence
  private lazy val orExp: Parsley[Exp] =
    (andExp <~> many(kw("or") *> ws *> andExp)).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.Or, l, r))
    }

  private lazy val andExp: Parsley[Exp] =
    (compExp <~> many(kw("and") *> ws *> compExp)).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.And, l, r))
    }

  private lazy val compOp: Parsley[BinaryOp] = choice(
    W("<=").as(BinaryOp.Le),
    W("<").as(BinaryOp.Lt),
    W(">=").as(BinaryOp.Ge),
    W(">").as(BinaryOp.Gt),
    W("~=").as(BinaryOp.Ne),
    W("==").as(BinaryOp.Eq),
  )

  private lazy val compExp: Parsley[Exp] =
    (borExp <~> many(compOp <~> borExp)).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  private lazy val borExp: Parsley[Exp] =
    (bxorExp <~> many(W("|") *> bxorExp)).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BOr, l, r))
    }

  private lazy val bxorExp: Parsley[Exp] =
    (bandExp <~> many((atomic(char('~') <* notFollowedBy(char('='))) <* ws) *> bandExp)).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BXor, l, r))
    }

  private lazy val bandExp: Parsley[Exp] =
    (shiftExp <~> many(W("&") *> shiftExp)).map { case (head, tail) =>
      tail.foldLeft(head)((l, r) => Exp.BinOp(BinaryOp.BAnd, l, r))
    }

  private lazy val shiftOp: Parsley[BinaryOp] = choice(
    W("<<").as(BinaryOp.Shl),
    W(">>").as(BinaryOp.Shr)
  )

  private lazy val shiftExp: Parsley[Exp] =
    (concatExp <~> many(shiftOp <~> concatExp)).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  // Right-associative concat
  private lazy val concatExp: Parsley[Exp] =
    (addExp <~> option(W("..") *> ~concatExp)).map {
      case (left, Some(right)) => Exp.BinOp(BinaryOp.Concat, left, right)
      case (left, None) => left
    }

  private lazy val addOp: Parsley[BinaryOp] = choice(
    W("+").as(BinaryOp.Add),
    (atomic(char('-') <* notFollowedBy(char('-'))) <* ws).as(BinaryOp.Sub)
  )

  private lazy val addExp: Parsley[Exp] =
    (mulExp <~> many(addOp <~> mulExp)).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  private lazy val mulOp: Parsley[BinaryOp] = choice(
    W("//").as(BinaryOp.IDiv),
    W("/").as(BinaryOp.Div),
    W("*").as(BinaryOp.Mul),
    W("%").as(BinaryOp.Mod),
  )

  private lazy val mulExp: Parsley[Exp] =
    (unaryExp <~> many(mulOp <~> unaryExp)).map { case (head, tail) =>
      tail.foldLeft(head) { case (l, (op, r)) => Exp.BinOp(op, l, r) }
    }

  private lazy val unaryExp: Parsley[Exp] = choice(
    (atomic((char('-') <* notFollowedBy(char('-'))) <* ws) *> ~unaryExp).map(e => Exp.UnOp(UnaryOp.Neg, e)),
    (kw("not") *> ws *> ~unaryExp).map(e => Exp.UnOp(UnaryOp.Not, e)),
    (W("#") *> ~unaryExp).map(e => Exp.UnOp(UnaryOp.Len, e)),
    (atomic(char('~') <* notFollowedBy(char('='))) *> ws *> ~unaryExp).map(e => Exp.UnOp(UnaryOp.BNot, e)),
    powExp
  )

  // Right-associative power
  private lazy val powExp: Parsley[Exp] =
    (atomExp <~> option(W("^") *> ~unaryExp)).map {
      case (left, Some(right)) => Exp.BinOp(BinaryOp.Pow, left, right)
      case (left, None) => left
    }

  private lazy val atomExp: Parsley[Exp] = choice(
    (kw("nil") *> ws.as(Exp.NilLit)),
    (kw("false") *> ws.as(Exp.FalseLit)),
    (kw("true") *> ws.as(Exp.TrueLit)),
    W("...").as(Exp.VarArgs),
    numeral,
    literalString.map(Exp.LiteralString.apply),
    (kw("function") *> ws *> funcBody).map(Exp.FunctionDefExp.apply),
    tableConstructor.map(fs => Exp.TableConstructor(fs)),
    prefixExp.map(Exp.PrefixExpExp.apply)
  )

  // Chunk = ws block End
  private lazy val chunk: Parsley[Chunk] = (ws *> block <* eof).map(Chunk.apply)

  // Public parse method
  def parse(input: String): Either[String, Chunk] = {
    chunk.parse(input).toEither
  }
}
