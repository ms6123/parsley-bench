/*
 * Copyright (c) 2021 Typelevel
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

/* Based on https://github.com/J-mie6/Parsley/blob/e5947782ee007ee9e5fc37eb9a668055e93c7f62/src/parsley/Benchmark.scala */
package cats.parse.bench.json

import org.typelevel.jawn.ast.*
import parsley.Parsley
import parsley.Parsley.*
import parsley.quick.{optional, satisfy, stringOfSome}
import parsley.syntax.character.{charLift, stringLift}
import parsley.token.descriptions.*
import parsley.token.{Basic, Lexer}

import scala.io.Source

private[json] object ParsleyJson {

  def json: Parsley[JValue] = {
    val jsontoks = LexicalDesc(
      nameDesc = NameDesc.plain,
      symbolDesc = SymbolDesc.plain,
      numericDesc = NumericDesc.plain.copy(
        leadingZerosAllowed = false,
        positiveSign = PlusSignPresence.Illegal,
        integerNumbersCanBeHexadecimal = false,
        integerNumbersCanBeOctal = false
      ),
      textDesc = TextDesc.plain.copy(
        escapeSequences = EscapeDesc.plain.copy(
          literals = Set('"', '\\', '/'),
          mapping = Map(
            "b" -> '\b'.toInt,
            "f" -> '\f'.toInt,
            "n" -> '\n'.toInt,
            "r" -> '\r'.toInt,
            "t" -> '\t'.toInt
          ),
          hexadecimalEscape = NumericEscape.Supported(
            prefix = Some('u'),
            numDigits = NumberOfDigits.Exactly(4),
            maxValue = 0xFFFF
          ),
        )
      ),
      spaceDesc = SpaceDesc.plain.copy(
        space = Basic(ch => ch == ' ' || ch == '\n' || ch == '\r' || ch == '\t'),
      )
    )

    val lexer = new Lexer(jsontoks)
    val tok = lexer.lexeme

    // NEW
    val sign = satisfy(it => it == '-' || it == '+')
    val digits = stringOfSome(satisfy(it => '0' <= it && it <= '9'))
    val exponent = (tok(satisfy(it => it == 'e' || it == 'E')) ~> tok(optional(sign)) ~> digits).span
    val fractional = ('.' ~> digits).span
    val integral = "0" <|> (satisfy(it => '1' <= it && it <= '9') ~> optional(digits)).span
    val number = (tok(optional(sign)) ~> tok(integral) ~> tok(optional(fractional)) ~> tok(optional(exponent))).span.map(_.toDouble)

    lazy val obj: Parsley[JValue] = tok.braces(
      tok.commaSep(tok.string.fullUtf16 <~> tok.symbol(':') *> value)).map(pairs => JObject.fromSeq(pairs)
    )
    lazy val array: Parsley[JValue] =
      tok.brackets(tok.commaSep(value)).map(list => JArray.fromSeq(list))
    lazy val value: Parsley[JValue] =
      (tok.string.fullUtf16.map(JString.apply)
          <|> tok.symbol("true") *> Parsley.pure(JTrue)
          <|> tok.symbol("false") *> Parsley.pure(JFalse)
          <|> tok.symbol("null") *> Parsley.pure(JNull)
          <|> array
          <|> number.map(JNum.apply)
          <|> obj)

    lexer.space.whiteSpace *> (obj <|> array) <* eof
  }
}

private[json] object Main {
  private val files = Seq(
    "bar.json",
    "qux2.json",
    "bla25.json",
    "countries.geo.json",
    "ugh10k.json",
  ).map(Source.fromResource(_, getClass.getClassLoader).getLines().mkString("\n"))

  var fakeBlackHole: AnyRef = new AnyRef()

  def main(args: Array[String]): Unit = {
    val parser = ParsleyJson.json
    var i = 0
    while (i < 400_000) {
      val it = files.iterator
      while (it.hasNext) {
        fakeBlackHole = parser.parse(it.next()).get
      }
      i += 1
    }
    println()
  }
}