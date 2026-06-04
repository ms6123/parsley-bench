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

/* Based on http://www.lihaoyi.com/fastparse/#Json */
package cats.parse.bench.json

import _root_.fastparse.*
import fastparse.NoWhitespace.*
import org.typelevel.jawn.ast.*

private[json] object JsonParse {
  def stringChars(c: Char) = c != '\"' && c != '\\'

  def space[$: P] = P(CharsWhileIn(" \r\n", 0))
  def digits[$: P] = P(CharsWhileIn("0-9"))
  def exponent[$: P] = P(CharIn("eE") ~ CharIn("+\\-").? ~ digits)
  def fractional[$: P] = P("." ~ digits)
  def integral[$: P] = P("0" | CharIn("1-9") ~ digits.?)

  def number[$: P] =
    P(CharIn("+\\-").? ~ integral ~ fractional.? ~ exponent.?).!.map(x => JNum(x.toDouble))

  def `null`[$: P] = P("null").map(_ => JNull)
  def `false`[$: P] = P("false").map(_ => JFalse)
  def `true`[$: P] = P("true").map(_ => JTrue)

  def hexDigit[$: P] = P(CharIn("0-9a-fA-F"))
  def unicodeEscape[$: P] = P("u" ~ hexDigit ~ hexDigit ~ hexDigit ~ hexDigit)
  def escape[$: P] = P("\\" ~ (CharIn("\"/\\\\bfnrt") | unicodeEscape))

  def strChars[$: P] = P(CharsWhile(stringChars))
  def string[$: P] =
    P(space ~ "\"" ~/ (strChars | escape).rep.! ~ "\"").map(JString.apply)

  def array[$: P] =
    P("[" ~/ jsonExpr.rep(sep = ","./) ~ space ~ "]").map(JArray.fromSeq)

  def pair[$: P] = P(string.map(_.asString) ~/ ":" ~/ jsonExpr)

  def obj[$: P] =
    P("{" ~/ pair.rep(sep = ","./) ~ space ~ "}").map(JObject.fromSeq)

  def jsonExpr[$: P]: P[JValue] = P(
    space ~ (obj | array | string | `true` | `false` | `null` | number) ~ space
  )
}
