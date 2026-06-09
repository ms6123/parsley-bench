package cats.parse.bench.json

sealed trait JValue

case object JNull extends JValue
case object JFalse extends JValue
case object JTrue extends JValue

case class JNum(value: Double) extends JValue
case class JString(value: String) extends JValue
case class JObject(fields: Seq[(String, JValue)]) extends JValue
case class JArray(values: Seq[JValue]) extends JValue