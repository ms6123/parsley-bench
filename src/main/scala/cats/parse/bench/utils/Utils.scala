package cats.parse.bench.utils

import fastparse.Parsed

extension[T] (result: Parsed[T]) {
  def toEither: Either[String, T] = result match {
    case Parsed.Success(value, index) => Right(value)
    case failure: Parsed.Failure => Left(failure.trace().aggregateMsg)
  }
}