package pychan

import scala.io.Source
import scala.util.Using

object Main:
  @main def run(args: String*): Unit =
    val input = readInput(args.toList)
    val python = transpile(input)
    println(python)

  private def transpile(source: String): String =
    Transpiler.transpile(source) match
      case Right(code) => code
      case Left(err) =>
        System.err.println(err)
        sys.exit(1)

  private def readInput(args: List[String]): String =
    args.headOption match
      case Some(path) =>
        Using.resource(Source.fromFile(path))(_.mkString)
      case None =>
        Using.resource(Source.stdin)(_.mkString)
