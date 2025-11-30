package pychan

object Transpiler:
  def transpile(source: String): Either[String, String] =
    try
      val tokens = new Lexer(source).tokenize()
      val program = new Parser(tokens).parse()
      new TypeChecker().check(program)
      Right(new PythonEmitter().emit(program))
    catch
      case e: LexerError => Left(s"Lexer error: ${e.getMessage}")
      case e: ParseError => Left(s"Parse error: ${e.getMessage}")
      case e: TypeError  => Left(s"Type error: ${e.getMessage}")
