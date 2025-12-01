package pychan

import scala.collection.mutable.ListBuffer

final case class LexerError(message: String) extends RuntimeException(message)

class Lexer(input: String):
  private var current = 0
  private var line = 1
  private var column = 1
  private val tokens = ListBuffer.empty[Token]

  private val keywords: Map[String, TokenKind] = Map(
    "val" -> TokenKind.Val,
    "var" -> TokenKind.Var,
    "dataclass" -> TokenKind.Dataclass,
    "import" -> TokenKind.Import,
    "from" -> TokenKind.From,
    "fn" -> TokenKind.Fn,
    "return" -> TokenKind.Return,
    "if" -> TokenKind.If,
    "else" -> TokenKind.Else,
    "while" -> TokenKind.While,
    "for" -> TokenKind.For,
    "in" -> TokenKind.In,
    "record" -> TokenKind.Record,
    "dict" -> TokenKind.Dict,
    "true" -> TokenKind.True,
    "false" -> TokenKind.False,
    "none" -> TokenKind.None,
    "null" -> TokenKind.None,
    "and" -> TokenKind.And,
    "or" -> TokenKind.Or,
    "not" -> TokenKind.Not
  )

  def tokenize(): List[Token] =
    while !isAtEnd do
      skipWhitespaceAndComments()
      if !isAtEnd then scanToken()
    tokens += Token(TokenKind.Eof, "", Position(line, column))
    tokens.toList

  private def scanToken(): Unit =
    val start = Position(line, column)
    advance() match
      case '(' => add(TokenKind.LParen, "(", start)
      case ')' => add(TokenKind.RParen, ")", start)
      case '{' => add(TokenKind.LBrace, "{", start)
      case '}' => add(TokenKind.RBrace, "}", start)
      case '[' => add(TokenKind.LBracket, "[", start)
      case ']' => add(TokenKind.RBracket, "]", start)
      case ',' => add(TokenKind.Comma, ",", start)
      case ':' => add(TokenKind.Colon, ":", start)
      case ';' => add(TokenKind.Semicolon, ";", start)
      case '.' => add(TokenKind.Dot, ".", start)
      case '+' => add(TokenKind.Plus, "+", start)
      case '-' => add(TokenKind.Minus, "-", start)
      case '*' => add(TokenKind.Star, "*", start)
      case '%' => add(TokenKind.Percent, "%", start)
      case '/' =>
        add(TokenKind.Slash, "/", start)
      case '&' =>
        if matchChar('&') then add(TokenKind.And, "&&", start)
        else throw LexerError(s"Unexpected '&' at $start, use '&&' for logical and")
      case '|' =>
        if matchChar('|') then add(TokenKind.Or, "||", start)
        else throw LexerError(s"Unexpected '|' at $start, use '||' for logical or")
      case '=' =>
        if matchChar('=') then add(TokenKind.EqualEqual, "==", start)
        else add(TokenKind.Assign, "=", start)
      case '!' =>
        if matchChar('=') then add(TokenKind.BangEqual, "!=", start)
        else add(TokenKind.Bang, "!", start)
      case '<' =>
        if matchChar('=') then add(TokenKind.LessEqual, "<=", start)
        else add(TokenKind.Less, "<", start)
      case '>' =>
        if matchChar('=') then add(TokenKind.GreaterEqual, ">=", start)
        else add(TokenKind.Greater, ">", start)
      case '"' =>
        tokens += string(start)
      case ch if ch.isDigit =>
        tokens += number(start, ch)
      case ch if isAlpha(ch) =>
        tokens += identifier(start, ch)
      case other =>
        throw LexerError(s"Unexpected character '$other' at $start")

  private def skipWhitespaceAndComments(): Unit =
    var keepGoing = true
    while keepGoing && !isAtEnd do
      peek() match
        case Some(' ' | '\t' | '\r') =>
          advance()
          ()
        case Some('\n') =>
          advance()
          ()
        case Some('/') if peekNext().contains('/') =>
          while peek().exists(_ != '\n') && !isAtEnd do advance()
        case Some('#') =>
          while peek().exists(_ != '\n') && !isAtEnd do advance()
        case _ =>
          keepGoing = false

  private def number(start: Position, first: Char): Token =
    val sb = new StringBuilder
    sb.append(first)
    while peek().exists(_.isDigit) do sb.append(advance())
    Token(TokenKind.Number, sb.result(), start)

  private def identifier(start: Position, first: Char): Token =
    val sb = new StringBuilder
    sb.append(first)
    while peek().exists(isAlphaNumeric) do sb.append(advance())
    val value = sb.result()
    val kind = keywords.getOrElse(value, TokenKind.Identifier)
    Token(kind, value, start)

  private def string(start: Position): Token =
    val sb = new StringBuilder
    var closed = false
    while !isAtEnd && !closed do
      val ch = advance()
      ch match
        case '"' =>
          closed = true
        case '\\' =>
          if isAtEnd then throw LexerError(s"Unterminated string at $start")
          advance() match
            case '"'  => sb.append('"')
            case '\\' => sb.append('\\')
            case 'n'  => sb.append('\n')
            case 't'  => sb.append('\t')
            case other => sb.append(other)
        case c =>
          sb.append(c)
    if !closed then throw LexerError(s"Unterminated string at $start")
    Token(TokenKind.String, sb.result(), start)

  private def add(kind: TokenKind, lexeme: String, pos: Position): Unit =
    tokens += Token(kind, lexeme, pos)

  private def matchChar(expected: Char): Boolean =
    peek() match
      case Some(ch) if ch == expected =>
        advance()
        true
      case _ => false

  private def peek(): Option[Char] =
    if isAtEnd then None else Some(input.charAt(current))

  private def peekNext(): Option[Char] =
    if current + 1 >= input.length then None else Some(input.charAt(current + 1))

  private def isAlpha(c: Char): Boolean =
    c.isLetter || c == '_'

  private def isAlphaNumeric(c: Char): Boolean =
    isAlpha(c) || c.isDigit

  private def advance(): Char =
    val ch = input.charAt(current)
    current += 1
    if ch == '\n' then
      line += 1
      column = 1
    else
      column += 1
    ch

  private def isAtEnd: Boolean = current >= input.length
