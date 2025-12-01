package pychan

import scala.collection.mutable.ListBuffer

final case class ParseError(message: String) extends RuntimeException(message)

class Parser(tokens: List[Token]):
  private var current = 0

  def parse(): List[Stmt] =
    val statements = ListBuffer.empty[Stmt]
    while !isAtEnd do
      statements += statement()
      consumeSemicolons()
    statements.toList

  def parseExpression(): Expr = expression()

  private def statement(): Stmt =
    if matchKind(TokenKind.Import) then
      importStatement()
    else if matchKind(TokenKind.From) then
      fromImportStatement()
    else if matchKind(TokenKind.Dataclass) then
      dataclassStatement()
    else if matchKind(TokenKind.Fn) then
      functionDef()
    else if matchKind(TokenKind.Val) then
      valOrVarStatement(mutable = false)
    else if matchKind(TokenKind.Var) then
      valOrVarStatement(mutable = true)
    else if matchKind(TokenKind.If) then
      ifStatement()
    else if matchKind(TokenKind.While) then
      whileStatement()
    else if matchKind(TokenKind.For) then
      forStatement()
    else if matchKind(TokenKind.Return) then
      returnStatement()
    else if isAssignmentStart then
      assignmentStatement()
    else
      ExprStmt(expression())

  private def functionDef(): FnDef =
    val name = consume(TokenKind.Identifier, "Expected function name").lexeme
    consume(TokenKind.LParen, "Expected '(' after function name")
    val params =
      if matchKind(TokenKind.RParen) then Nil
      else
        val ps = ListBuffer(parseParam())
        while matchKind(TokenKind.Comma) do
          ps += parseParam()
        consume(TokenKind.RParen, "Expected ')' after parameters")
        ps.toList
    val returnAnn =
      if matchKind(TokenKind.Colon) then Some(parseTypeExpr()) else None
    val body = block()
    FnDef(name, params, returnAnn, body)

  private def parseParam(): Param =
    val name = consume(TokenKind.Identifier, "Expected parameter name").lexeme
    val ann = if matchKind(TokenKind.Colon) then Some(parseTypeExpr()) else None
    Param(name, ann)

  private def valOrVarStatement(mutable: Boolean): Stmt =
    val name = consume(TokenKind.Identifier, "Expected identifier after binding keyword")
    val ann = if matchKind(TokenKind.Colon) then Some(parseTypeExpr()) else None
    consume(TokenKind.Assign, "Expected '=' after identifier")
    val expr = expression()
    ValDecl(name.lexeme, expr, mutable, ann)

  private def importStatement(): Stmt =
    val module = parseModulePath()
    val alias =
      if matchIdentifierLexeme("as") then
        Some(consume(TokenKind.Identifier, "Expected alias after 'as'").lexeme)
      else None
    ImportStmt(module, alias)

  private def fromImportStatement(): Stmt =
    val module = parseModulePath()
    consume(TokenKind.Import, "Expected 'import' after module path")
    val names = ListBuffer.empty[(String, Option[String])]
    names += parseImportedName()
    while matchKind(TokenKind.Comma) do names += parseImportedName()
    FromImportStmt(module, names.toList)

  private def dataclassStatement(): Stmt =
    val name = consume(TokenKind.Identifier, "Expected dataclass name").lexeme
    val params =
      if matchKind(TokenKind.LParen) then
        if matchKind(TokenKind.RParen) then Nil
        else
          val ps = ListBuffer(parseParam())
          while matchKind(TokenKind.Comma) do ps += parseParam()
          consume(TokenKind.RParen, "Expected ')' after dataclass parameters")
          ps.toList
      else Nil
    consume(TokenKind.LBrace, "Expected '{' after dataclass name")
    val fields = ListBuffer.empty[(String, TypeExpr)]
    val methods = ListBuffer.empty[FnDef]
    while !check(TokenKind.RBrace) && !isAtEnd do
      if matchKind(TokenKind.Fn) then
        methods += functionDef()
      else
        fields += recordTypeField()
        if !check(TokenKind.RBrace) then consume(TokenKind.Comma, "Expected ',' between dataclass fields")
    consume(TokenKind.RBrace, "Expected '}' after dataclass body")
    DataclassDef(name, params, fields.toList, methods.toList)

  private def parseImportedName(): (String, Option[String]) =
    val name = consume(TokenKind.Identifier, "Expected identifier in import list").lexeme
    val alias =
      if matchIdentifierLexeme("as") then
        Some(consume(TokenKind.Identifier, "Expected alias after 'as'").lexeme)
      else None
    name -> alias

  private def parseModulePath(): String =
    val parts = ListBuffer(consume(TokenKind.Identifier, "Expected module name").lexeme)
    while matchKind(TokenKind.Dot) do
      parts += consume(TokenKind.Identifier, "Expected module segment after '.'").lexeme
    parts.mkString(".")

  private def matchIdentifierLexeme(text: String): Boolean =
    if check(TokenKind.Identifier) && peek().lexeme == text then
      advance()
      true
    else false

  private def assignmentStatement(): Stmt =
    val name = consume(TokenKind.Identifier, "Expected identifier")
    consume(TokenKind.Assign, "Expected '=' in assignment")
    val expr = expression()
    Assign(name.lexeme, expr)

  private def ifStatement(): Stmt =
    consume(TokenKind.LParen, "Expected '(' after 'if'")
    val condition = expression()
    consume(TokenKind.RParen, "Expected ')' after condition")
    val thenBranch = block()
    val elseBranch =
      if matchKind(TokenKind.Else) then block() else Nil
    IfStmt(condition, thenBranch, elseBranch)

  private def whileStatement(): Stmt =
    consume(TokenKind.LParen, "Expected '(' after 'while'")
    val condition = expression()
    consume(TokenKind.RParen, "Expected ')' after condition")
    val body = block()
    WhileStmt(condition, body)

  private def forStatement(): Stmt =
    consume(TokenKind.LParen, "Expected '(' after 'for'")
    val name = consume(TokenKind.Identifier, "Expected loop variable").lexeme
    consume(TokenKind.In, "Expected 'in' in for loop")
    val iterable = expression()
    consume(TokenKind.RParen, "Expected ')' after iterable")
    val body = block()
    ForStmt(name, iterable, body)

  private def returnStatement(): Stmt =
    if matchKind(TokenKind.Semicolon) || check(TokenKind.RBrace) then Return(None)
    else
      val expr = expression()
      Return(Some(expr))

  private def block(): List[Stmt] =
    consume(TokenKind.LBrace, "Expected '{' to start block")
    val statements = ListBuffer.empty[Stmt]
    while !check(TokenKind.RBrace) && !isAtEnd do
      statements += statement()
      consumeSemicolons()
    consume(TokenKind.RBrace, "Expected '}' to close block")
    statements.toList
  private def parseTypeExpr(): TypeExpr =
    if matchIdentifierLexeme("int") then TInt
    else if matchIdentifierLexeme("string") then TString
    else if matchIdentifierLexeme("bool") then TBool
    else if matchIdentifierLexeme("none") || matchKind(TokenKind.None) then TNone
    else if matchIdentifierLexeme("list") then
      consume(TokenKind.LBracket, "Expected '[' after list")
      val inner = parseTypeExpr()
      consume(TokenKind.RBracket, "Expected ']' after list type")
      TList(inner)
    else if matchIdentifierLexeme("dict") || matchKind(TokenKind.Dict) then
      consume(TokenKind.LBracket, "Expected '[' after dict")
      val key = parseTypeExpr()
      consume(TokenKind.Comma, "Expected ',' between dict key and value types")
      val value = parseTypeExpr()
      consume(TokenKind.RBracket, "Expected ']' after dict type")
      TDict(key, value)
    else if matchIdentifierLexeme("record") || matchKind(TokenKind.Record) then
      consume(TokenKind.LBrace, "Expected '{' after record")
      val fields = ListBuffer.empty[(String, TypeExpr)]
      if !matchKind(TokenKind.RBrace) then
        fields += recordTypeField()
        while matchKind(TokenKind.Comma) do fields += recordTypeField()
        consume(TokenKind.RBrace, "Expected '}' after record type")
      TRecord(fields.toMap)
    else if matchKind(TokenKind.Identifier) then
      TNamed(previous().lexeme)
    else
      throw error(peek(), "Expected type")

  private def recordTypeField(): (String, TypeExpr) =
    val name = consume(TokenKind.Identifier, "Expected field name").lexeme
    consume(TokenKind.Colon, "Expected ':' after field name")
    name -> parseTypeExpr()

  private def expression(): Expr = or()

  private def or(): Expr =
    var expr = and()
    while matchKind(TokenKind.Or) do
      val right = and()
      expr = Binary(expr, BinaryOp.Or, right)
    expr

  private def and(): Expr =
    var expr = equality()
    while matchKind(TokenKind.And) do
      val right = equality()
      expr = Binary(expr, BinaryOp.And, right)
    expr

  private def equality(): Expr =
    var expr = comparison()
    while matchKinds(TokenKind.EqualEqual, TokenKind.BangEqual) do
      val operator = previous().kind match
        case TokenKind.EqualEqual => BinaryOp.Eq
        case TokenKind.BangEqual  => BinaryOp.Neq
        case other                => throw ParseError(s"Unexpected equality operator $other")
      val right = comparison()
      expr = Binary(expr, operator, right)
    expr

  private def comparison(): Expr =
    var expr = term()
    while matchKinds(TokenKind.Less, TokenKind.LessEqual, TokenKind.Greater, TokenKind.GreaterEqual) do
      val operator = previous().kind match
        case TokenKind.Less         => BinaryOp.Lt
        case TokenKind.LessEqual    => BinaryOp.Lte
        case TokenKind.Greater      => BinaryOp.Gt
        case TokenKind.GreaterEqual => BinaryOp.Gte
        case other                  => throw ParseError(s"Unexpected comparison operator $other")
      val right = term()
      expr = Binary(expr, operator, right)
    expr

  private def term(): Expr =
    var expr = factor()
    while matchKinds(TokenKind.Plus, TokenKind.Minus) do
      val op = previous().kind match
        case TokenKind.Plus  => BinaryOp.Add
        case TokenKind.Minus => BinaryOp.Sub
        case _               => throw ParseError("Unexpected term operator")
      val right = factor()
      expr = Binary(expr, op, right)
    expr

  private def factor(): Expr =
    var expr = unary()
    while matchKinds(TokenKind.Star, TokenKind.Slash, TokenKind.Percent) do
      val op = previous().kind match
        case TokenKind.Star    => BinaryOp.Mul
        case TokenKind.Slash   => BinaryOp.Div
        case TokenKind.Percent => BinaryOp.Mod
        case _                 => throw ParseError("Unexpected factor operator")
      val right = unary()
      expr = Binary(expr, op, right)
    expr

  private def unary(): Expr =
    if matchKinds(TokenKind.Bang, TokenKind.Not) then
      Unary(UnaryOp.Not, unary())
    else if matchKind(TokenKind.Minus) then
      Unary(UnaryOp.Negate, unary())
    else
      call()

  private def call(): Expr =
    var expr = primary()
    var looping = true
    while looping do
      if matchKind(TokenKind.LParen) then
        val args = parseArguments()
        expr = Call(expr, args)
      else if matchKind(TokenKind.Dot) then
        val name = consume(TokenKind.Identifier, "Expected field name after '.'").lexeme
        expr = Field(expr, name)
      else if matchKind(TokenKind.LBracket) then
        val idx = expression()
        consume(TokenKind.RBracket, "Expected ']' after index")
        expr = Index(expr, idx)
      else
        looping = false
    expr

  private def parseArguments(): List[Expr] =
    if matchKind(TokenKind.RParen) then
      Nil
    else
      val args = ListBuffer(expression())
      while matchKind(TokenKind.Comma) do args += expression()
      consume(TokenKind.RParen, "Expected ')' after arguments")
      args.toList

  private def primary(): Expr =
    if matchKind(TokenKind.Number) then
      IntLit(previous().lexeme.toInt)
    else if matchKind(TokenKind.String) then
      strLiteral(previous().lexeme)
    else if matchKind(TokenKind.True) then
      BoolLit(true)
    else if matchKind(TokenKind.False) then
      BoolLit(false)
    else if matchKind(TokenKind.None) then
      NoneLit
    else if matchKind(TokenKind.Identifier) then
      Var(previous().lexeme)
    else if matchKind(TokenKind.LParen) then
      val expr = expression()
      consume(TokenKind.RParen, "Expected ')' after expression")
      expr
    else if matchKind(TokenKind.LBracket) then
      listLiteral()
    else if matchKind(TokenKind.Record) then
      recordLiteral()
    else if matchKind(TokenKind.Dict) then
      dictLiteral()
    else
      throw error(peek(), "Expected expression")

  private def strLiteral(raw: String): Expr =
    if raw.contains("${") then
      val parts = ListBuffer.empty[Either[String, Expr]]
      var buffer = new StringBuilder
      var i = 0
      while i < raw.length do
        if raw.startsWith("${", i) then
          if buffer.nonEmpty then
            parts += Left(buffer.result())
            buffer = new StringBuilder
          i += 2
          val exprStart = i
          var braces = 1
          while i < raw.length && braces > 0 do
            raw.charAt(i) match
              case '{' => braces += 1
              case '}' => braces -= 1
              case _   => ()
            if braces > 0 then i += 1
          val inner = raw.substring(exprStart, i)
          parts += Right(parseInlineExpr(inner))
          i += 1
        else
          buffer.append(raw.charAt(i))
          i += 1
      if buffer.nonEmpty then parts += Left(buffer.result())
      Interpolated(parts.toList)
    else StrLit(raw)

  private def parseInlineExpr(src: String): Expr =
    val tokens = new Lexer(src).tokenize()
    val parser = new Parser(tokens)
    parser.parseExpression()

  private def listLiteral(): Expr =
    if matchKind(TokenKind.RBracket) then
      ListLit(Nil)
    else
      val values = ListBuffer(expression())
      while matchKind(TokenKind.Comma) do values += expression()
      consume(TokenKind.RBracket, "Expected ']' after list literal")
      ListLit(values.toList)

  private def recordLiteral(): Expr =
    consume(TokenKind.LBrace, "Expected '{' after 'record'")
    if matchKind(TokenKind.RBrace) then
      RecordLit(Nil)
    else
      val fields = ListBuffer.empty[(String, Expr)]
      fields += recordPair()
      while matchKind(TokenKind.Comma) do fields += recordPair()
      consume(TokenKind.RBrace, "Expected '}' after record literal")
      RecordLit(fields.toList)

  private def recordPair(): (String, Expr) =
    if matchKind(TokenKind.Identifier) then
      val key = previous().lexeme
      consume(TokenKind.Colon, "Expected ':' after record field name")
      val value = expression()
      key -> value
    else if matchKind(TokenKind.String) then
      val key = previous().lexeme
      consume(TokenKind.Colon, "Expected ':' after record field name")
      val value = expression()
      key -> value
    else
      throw error(peek(), "Expected identifier or string as record field")

  private def dictLiteral(): Expr =
    consume(TokenKind.LBrace, "Expected '{' after 'dict'")
    if matchKind(TokenKind.RBrace) then
      DictLit(Nil)
    else
      val pairs = ListBuffer.empty[(Expr, Expr)]
      pairs += dictPair()
      while matchKind(TokenKind.Comma) do pairs += dictPair()
      consume(TokenKind.RBrace, "Expected '}' after dict literal")
      DictLit(pairs.toList)

  private def dictPair(): (Expr, Expr) =
    val key = expression()
    consume(TokenKind.Colon, "Expected ':' after dictionary key")
    val value = expression()
    key -> value

  private def isAssignmentStart: Boolean =
    check(TokenKind.Identifier) && checkNext(TokenKind.Assign)

  private def consume(kind: TokenKind, message: String): Token =
    if check(kind) then advance() else throw error(peek(), message)

  private def consumeSemicolons(): Unit =
    while matchKind(TokenKind.Semicolon) do ()

  private def matchKind(kind: TokenKind): Boolean =
    if check(kind) then
      advance()
      true
    else
      false

  private def matchKinds(kinds: TokenKind*): Boolean =
    kinds.exists(matchKind)

  private def check(kind: TokenKind): Boolean =
    !isAtEnd && peek().kind == kind

  private def checkNext(kind: TokenKind): Boolean =
    val nextIndex = current + 1
    nextIndex < tokens.length && tokens(nextIndex).kind == kind

  private def advance(): Token =
    if !isAtEnd then current += 1
    previous()

  private def isAtEnd: Boolean = peek().kind == TokenKind.Eof

  private def peek(): Token = tokens(current)

  private def previous(): Token = tokens(current - 1)

  private def error(token: Token, message: String): ParseError =
    val where =
      if token.kind == TokenKind.Eof then "end of input"
      else s"token '${token.lexeme}'"
    ParseError(s"[${token.pos}] Error at $where: $message")
