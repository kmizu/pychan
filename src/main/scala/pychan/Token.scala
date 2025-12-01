package pychan

final case class Position(line: Int, column: Int):
  override def toString: String = s"$line:$column"

final case class Token(kind: TokenKind, lexeme: String, pos: Position)

enum TokenKind:
  case Identifier
  case Number
  case String
  case True
  case False
  case None
  case Val
  case Var
  case Dataclass
  case Import
  case From
  case Fn
  case Return
  case If
  case Else
  case While
  case For
  case In
  case Record
  case Dict
  case And
  case Or
  case Not
  case LParen
  case RParen
  case LBrace
  case RBrace
  case LBracket
  case RBracket
  case Comma
  case Colon
  case Semicolon
  case Dot
  case Plus
  case Minus
  case Star
  case Slash
  case Percent
  case Bang
  case EqualEqual
  case BangEqual
  case Less
  case LessEqual
  case Greater
  case GreaterEqual
  case Assign
  case Eof
