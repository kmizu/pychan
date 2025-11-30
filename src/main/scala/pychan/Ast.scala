package pychan

sealed trait Stmt
case class ValDecl(name: String, expr: Expr, mutable: Boolean) extends Stmt
case class Assign(name: String, expr: Expr) extends Stmt
case class IfStmt(condition: Expr, thenBranch: List[Stmt], elseBranch: List[Stmt]) extends Stmt
case class WhileStmt(condition: Expr, body: List[Stmt]) extends Stmt
case class ForStmt(name: String, iterable: Expr, body: List[Stmt]) extends Stmt
case class ExprStmt(expr: Expr) extends Stmt
case class FnDef(name: String, params: List[String], body: List[Stmt]) extends Stmt
case class Return(expr: Option[Expr]) extends Stmt
case class ImportStmt(module: String, alias: Option[String]) extends Stmt
case class FromImportStmt(module: String, names: List[(String, Option[String])]) extends Stmt

sealed trait Expr
case class Var(name: String) extends Expr
case class IntLit(value: Int) extends Expr
case class StrLit(value: String) extends Expr
case class BoolLit(value: Boolean) extends Expr
case object NoneLit extends Expr
case class ListLit(values: List[Expr]) extends Expr
case class DictLit(pairs: List[(Expr, Expr)]) extends Expr
case class RecordLit(fields: List[(String, Expr)]) extends Expr
case class Unary(op: UnaryOp, expr: Expr) extends Expr
case class Binary(left: Expr, op: BinaryOp, right: Expr) extends Expr
case class Field(target: Expr, name: String) extends Expr
case class Index(target: Expr, index: Expr) extends Expr
case class Call(callee: Expr, args: List[Expr]) extends Expr
case class Interpolated(parts: List[Either[String, Expr]]) extends Expr

enum UnaryOp:
  case Negate, Not

enum BinaryOp:
  case Add, Sub, Mul, Div, Mod
  case Eq, Neq, Lt, Lte, Gt, Gte
  case And, Or
