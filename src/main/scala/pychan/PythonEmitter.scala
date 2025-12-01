package pychan

import scala.collection.mutable.StringBuilder

class PythonEmitter:
  private val indentSize = 4
  private var dataclassImported = false

  def emit(stmts: List[Stmt]): String =
    val out = StringBuilder()
    stmts.foreach { stmt =>
      emitStmt(stmt, 0, out, insideClass = false)
    }
    out.result()

  private def emitStmt(stmt: Stmt, indent: Int, out: StringBuilder, insideClass: Boolean): Unit =
    stmt match
      case ValDecl(name, expr, _, _) =>
        line(s"$name = ${emitExpr(expr)}", indent, out)
      case Assign(name, expr) =>
        line(s"$name = ${emitExpr(expr)}", indent, out)
      case FnDef(name, params, _, body) =>
        val paramNames =
          val userParams = params.map(_.name).mkString(", ")
          if insideClass then
            if userParams.isEmpty then "self" else s"self, $userParams"
          else userParams
        line(s"def $name($paramNames):", indent, out)
        emitBlock(body, indent + 1, out)
      case Return(exprOpt) =>
        exprOpt match
          case Some(expr) => line(s"return ${emitExpr(expr)}", indent, out)
          case None       => line("return", indent, out)
      case ImportStmt(module, alias) =>
        alias match
          case Some(a) => line(s"import $module as $a", indent, out)
          case None    => line(s"import $module", indent, out)
      case FromImportStmt(module, names) =>
        val rendered = names.map { case (n, a) => a.map(al => s"$n as $al").getOrElse(n) }.mkString(", ")
        line(s"from $module import $rendered", indent, out)
      case DataclassDef(name, params, fields, methods) =>
        ensureDataclassImport(out)
        line("@dataclass", indent, out)
        line(s"class $name:", indent, out)
        if params.isEmpty && fields.isEmpty && methods.isEmpty then
          line("pass", indent + 1, out)
        else
          params.foreach { p =>
            line(s"${p.name}: ${p.ann.map(emitType).getOrElse("object")}", indent + 1, out)
          }
          fields.foreach { case (fname, ftype) =>
            line(s"$fname: ${emitType(ftype)}", indent + 1, out)
          }
          line("def __getitem__(self, key):", indent + 1, out)
          line("return getattr(self, key)", indent + 2, out)
          methods.foreach { m =>
            emitStmt(m, indent + 1, out, insideClass = true)
          }
      case ExprStmt(expr) =>
        line(emitExpr(expr), indent, out)
      case IfStmt(cond, thenBranch, elseBranch) =>
        line(s"if (${emitExpr(cond)}):", indent, out)
        emitBlock(thenBranch, indent + 1, out)
        if elseBranch.nonEmpty then
          line("else:", indent, out)
          emitBlock(elseBranch, indent + 1, out)
      case WhileStmt(cond, body) =>
        line(s"while (${emitExpr(cond)}):", indent, out)
        emitBlock(body, indent + 1, out)
      case ForStmt(name, iterable, body) =>
        line(s"for $name in ${emitExpr(iterable)}:", indent, out)
        emitBlock(body, indent + 1, out)

  private def emitBlock(stmts: List[Stmt], indent: Int, out: StringBuilder, insideClass: Boolean = false): Unit =
    if stmts.isEmpty then
      line("pass", indent, out)
    else
      stmts.foreach(stmt => emitStmt(stmt, indent, out, insideClass))

  private def emitExpr(expr: Expr): String =
    expr match
      case Var(name)           => name
      case IntLit(value)       => value.toString
      case StrLit(value)       => quote(value)
      case BoolLit(value)      => if value then "True" else "False"
      case NoneLit             => "None"
      case ListLit(values)     => values.map(emitExpr).mkString("[", ", ", "]")
      case DictLit(pairs)      => pairs.map { case (k, v) => s"${emitExpr(k)}: ${emitExpr(v)}" }.mkString("{", ", ", "}")
      case RecordLit(fields)   => fields.map { case (k, v) => s""""$k": ${emitExpr(v)}""" }.mkString("{", ", ", "}")
      case Unary(UnaryOp.Negate, inner) => s"-${wrap(inner)}"
      case Unary(UnaryOp.Not, inner)    => s"not ${wrap(inner)}"
      case Binary(left, op, right)      => s"${emitExpr(left)} ${binaryOp(op)} ${emitExpr(right)}"
      case Field(target, name)          => s"${emitExpr(target)}[${quote(name)}]"
      case Index(target, index)         => s"${emitExpr(target)}[${emitExpr(index)}]"
      case Call(callee, args)           => s"${emitExpr(callee)}(${args.map(emitExpr).mkString(", ")})"
      case Interpolated(parts)          => emitInterpolated(parts)

  private def wrap(expr: Expr): String =
    expr match
      case Var(_) | IntLit(_) | StrLit(_) | BoolLit(_) | NoneLit | Field(_, _) | Index(_, _) | Call(_, _) => emitExpr(expr)
      case _ => s"(${emitExpr(expr)})"

  private def binaryOp(op: BinaryOp): String =
    op match
      case BinaryOp.Add => "+"
      case BinaryOp.Sub => "-"
      case BinaryOp.Mul => "*"
      case BinaryOp.Div => "/"
      case BinaryOp.Mod => "%"
      case BinaryOp.Eq  => "=="
      case BinaryOp.Neq => "!="
      case BinaryOp.Lt  => "<"
      case BinaryOp.Lte => "<="
      case BinaryOp.Gt  => ">"
      case BinaryOp.Gte => ">="
      case BinaryOp.And => "and"
      case BinaryOp.Or  => "or"

  private def emitInterpolated(parts: List[Either[String, Expr]]): String =
    val rendered = parts.map {
      case Left(text) => escapeFString(text)
      case Right(expr) => s"{${emitExpr(expr)}}"
    }.mkString
    s"f\"$rendered\""

  private def escapeFString(text: String): String =
    text
      .replace("\\", "\\\\")
      .replace("\"", "\\\"")
      .replace("{", "{{")
      .replace("}", "}}")
      .replace("\n", "\\n")
      .replace("\t", "\\t")

  private def quote(value: String): String =
    val escaped = value
      .replace("\\", "\\\\")
      .replace("\"", "\\\"")
      .replace("\n", "\\n")
      .replace("\t", "\\t")
    s""""$escaped""""

  private def emitType(t: TypeExpr): String =
    t match
      case TInt          => "int"
      case TString       => "str"
      case TBool         => "bool"
      case TNone         => "None"
      case TList(inner)  => s"list[${emitType(inner)}]"
      case TDict(k, v)   => s"dict[${emitType(k)}, ${emitType(v)}]"
      case TRecord(_)    => "dict"
      case TNamed(name)  => name

  private def ensureDataclassImport(out: StringBuilder): Unit =
    if !dataclassImported then
      out.insert(0, "from dataclasses import dataclass\n")
      dataclassImported = true

  private def line(text: String, indent: Int, out: StringBuilder): Unit =
    out.append(" " * (indentSize * indent))
    out.append(text)
    out.append("\n")
