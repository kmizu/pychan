package pychan

import scala.collection.mutable

sealed trait Type:
  def repr: String = this match
    case IntType              => "int"
    case StringType           => "string"
    case BoolType             => "bool"
    case NoneType             => "none"
    case ListType(elem)       => s"list[${elem.repr}]"
    case DictType(k, v)       => s"dict[${k.repr}, ${v.repr}]"
    case RecordType(fields)   =>
      val inside = fields.map { case (k, v) => s"$k: ${v.repr}" }.mkString(", ")
      s"record{$inside}"
    case FunctionType(params, ret) =>
      val ps = params.map(_.repr).mkString(", ")
      s"fn($ps): ${ret.repr}"
    case DataClassType(name, _, fields) =>
      val inside = fields.map { case (k, v) => s"$k: ${v.repr}" }.mkString(", ")
      s"dataclass $name{$inside}"
    case AnyType              => "any"

  override def toString: String = repr

case object IntType extends Type
case object StringType extends Type
case object BoolType extends Type
case object NoneType extends Type
case class ListType(elem: Type) extends Type
case class DictType(key: Type, value: Type) extends Type
case class RecordType(fields: Map[String, Type]) extends Type
case class FunctionType(params: List[Type], returnType: Type) extends Type
case class DataClassType(name: String, params: List[Type], fields: Map[String, Type]) extends Type
case object AnyType extends Type

final case class TypeError(message: String) extends RuntimeException(message)
object TypeError:
  def at(pos: Option[Position], message: String): TypeError =
    pos.map(p => TypeError(s"[${p}] $message")).getOrElse(TypeError(message))

class TypeChecker:
  private val scopes: mutable.Stack[mutable.Map[String, (Type, Boolean)]] =
    mutable.Stack(mutable.Map.empty)
  private val functions: mutable.Map[String, FunctionType] = mutable.Map.empty
  private val dataclasses: mutable.Map[String, DataClassType] = mutable.Map.empty
  private val returnStack: mutable.Stack[Option[Type]] = mutable.Stack.empty

  private val builtinNames: Set[String] =
    Set("len", "print", "range", "int", "str", "bool", "list", "sum")

  def check(stmts: List[Stmt]): Unit =
    // predeclare dataclasses
    stmts.collect { case DataclassDef(name, params, fields, _) =>
      val paramTypes = params.map(_.ann.map(resolveType).getOrElse(AnyType))
      val paramFieldMap = params.map(p => p.name -> p.ann.map(resolveType).getOrElse(AnyType)).toMap
      val extraFields = fields.map { case (k, v) => k -> resolveType(v) }.toMap
      val fieldTypes = paramFieldMap ++ extraFields
      dataclasses += name -> DataClassType(name, paramTypes, fieldTypes)
    }
    // predeclare functions for recursion
    stmts.collect { case FnDef(name, params, returnAnn, _) =>
      val paramTypes = params.map(_.ann.map(resolveType).getOrElse(AnyType))
      val ret = returnAnn.map(resolveType).getOrElse(AnyType)
      functions += name -> FunctionType(paramTypes, ret)
    }
    stmts.foreach(checkStmt)

  private def checkStmt(stmt: Stmt): Unit =
    stmt match
      case ValDecl(name, expr, isMutable, ann) =>
        val exprType = checkExpr(expr)
        val tpe = ann.map(resolveType).getOrElse(exprType)
        ensureAssignable(tpe, exprType, s"Binding '$name'")
        declare(name, tpe, isMutable)
      case Assign(name, expr) =>
        val (expected, mutableBinding) =
          lookup(name).getOrElse(throw TypeError(s"Assignment to undefined variable '$name'"))
        if !mutableBinding then throw TypeError(s"Cannot reassign immutable val '$name'")
        val valueType = checkExpr(expr)
        ensureAssignable(expected, valueType, s"Assignment to '$name'")
      case IfStmt(cond, thenBranch, elseBranch) =>
        requireBoolean(cond, "if condition")
        withScope {
          thenBranch.foreach(checkStmt)
        }
        withScope {
          elseBranch.foreach(checkStmt)
        }
      case WhileStmt(cond, body) =>
        requireBoolean(cond, "while condition")
        withScope {
          body.foreach(checkStmt)
        }
      case ForStmt(name, iterable, body) =>
        val iterType = checkExpr(iterable)
        val elemType = iterType match
          case ListType(elem) => elem
          case DictType(k, v) => RecordType(Map("key" -> k, "value" -> v))
          case AnyType        => AnyType
          case other          => throw TypeError(s"Cannot iterate over $other; only lists or dictionaries are supported")
        withScope {
          declare(name, elemType, isMutable = true)
          body.foreach(checkStmt)
        }
      case ExprStmt(expr) =>
        checkExpr(expr)
      case FnDef(name, params, returnAnn, body) =>
        val fnType = functions.getOrElse(name, FunctionType(List.fill(params.size)(AnyType), AnyType))
        withScope {
          params.zip(fnType.params).foreach { case (p, pt) =>
            val t = p.ann.map(resolveType).getOrElse(pt)
            declare(p.name, t, isMutable = false)
          }
          returnStack.push(None)
          body.foreach(checkStmt)
          val inferredReturn = returnStack.pop().getOrElse(NoneType)
          val declaredReturn = returnAnn.map(resolveType).getOrElse(inferredReturn)
          ensureAssignable(declaredReturn, inferredReturn, s"Return of '$name'")
          functions.update(name, fnType.copy(returnType = declaredReturn))
        }
      case DataclassDef(name, params, fields, methods) =>
        val dcType = dataclasses.getOrElse(name, DataClassType(name, params.map(_ => AnyType), fields.map { case (k, v) => k -> resolveType(v) }.toMap))
        methods.foreach { m =>
          withScope {
            declare("self", dcType, isMutable = false)
            m.params.foreach { p =>
              val t = p.ann.map(resolveType).getOrElse(AnyType)
              declare(p.name, t, isMutable = false)
            }
            returnStack.push(None)
            m.body.foreach(checkStmt)
            val inferred = returnStack.pop().getOrElse(NoneType)
            val declared = m.returnAnn.map(resolveType).getOrElse(inferred)
            ensureAssignable(declared, inferred, s"Return of method '${m.name}'")
          }
        }
      case Return(exprOpt) =>
        if returnStack.isEmpty then throw TypeError("return used outside of function")
        val retType = exprOpt.map(checkExpr).getOrElse(NoneType)
        val current = returnStack.pop()
        val updated = current match
          case Some(t) => unifyPair(t, retType)
          case None    => retType
        returnStack.push(Some(updated))
      case ImportStmt(module, alias) =>
        val name = alias.getOrElse(module.takeWhile(_ != '.'))
        declare(name, AnyType, isMutable = false)
      case FromImportStmt(_, names) =>
        names.foreach { case (n, alias) => declare(alias.getOrElse(n), AnyType, isMutable = false) }

  private def checkExpr(expr: Expr): Type =
    expr match
      case Var(name) =>
        lookup(name)
          .map(_._1)
          .orElse(dataclasses.get(name).map(dc => FunctionType(dc.params, dc)))
          .orElse(functions.get(name))
          .orElse(builtinAsFunction(name))
          .getOrElse(throw TypeError(s"Unknown variable '$name'"))
      case IntLit(_)  => IntType
      case StrLit(_)  => StringType
      case BoolLit(_) => BoolType
      case NoneLit    => NoneType
      case ListLit(values) =>
        val elemTypes = values.map(checkExpr)
        ListType(unifyAll(elemTypes).getOrElse(AnyType))
      case DictLit(pairs) =>
        val keyTypes = pairs.map { case (k, _) => checkExpr(k) }
        val valueTypes = pairs.map { case (_, v) => checkExpr(v) }
        DictType(unifyAll(keyTypes).getOrElse(AnyType), unifyAll(valueTypes).getOrElse(AnyType))
      case RecordLit(fields) =>
        val typed = fields.map { case (k, v) => k -> checkExpr(v) }.toMap
        RecordType(typed)
      case Unary(UnaryOp.Negate, inner) =>
        val t = checkExpr(inner)
        ensureNumeric(t, "Unary '-'")
        t
      case Unary(UnaryOp.Not, inner) =>
        requireBoolean(inner, "Unary 'not'")
        BoolType
      case Binary(left, op, right) =>
        val lt = checkExpr(left)
        val rt = checkExpr(right)
        op match
          case BinaryOp.Add =>
            (lt, rt) match
              case (StringType, StringType)     => StringType
              case (ListType(le), ListType(re)) => ListType(unifyPair(le, re))
              case (IntType, IntType)           => IntType
              case (AnyType, other)             => other
              case (other, AnyType)             => other
              case _ =>
                throw TypeError(s"Operator '+' expects matching numeric, string, or list types, found $lt and $rt")
          case BinaryOp.Sub | BinaryOp.Mul | BinaryOp.Div | BinaryOp.Mod =>
            ensureNumeric(lt, s"Left operand of $op")
            ensureNumeric(rt, s"Right operand of $op")
            IntType
          case BinaryOp.Eq | BinaryOp.Neq =>
            ensureComparable(lt, rt, op.toString)
            BoolType
          case BinaryOp.Lt | BinaryOp.Lte | BinaryOp.Gt | BinaryOp.Gte =>
            ensureOrdered(lt, rt, op.toString)
            BoolType
          case BinaryOp.And | BinaryOp.Or =>
            ensureBoolean(lt, s"Left operand of $op")
            ensureBoolean(rt, s"Right operand of $op")
            BoolType
      case Field(target, name) =>
        checkExpr(target) match
          case RecordType(fields) =>
            fields.getOrElse(name, throw TypeError(s"Unknown record field '$name'"))
          case DataClassType(_, _, fields) =>
            fields.getOrElse(name, throw TypeError(s"Unknown dataclass field '$name'"))
          case _ =>
            throw TypeError(s"Cannot access field '$name' on non-record")
      case Index(target, index) =>
        checkExpr(target) match
          case ListType(elem) =>
            ensureNumeric(checkExpr(index), "List index")
            elem
          case DictType(k, v) =>
            val idxT = checkExpr(index)
            ensureAssignable(k, idxT, "Dictionary key")
            v
          case DataClassType(_, _, fields) =>
            checkExpr(index) match
              case StringType =>
                fields.getOrElse(
                  index match
                    case StrLit(key) => key
                    case _           => throw TypeError("Indexing dataclass expects string literal key"),
                  throw TypeError("Unknown dataclass field")
                )
              case other => throw TypeError(s"Indexing dataclass expects string key, found $other")
          case AnyType =>
            checkExpr(index)
            AnyType
          case _ =>
            throw TypeError("Indexing only supported on lists and dictionaries")
      case Call(callee, args) =>
        callee match
          case Var(name) if builtinNames.contains(name) =>
            checkBuiltin(name, args)
          case Var(name) if dataclasses.contains(name) =>
            val dc = dataclasses(name)
            if dc.params.size != args.size then
              throw TypeError(s"Dataclass '$name' expects ${dc.params.size} args, found ${args.size}")
            dc.params.zip(args).foreach { case (expected, arg) =>
              val actual = checkExpr(arg)
              ensureAssignable(expected, actual, s"dataclass '$name' argument")
            }
            dc
          case _ =>
            val calleeType = callee match
              case Var(name) => functions.get(name).getOrElse(checkExpr(callee))
              case _         => checkExpr(callee)
            calleeType match
              case FunctionType(params, ret) =>
                if params.nonEmpty && params.size != args.size then
                  throw TypeError(s"Function expects ${params.size} args, found ${args.size}")
                args.zipAll(params, None, AnyType).foreach { case (argExpr, expected) =>
                  val actual = argExpr match
                    case e: Expr => checkExpr(e)
                    case _       => AnyType
                  ensureAssignable(expected, actual, "function argument")
                }
                ret
              case AnyType =>
                args.foreach(checkExpr)
                AnyType
              case other =>
                throw TypeError(s"Cannot call non-function of type $other")
      case Interpolated(parts) =>
        parts.foreach {
          case Left(_)  => ()
          case Right(e) => checkExpr(e)
        }
        StringType

  private def declare(name: String, tpe: Type, isMutable: Boolean): Unit =
    val current = scopes.head
    if current.contains(name) then throw TypeError(s"Variable '$name' already defined in this scope")
    current += name -> (tpe, isMutable)

  private def lookup(name: String): Option[(Type, Boolean)] =
    scopes.iterator.collectFirst { case scope if scope.contains(name) => scope(name) }

  private def builtinAsFunction(name: String): Option[FunctionType] =
    if builtinNames.contains(name) then Some(FunctionType(Nil, AnyType)) else None

  private def checkBuiltin(name: String, args: List[Expr]): Type =
    name match
      case "len" =>
        expectArity(name, args, 1)
        val t = checkExpr(args.head)
        t match
          case ListType(_) | DictType(_, _) | StringType | AnyType => IntType
          case other => throw TypeError(s"len expects list, dict, or string, found $other")
      case "range" =>
        if args.isEmpty || args.size > 3 then
          throw TypeError(s"range expects 1 to 3 integer arguments, found ${args.size}")
        args.foreach(a => ensureNumeric(checkExpr(a), "range argument"))
        ListType(IntType)
      case "print" =>
        expectArity(name, args, 1)
        args.foreach(checkExpr)
        NoneType
      case "int" =>
        expectArity(name, args, 1)
        checkExpr(args.head)
        IntType
      case "str" =>
        expectArity(name, args, 1)
        checkExpr(args.head)
        StringType
      case "bool" =>
        expectArity(name, args, 1)
        checkExpr(args.head)
        BoolType
      case "list" =>
        args match
          case Nil => ListType(AnyType)
          case head :: Nil =>
            checkExpr(head) match
              case ListType(elem) => ListType(elem)
              case _              => ListType(AnyType)
          case _ => throw TypeError("list expects 0 or 1 argument")
      case "sum" =>
        expectArity(name, args, 1)
        checkExpr(args.head) match
          case ListType(IntType) => IntType
          case ListType(other)   => throw TypeError(s"sum expects list[int], found list[$other]")
          case other             => throw TypeError(s"sum expects list[int], found $other")
      case _ =>
        throw TypeError(s"Unknown builtin '$name'")

  private def expectArity(name: String, args: List[Expr], n: Int): Unit =
    if args.size != n then throw TypeError(s"$name expects $n arguments, found ${args.size}")

  private def withScope[T](body: => T): T =
    scopes.push(mutable.Map.empty)
    try body
    finally scopes.pop()

  private def ensureNumeric(t: Type, context: String): Unit =
    if t != IntType && t != AnyType then throw TypeError(s"$context expects int, found $t")

  private def ensureBoolean(t: Type, context: String): Unit =
    if t != BoolType && t != AnyType then throw TypeError(s"$context expects bool, found $t")

  private def requireBoolean(expr: Expr, context: String): Unit =
    val t = checkExpr(expr)
    ensureBoolean(t, context)

  private def ensureComparable(left: Type, right: Type, context: String): Unit =
    if left != right && left != AnyType && right != AnyType then
      throw TypeError(s"$context expects comparable types, found $left and $right")

  private def ensureOrdered(left: Type, right: Type, context: String): Unit =
    ensureComparable(left, right, context)
    left match
      case IntType | StringType | AnyType => ()
      case _ =>
        throw TypeError(s"$context expects ordered types (int or string), found $left")

  private def ensureAssignable(expected: Type, actual: Type, context: String): Unit =
    if !isAssignable(expected, actual) then
      throw TypeError(s"$context type mismatch: expected $expected, found $actual")

  private def unifyAll(types: List[Type]): Option[Type] =
    if types.isEmpty then None
    else if types.distinct.size == 1 then Some(types.head)
    else Some(AnyType)

  private def unifyPair(a: Type, b: Type): Type =
    if a == b then a
    else if a == AnyType then b
    else if b == AnyType then a
    else AnyType

  private def resolveType(texpr: TypeExpr): Type =
    texpr match
      case TInt         => IntType
      case TString      => StringType
      case TBool        => BoolType
      case TNone        => NoneType
      case TList(inner) => ListType(resolveType(inner))
      case TDict(k, v)  => DictType(resolveType(k), resolveType(v))
      case TRecord(fs)  => RecordType(fs.map { case (k, v) => k -> resolveType(v) })
      case TNamed(name) =>
        dataclasses.getOrElse(name, throw TypeError(s"Unknown type '$name'"))

  private def isAssignable(expected: Type, actual: Type): Boolean =
    (expected, actual) match
      case (AnyType, _) | (_, AnyType) => true
      case (ListType(e1), ListType(e2)) => isAssignable(e1, e2)
      case (DictType(k1, v1), DictType(k2, v2)) =>
        isAssignable(k1, k2) && isAssignable(v1, v2)
      case (RecordType(f1), RecordType(f2)) =>
        f1.forall { case (k, v) => f2.get(k).exists(isAssignable(v, _)) }
      case (DataClassType(n1, _, _), DataClassType(n2, _, _)) => n1 == n2
      case (FunctionType(p1, r1), FunctionType(p2, r2)) =>
        p1.size == p2.size && p1.zip(p2).forall(isAssignable) && isAssignable(r1, r2)
      case _ => expected == actual
