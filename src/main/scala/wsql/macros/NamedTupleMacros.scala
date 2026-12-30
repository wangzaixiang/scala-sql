package wsql.macros

import scala.quoted.*

private[macros] object NamedTupleMacros:

  /** Detect a Scala 3 NamedTuple type and extract field names and field types. */
  def extractNamedTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): Option[(List[String], List[q.reflect.TypeRepr])] =
    import q.reflect.*
    tpe.dealias match
      case AppliedType(tycon, List(namesTpe, valuesTpe))
        if tycon.typeSymbol.fullName == "scala.NamedTuple$.NamedTuple" =>
        val names = flattenTuple(namesTpe).map(extractName)
        val fieldTypes = flattenTuple(valuesTpe)
        if names.length != fieldTypes.length then
          report.errorAndAbort(s"NamedTuple names/values size mismatch: ${names.length} vs ${fieldTypes.length}")
        Some((names, fieldTypes))
      case _ => None

  def isNamedTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): Boolean =
    extractNamedTuple(tpe).isDefined

  private def flattenTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    val d = tpe.dealias
    if isEmptyTuple(d) then Nil
    else
      d match
        case AppliedType(tycon, args) =>
          val sym = tycon.typeSymbol
          if sym.name == "*:" || sym.fullName == "scala.*:" then
            args match
              case head :: tail :: Nil => head :: flattenTuple(tail)
              case _ => args
          else if sym.name.startsWith("Tuple") &&
              sym.name.drop(5).nonEmpty &&
              sym.name.drop(5).forall(_.isDigit) then
            args
          else
            report.errorAndAbort(s"Unsupported tuple type in NamedTuple: ${d.show}")
        case _ =>
          report.errorAndAbort(s"Unsupported tuple type in NamedTuple: ${d.show}")

  private def isEmptyTuple(using q: Quotes)(tpe: q.reflect.TypeRepr): Boolean =
    import q.reflect.*
    tpe.dealias =:= TypeRepr.of[EmptyTuple]

  private def extractName(using q: Quotes)(tpe: q.reflect.TypeRepr): String =
    import q.reflect.*
    tpe.dealias match
      case ConstantType(StringConstant(s)) => s
      case other =>
        report.errorAndAbort(s"Expected string literal in NamedTuple field names, found: ${other.show}")

  /** Read field at `index` from a NamedTuple term, typed as `fieldType`.
    *
    * NamedTuple is an opaque type over Tuple; its field selectors are compiler desugared and
    * are not visible as members through quotes reflection, so access is done on the Tuple view.
    */
  def namedTupleField(using q: Quotes)(term: q.reflect.Term, index: Int, fieldType: q.reflect.TypeRepr): q.reflect.Term =
    import q.reflect.*
    fieldType.asType match
      case '[ft] =>
        val termExpr = term.asExpr.asInstanceOf[Expr[Any]]
        val tuple = '{ $termExpr.asInstanceOf[Tuple] }
        val elem = '{ $tuple.productElement(${Expr(index)}) }
        '{ $elem.asInstanceOf[ft] }.asTerm

  /** Build a NamedTuple of type T from already-typed field expressions. */
  def buildNamedTuple[T: Type](using q: Quotes)(
      fieldTypes: List[q.reflect.TypeRepr],
      fieldTerms: List[q.reflect.Term]
  ): Expr[T] =
    import q.reflect.*
    require(fieldTypes.length == fieldTerms.length)
    val n = fieldTerms.length
    val tupleTerm: Term =
      if n == 0 then
        '{ EmptyTuple }.asTerm
      else if n <= 22 then
        val module = Symbol.requiredModule(s"scala.Tuple$n")
        val applySelect = Select.unique(Ref(module), "apply")
        val typeTrees = fieldTypes.map { ft =>
          ft.asType match
            case '[t] => TypeTree.of[t]
        }
        Apply(TypeApply(applySelect, typeTrees), fieldTerms)
      else
        val seq = Expr.ofSeq(fieldTerms.map(_.asExpr.asInstanceOf[Expr[Any]]))
        '{ Tuple.fromArray(($seq).toArray[Any]) }.asTerm
    val tupleExpr = tupleTerm.asExpr
    '{ $tupleExpr.asInstanceOf[T] }
