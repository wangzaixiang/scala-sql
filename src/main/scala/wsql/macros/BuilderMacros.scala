package wsql.macros

import scala.quoted.*
import java.sql.Connection
import java.util.concurrent.atomic.AtomicInteger
import scala.deriving.Mirror

object BuilderMacros {

  private type RecKey = (String, String)
  private val convCounter = new AtomicInteger(0)

  private def recKey(using Quotes)(src: quotes.reflect.TypeRepr, dst: quotes.reflect.TypeRepr): RecKey =
    (src.widen.dealias.show, dst.widen.dealias.show)

  def defaultParamsForCaseClass[T: Type](using Quotes): Map[String, Expr[Any]] =
    import quotes.reflect._
    val sym = TypeTree.of[T].symbol
    val comp = sym.companionClass
    val module = Ref(sym.companionModule)

    val names = for p <- sym.caseFields if p.flags.is(Flags.HasDefault) yield p.name
    val body = comp.tree.asInstanceOf[ClassDef].body
    val idents: List[Expr[?]] = for case deff @ DefDef(name, _, _, _) <- body if name.startsWith("$lessinit$greater$default$")
      yield module.select(deff.symbol).asExpr

    names.zip(idents).toMap

  // tryBuild[ String, Int ]
  private def tryBuildExpr[f: Type, t: Type](src: Expr[f], ctx: Map[RecKey, Expr[Any]])(using Quotes): Option[Expr[t]] =
    import quotes.reflect.*

    def isOption[a:Type]: Boolean =
      TypeRepr.of[a] <:< TypeRepr.of[Option[?]]

    def directConvert: Option[Expr[t]] =
      if TypeRepr.of[f] <:< TypeRepr.of[t] then Some(src.asInstanceOf[Expr[t]])
      else None

    def implicitConversion: Option[Expr[t]] = Expr.summon[Conversion[f,t]] match
      case Some(conv) => Some('{ $conv.apply($src) })
      case None => None

    // X[a] => X[b]
    def mapElement: Option[Expr[t]] =
      (TypeRepr.of[f].widen, TypeRepr.of[t].widen) match
        case (AppliedType(f_base, f_args), AppliedType(t_base, t_args)) if f_base == t_base && f_args.size == 1 && t_args.size == 1 && f_args(0) != t_args(0) =>

          val typeXB: Type[?] = f_base.appliedTo(t_args).asType
          (typeXB, f_args(0).asType, t_args(0).asType) match
            case ('[xb], '[a], '[b]) =>
              val element_conversion = tryBuildFunc[a, b](ctx)
              element_conversion match
                case Some(conv) =>
                  val map = Select.unique(src.asTerm, "map")
                  val typeApply = TypeApply( map, List( TypeTree.of[b] ) )
                    Some( Apply(typeApply, List(conv.asTerm)).asExpr.asInstanceOf[Expr[t]] )
                case _ => None
            case _ => None

        case _ => None

    // X[a] => Y[b]
    def mapContainerAndElement: Option[Expr[t]] =
      (TypeRepr.of[f].widen, TypeRepr.of[t].widen) match
        case (AppliedType(f_base, f_args), AppliedType(t_base, t_args)) if f_base != t_base && f_args.size == 1 && t_args.size == 1 && f_args(0) != t_args(0) =>

          val typeYA: Type[?] = t_base.appliedTo(f_args).asType
          (typeYA, f_args(0).asType, t_args(0).asType) match
            case ('[ya], '[a], '[b]) =>
              val base_conversion = Expr.summon[ Conversion[f,ya] ]

              val element_conversion = tryBuildFunc[a, b](ctx)

              (base_conversion, element_conversion) match
                case (Some(conv1), Some(conv2)) =>
                  val x = '{ $conv1($src) }
                  val map = Select.unique(x.asTerm, "map")
                  val typeApply = TypeApply( map, List( TypeTree.of[b] ) )
                  Some( Apply(typeApply, List(conv2.asTerm)).asExpr.asInstanceOf[Expr[t]] )
                case _ => None
            case _ => None

        case _ => None

    // A => Option[B]
    def toOption: Option[Expr[t]] =
      val isPrimitive = TypeRepr.of[f] <:< TypeRepr.of[AnyVal]
      if !isOption[f] && isOption[t] then
        TypeRepr.of[t].widen match
          case AppliedType(t_base, t_args) =>
            t_args(0).asType match
              case '[t2] =>
                tryBuildExpr[f, t2](src, ctx).map ( conv =>
                  if(isPrimitive)
                    '{ Option($conv).asInstanceOf[t] }
                  else
                    '{ (if($src == null) None else Option($conv)).asInstanceOf[t] }
                )
      else None

    // Option[A] => B
    def unapplyOption: Option[Expr[t]] =
      if( isOption[f] && !isOption[t]) then
        TypeRepr.of[f].widen match
          case AppliedType(f_base, f_args) =>
            f_args(0).asType match
              case '[f2] =>
                tryBuildFunc[f2, t](ctx).map( conv => // TODO primitive type
                    '{ $src.asInstanceOf[Option[f2]].map($conv).getOrElse(null.asInstanceOf[t]) }
                )
      else None

    def isProductType(tpe: TypeRepr): Boolean =
      val w = tpe.widen
      w.typeSymbol.flags.is(Flags.Case) || NamedTupleMacros.isNamedTuple(w)

    def caseClassConvert: Option[Expr[t]] =
      if isProductType(TypeRepr.of[f]) && isProductType(TypeRepr.of[t]) then
        Some(convertProduct[f, t](src, ctx))
      else None

    directConvert
      .orElse(implicitConversion)
      .orElse(toOption)
      .orElse(unapplyOption)
      .orElse(mapElement)
      .orElse(mapContainerAndElement)
      .orElse(caseClassConvert)

  /** Convert one product (case class or NamedTuple) to another.
    *
    * A local lazy recursive function is used as a memoized conversion boundary, so
    * self/mutually recursive product types do not cause infinite macro expansion.
    */
  private def convertProduct[f: Type, t: Type](src: Expr[f], ctx: Map[RecKey, Expr[Any]])(using Quotes): Expr[t] =
    import quotes.reflect.*
    val key = recKey(TypeRepr.of[f], TypeRepr.of[t])
    ctx.get(key) match
      case Some(fn) =>
        val func = fn.asInstanceOf[Expr[Function1[f, t]]]
        '{ $func.apply($src) }
      case None =>
        val fnType = TypeRepr.of[Function1[f, t]]
        val name = s"$$beanBuilderConv${convCounter.incrementAndGet()}"
        val sym = Symbol.newVal(Symbol.spliceOwner, name, fnType, Flags.Lazy, Symbol.noSymbol)
        val refFn = Ref(sym).asExpr.asInstanceOf[Expr[Function1[f, t]]]
        val nestedCtx = ctx.updated(key, refFn)
        val rhs: Expr[Function1[f, t]] = '{
          (arg: f) =>
            ${ buildCaseClassImplWithContext[t](
                '{ Seq(arg) }.asInstanceOf[Expr[Seq[Any]]],
                '{ Seq.empty[(String, Any)] },
                nestedCtx
              ) }
        }
        val valDef = ValDef(sym, Some(rhs.asTerm))
        val call = '{ $refFn.apply($src) }
        Block(List(valDef), call.asTerm).asExpr.asInstanceOf[Expr[t]]

  private def tryBuildFunc[f: Type, t: Type](ctx: Map[RecKey, Expr[Any]])(using Quotes): Option[Expr[Function1[f,t]]] =
    try
      Some( '{ (src: f) => ${ tryBuildExpr[f, t]('{src}, ctx).get } } )
    catch
      case ex: NoSuchElementException => None

  def extractSeq(seqs: Expr[Seq[Any]])(using quotes: Quotes): List[quotes.reflect.Term] =
    import quotes.reflect.*
    seqs.asTerm match
      case Inlined(_, Nil, Typed(Repeated(terms, _), _)) => terms
      case Inlined(_, Nil, Apply( TypeApply( Select(seq, "apply"), _), List(Typed(Repeated(terms, _), _)))) => terms
      case _ => Nil

  def buildCaseClassImpl[T:Type](sources: Expr[Seq[Any]])(additions: Expr[Seq[(String, Any)]])(using Quotes): Expr[T] =
    buildCaseClassImplWithContext[T](sources, additions, Map.empty)

  private def buildCaseClassImplWithContext[T: Type](
      sources: Expr[Seq[Any]],
      additions: Expr[Seq[(String, Any)]],
      ctx: Map[RecKey, Expr[Any]]
  )(using Quotes): Expr[T] =
    import quotes.reflect.*

    val targetNamedTuple = NamedTupleMacros.extractNamedTuple(TypeRepr.of[T])
    val targetSym = TypeTree.of[T].symbol
    if targetNamedTuple.isEmpty && !targetSym.flags.is(Flags.Case) then
      report.errorAndAbort(s"BeanBuilder target must be a case class or NamedTuple, found: ${Type.show[T]}")

    case class SourceInfo(term: Term, fields: Map[String, (TypeRepr, Term)])

    val sourceInfos: List[SourceInfo] = extractSeq(sources).flatMap { term =>
      val srcTpe = term.tpe.widen
      NamedTupleMacros.extractNamedTuple(srcTpe) match
        case Some((names, fieldTypes)) =>
          val fields = names.zip(fieldTypes).zipWithIndex.map { case ((name, ft), idx) =>
            name -> (ft, NamedTupleMacros.namedTupleField(term, idx, ft))
          }.toMap
          Some(SourceInfo(term, fields))
        case None =>
          val tpeSym = srcTpe.typeSymbol
          if tpeSym.flags.is(Flags.Case) then
            val fields = tpeSym.caseFields.map { f =>
              val ft = f.tree.asInstanceOf[ValDef].tpt.tpe
              f.name -> (ft, Select.unique(term, f.name))
            }.toMap
            Some(SourceInfo(term, fields))
          else None
    }

    val additionParams: Map[String, Expr[Any]] = extractSeq(additions).flatMap: term =>
          term.asExpr match
            case '{ ($a: String) -> ($b: Any) } =>
              Some( Expr.unapply(a).get -> b )
            case '{ ($a: String, $b: Any) } => 
              Some( (Expr.unapply(a).get, b) )
            case _ => // TODO support (String, Any)
              report.error("*** unmatched expr " + term.show)
              None
        .toMap

    val targetFields: List[(String, TypeRepr)] =
      targetNamedTuple match
        case Some((names, fieldTypes)) => names.zip(fieldTypes)
        case None =>
          targetSym.caseFields.map { f =>
            (f.name, f.tree.asInstanceOf[ValDef].tpt.tpe)
          }

    val defaultParams: Map[String, Expr[Any]] =
      if targetNamedTuple.isDefined then Map.empty
      else defaultParamsForCaseClass[T]

    def dump[T](source: Expr[T]): Expr[T] =
      println("dump:" + source.show)
      println("dump:" + source.asTerm.show(using Printer.TreeStructure))
      source

    val fieldExprs: List[Term] = targetFields.map { case (name, fieldTpe) =>

      def defaultValue: Option[Expr[Any]] = defaultParams.get(name) match
        case Some(expr) => Some(expr)
        case None => // test field's type is Option[?]
          val isOption = fieldTpe.widen <:< TypeRepr.of[Option[?]]
          if isOption then Some('{ None })
          else None

      def fromSourceFields: Option[Expr[Any]] =
        val matches = sourceInfos.flatMap { src =>
          src.fields.get(name).map(field => (src, field))
        }
        matches match
          case Nil => None
          case (src, (srcTpe, srcTerm)) :: Nil =>
            (srcTpe.asType, fieldTpe.asType) match
              case ('[f], '[t]) =>
                val srcExpr = srcTerm.asExpr.asInstanceOf[Expr[Any]]
                tryBuildExpr[f, t](srcExpr.asInstanceOf[Expr[f]], ctx)
              case _ => None
          case _ =>
            report.error(s"field $name exists in multiple sources")  // TODO more information
            None

      val expr = additionParams.get(name)
        .orElse(fromSourceFields)
        .orElse(defaultValue)

      expr match
        case Some(expr) => expr.asTerm
        case None =>
          report.error(s"no value for field $name")
          ???
    }

    val block: Expr[T] = targetNamedTuple match
      case Some((_, fieldTypes)) =>
        NamedTupleMacros.buildNamedTuple[T](fieldTypes, fieldExprs)
      case None =>
        val constructor = TypeTree.of[T].tpe.typeSymbol.primaryConstructor
        ValDef.let( Symbol.spliceOwner, fieldExprs):  refs =>
          Apply( Select( New(TypeTree.of[T]), constructor), refs)
        .asExpr.asInstanceOf[Expr[T]]

//    dump(block)

    block

}
