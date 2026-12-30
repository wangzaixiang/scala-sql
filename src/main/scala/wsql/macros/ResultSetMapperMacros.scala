package wsql.macros

import java.sql.*
import scala.quoted.*
import wsql.*

object ResultSetMapperMacros:

  inline def resultSetMapper[T] = ${resultSetMapperImpl[T]}

  def resultSetMapperImpl[T: Type](using Quotes): Expr[ResultSetMapper[T]] =
    import quotes.reflect.*

    val rawTpe = TypeRepr.of[T]
    val rawSym = TypeTree.of[T].symbol
    val namedTuple = NamedTupleMacros.extractNamedTuple(rawTpe)

    // extract @UseColumnMapper(classOf[T]) if exists
    val columnMapper: CaseClassColumnMapper =
      if !rawSym.exists then IdentityMapping()
      else
        val columnMapperSymbol = TypeTree.of[UseColumnMapper].symbol
        rawSym.getAnnotation(columnMapperSymbol).map(_.asExpr) match
          case Some('{ UseColumnMapper($value) } ) =>
            value match
              case '{ $x: t } =>
                TypeRepr.of[t].widen.asInstanceOf[AppliedType] match
                  case AppliedType(base, List(clazz)) =>
                    Class.forName(clazz.widen.show).nn.getDeclaredConstructor().newInstance().asInstanceOf[CaseClassColumnMapper]
          case None => IdentityMapping()
          case _ => report.error("UseColumnMapper annotation must be classOf[CaseClassColumnMapper]"); IdentityMapping()

    val defaultParams: Map[String, Expr[Any]] =
      if namedTuple.isDefined then Map.empty
      else
        val sym = rawSym
        val comp = sym.companionClass
        val module = Ref(sym.companionModule)

        val names = for p <- sym.caseFields if p.flags.is(Flags.HasDefault) yield p.name
        val body = comp.tree.asInstanceOf[ClassDef].body
        val idents: List[Expr[?]] = for case deff @ DefDef(name, _, _, _) <- body if name.startsWith("$lessinit$greater$default$")
          yield module.select(deff.symbol).asExpr

        names.zip(idents).toMap

    def isPrimitive(tpe: TypeRepr): Boolean =
      val anyVal = TypeRepr.of[AnyVal]
      tpe <:< anyVal

    // '{ new CaseField[f.type](f.name, f.default)(using JdbcValueMapper[f.type])($rs) }
    def rsGetField(rs: Expr[ResultSet], name: String, fieldTpe: TypeRepr, defaultOpt: Option[Expr[Any]]): Term =
      val columnName = columnMapper.columnName(name)

      val expr: Expr[Any] = fieldTpe.asType match
        case '[ft] =>
          Expr.summon[JdbcValueAccessor[ft]] match
            case Some(accessor) =>
              Type.of[ft] match
                case '[Option[t2]] => // Option[Int] ->
                  val primitive = isPrimitive(TypeRepr.of[t2])
                  val defaultExpr: Expr[Option[t2]] = defaultOpt match
                    case Some(deff) => '{ ${deff}.asInstanceOf[Option[t2]] }
                    case None => '{ None }

                  if primitive then
                    '{ withDefaultOptionAnyVal[t2](${Expr(columnName)}, ${defaultExpr}, $rs)(using ${Expr.summon[JdbcValueAccessor[t2]].get}) }
                  else
                    '{ withDefaultOptionAnyRef[t2](${Expr(columnName)}, ${defaultExpr}, $rs)(using ${Expr.summon[JdbcValueAccessor[t2|Null]].get}) }

                case _ => // not Option[?]
                  val primitive = isPrimitive(TypeRepr.of[ft])
                  defaultOpt match
                    case Some(deff) =>
                      val defaultExpr: Expr[Option[Any]] = '{ Some($deff) }
                      '{ withDefault[ft](${Expr(columnName)}, ${Expr(primitive)}, ${defaultExpr}.asInstanceOf[Some[ft]], $rs)(using $accessor) }
                    case None =>
                      '{ withoutDefault[ft](${Expr(columnName)}, $rs)(using $accessor) }

            case None => // No JdbcValueAccessor[ft] found
              report.error(s"No JdbcValueAccessor found, owner:${Type.show[T]} field:$name type:${Type.show[ft]}")
              '{ ??? }
      expr.asTerm

    // '{ new T( field1, field2, ... ) } or NamedTuple construction
    def buildBeanFromRs(rs: Expr[ResultSet]): Expr[T] =
      namedTuple match
        case Some((names, fieldTypes)) =>
          val terms = names.zip(fieldTypes).map { case (name, ft) =>
            rsGetField(rs, name, ft, None)
          }
          NamedTupleMacros.buildNamedTuple[T](fieldTypes, terms)
        case None =>
          val tpeSym = rawSym
          val terms: List[Term] = tpeSym.caseFields.map { field =>
            val fieldTpe = field.tree.asInstanceOf[ValDef].tpt.tpe
            rsGetField(rs, field.name, fieldTpe, defaultParams.get(field.name))
          }
          val constructor = tpeSym.primaryConstructor
          ValDef.let(Symbol.spliceOwner, terms) { refs =>
            Apply(Select(New(TypeTree.of[T]), constructor), refs)
          }.asExpr.asInstanceOf[Expr[T]]

    val expr = '{
      new ResultSetMapper[T]:
        def from(rs: ResultSet): T = ${buildBeanFromRs('{rs})}
    }

//    println("expr: " + expr.show)

    expr
