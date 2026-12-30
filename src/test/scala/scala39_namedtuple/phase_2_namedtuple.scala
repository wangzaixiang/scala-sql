package scala39_namedtuple

import org.scalatest.funsuite.AnyFunSuite
import wsql.{*, given}
import wsql_test.SampleDB
import scala.NamedTuple

object Phase2NamedTupleTest:
  @UseColumnMapper(classOf[Camel2UnderscoreMapper])
  type MappedRow = (id: Int, name: String, isActive: Boolean)

  given ResultSetMapper[MappedRow] = ResultSetMapper.derived[MappedRow]

class Phase2NamedTupleTest extends AnyFunSuite:
  import Phase2NamedTupleTest.{*, given}

  type BasicRow = (id: Int, name: String, isActive: Boolean)

  test("task_2_1_resultset_mapper_basic_named_tuple") {
    val rows = SampleDB.dataSource.rows[BasicRow](
      sql"select id, name, is_active as isActive from test1"
    )
    assert(rows == List((id = 1, name = "test1", isActive = true)))
  }

  test("task_2_1_resultset_mapper_direct_type_syntax") {
    val rows = SampleDB.dataSource.rows[(id: Int, name: String)](
      sql"select id, name from test1"
    )
    assert(rows == List((id = 1, name = "test1")))
  }

  test("task_2_1_resultset_mapper_nullable_option_and_missing_option") {
    type RowT = (
      id: Int,
      name: String | Null,
      emptyValue: String | Null,
      emptyInt: Int | Null,
      missingOption: Option[String],
      missingInt: Option[Int]
    )
    val rows = SampleDB.dataSource.rows[RowT](
      sql"select id, name, empty_value as emptyValue, empty_int as emptyInt from test1"
    )
    val r = rows.head
    assert(r.id == 1)
    assert(r.name == "test1")
    assert(r.emptyValue == null)
    assert(r.emptyInt == null)
    assert(r.missingOption == None)
    assert(r.missingInt == None)
  }

  test("task_2_1_resultset_mapper_derived_and_row_api") {
    val mapper = ResultSetMapper.derived[BasicRow]
    val rowOpt = SampleDB.dataSource.row[BasicRow](
      sql"select id, name, is_active as isActive from test1 where id = ${1}"
    )
    assert(rowOpt.contains((id = 1, name = "test1", isActive = true)))

    var collected = List.empty[BasicRow]
    SampleDB.dataSource.eachRow[BasicRow](
      sql"select id, name, is_active as isActive from test1"
    ) { row => collected = collected :+ row }
    assert(collected == List((id = 1, name = "test1", isActive = true)))

    SampleDB.dataSource.withStatement { stmt =>
      val rs = stmt.executeQuery("select id, name, is_active as isActive from test1").nn
      assert(rs.next())
      val mapped = mapper.from(rs)
      assert(mapped == (id = 1, name = "test1", isActive = true))
    }
  }

  test("task_2_1_resultset_mapper_column_mapper_annotation_on_alias") {
    val rows = SampleDB.dataSource.rows[MappedRow](
      sql"select id, name, is_active from test1"
    )
    assert(rows == List((id = 1, name = "test1", isActive = true)))
  }

  test("task_2_1_resultset_mapper_missing_required_column") {
    type MissingRow = (id: Int, name: String, missing: Short)
    val caught = intercept[Exception] {
      SampleDB.dataSource.rows[MissingRow](sql"select id, name from test1")
    }
    assert(caught.getMessage.nn.contains("""Column "missing" not found """))
  }

  test("task_2_2_bean_builder_namedtuple_to_caseclass_and_back") {
    case class User(id: Int, name: String)
    val nt: (id: Int, name: String) = (id = 1, name = "Alice")
    val user = BeanBuilder.build[User](nt)
    assert(user == User(1, "Alice"))

    val built: (id: Int, name: String) = BeanBuilder.build[(id: Int, name: String)](User(2, "Bob"))
    assert(built == (id = 2, name = "Bob"))
  }

  test("task_2_2_bean_builder_namedtuple_to_namedtuple_conversions") {
    import BeanBuilder.CollectionConverters.given
    given Conversion[String, Int] with
      def apply(x: String): Int = Integer.parseInt(x)

    type Source = (name: String, age: String, tags: Seq[String], extra: String)
    type Target = (name: String, age: Option[Int], tags: List[String], missing: Option[String])
    val src: Source = (name = "Alice", age = "30", tags = Seq("a", "b"), extra = "ignored")

    val target: Target = BeanBuilder.build[Target](src)
    assert(target.name == "Alice")
    assert(target.age == Some(30))
    assert(target.tags == List("a", "b"))
    assert(target.missing == None)
  }

  test("task_2_2_bean_builder_multiple_sources_additions_and_option_default") {
    case class NameOnly(name: String)
    case class AgeInfo(age: Int)

    type Target = (name: String, age: Int, status: Option[String])
    val nt = (name = "Alice")
    val target: Target = BeanBuilder.build[Target](nt, AgeInfo(30))
    assert(target.name == "Alice")
    assert(target.age == 30)
    assert(target.status == None)

    val overridden: (name: String, age: Int) =
      BeanBuilder.build[(name: String, age: Int)](NameOnly("Bob"))("age" -> 40)
    assert(overridden == (name = "Bob", age = 40))
  }

  test("task_2_2_bean_builder_nested_and_collection_namedtuple") {
    case class AddressA(street: String, city: String)
    case class AddressB(street: String, city: String)
    case class PersonA(name: String, address: AddressA)
    case class PersonB(name: String, address: AddressB)

    val toNt: (name: String, address: AddressB) =
      BeanBuilder.build[(name: String, address: AddressB)](PersonA("A", AddressA("Main", "NY")))
    assert(toNt.name == "A" && toNt.address == AddressB("Main", "NY"))

    val personNt: (name: String, address: AddressB) = (name = "B", address = AddressB("Oak", "LA"))
    val fromNt: PersonB = BeanBuilder.build[PersonB](personNt)
    assert(fromNt == PersonB("B", AddressB("Oak", "LA")))

    case class Wrapper(name: String, address: (street: String, city: String))
    val fromNestedSource: PersonB =
      BeanBuilder.build[PersonB](Wrapper("C", (street = "Elm", city = "SF")))
    assert(fromNestedSource == PersonB("C", AddressB("Elm", "SF")))

    case class ItemA(name: String, count: Int)
    type ItemB = (name: String, count: Int)
    case class BoxA(items: Seq[ItemA])
    case class BoxB(items: List[ItemB])

    import BeanBuilder.CollectionConverters.given
    val box = BeanBuilder.build[BoxB](BoxA(Seq(ItemA("x", 1), ItemA("y", 2))))
    assert(box.items == List((name = "x", count = 1), (name = "y", count = 2)))
  }

  test("task_2_2_bean_builder_missing_required_namedtuple_field") {
    assertDoesNotCompile("""
      case class S(name: String)
      val nt: (name: String, age: Int) = wsql.BeanBuilder.build[(name: String, age: Int)](S("a"))
    """)
  }

  test("task_2_3_integration_sql_params_and_option_values") {
    val key = (id = 1, name = "unused")
    val row = SampleDB.dataSource.row[(id: Int, name: String)](
      sql"select id, name from test1 where id = ${key.id}"
    )
    assert(row.contains((id = 1, name = "test1")))

    type OptRow = (id: Int, presentOpt: Option[String], nullOpt: Option[String], presentNull: String | Null)
    val rows = SampleDB.dataSource.rows[OptRow](
      sql"select id, name as presentOpt, empty_value as nullOpt, empty_value as presentNull from test1"
    )
    assert(rows.head.presentOpt == Some("test1"))
    assert(rows.head.nullOpt == None)
    assert(rows.head.presentNull == null)
  }

  test("task_2_3_custom_jdbc_value_accessor_in_namedtuple") {
    case class MyId(value: Int)
    given JdbcValueAccessor[MyId] with
      def passIn(stmt: java.sql.PreparedStatement, index: Int, value: MyId): Unit = stmt.setInt(index, value.value)
      def passOut(rs: java.sql.ResultSet, index: Int): MyId = MyId(rs.getInt(index))
      def passOut(rs: java.sql.ResultSet, name: String): MyId = MyId(rs.getInt(name))

    val rows = SampleDB.dataSource.rows[(id: MyId, name: String)](
      sql"select id, name from test1"
    )
    assert(rows == List((id = MyId(1), name = "test1")))
  }

  test("task_2_3_empty_and_single_field_namedtuple") {
    val single = SampleDB.dataSource.rows[(only: String)](
      sql"select name as only from test1"
    )
    assert(single == List((only = "test1")))

    val empty = SampleDB.dataSource.rows[NamedTuple.Empty](
      sql"select id from test1"
    )
    assert(empty == List(NamedTuple.Empty))
  }

  test("task_2_3_empty_namedtuple_bean_builder") {
    case class EmptyCC()
    val empty: NamedTuple.Empty = BeanBuilder.build[NamedTuple.Empty](EmptyCC())
    assert(empty == NamedTuple.Empty)
    val cc = BeanBuilder.build[EmptyCC](NamedTuple.Empty)
    assert(cc == EmptyCC())
  }

  test("task_2_3_bean_builder_option_unapply_and_conflicting_sources") {
    case class Person(name: String, age: Int)
    val src: (name: String, age: Option[Int]) = (name = "Alice", age = Some(30))
    assert(BeanBuilder.build[Person](src) == Person("Alice", 30))

    assertDoesNotCompile("""
      case class A(name: String)
      case class B(name: String)
      val t: (name: String) = wsql.BeanBuilder.build[(name: String)](A("a"), B("b"))
    """)
  }

  test("task_2_3_namedtuple_field_without_jdbc_accessor_does_not_compile") {
    assertDoesNotCompile("""
      import wsql.{*, given}
      type BadRow = (createdAt: java.time.LocalDateTime)
      wsql_test.SampleDB.dataSource.rows[BadRow](sql"select created_at from test1")
    """)
  }
