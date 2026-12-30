package scala39_namedtuple

import org.scalatest.funsuite.AnyFunSuite
import wsql.{*, given}
import wsql_test.SampleDB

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
