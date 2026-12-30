package wsql_test

import org.scalatest.funsuite.AnyFunSuite
import wsql.{*, given}
import scala.language.implicitConversions
import java.sql.Timestamp

object JdbcOperationsCoverageTest:
  case class IdRow(id: Int) derives ResultSetMapper
  case class NameRow(name: String) derives ResultSetMapper
  case class ActiveRow(isActive: Boolean) derives ResultSetMapper
  case class NormalRow(normalInt: Int) derives ResultSetMapper
  case class KeyRow(id: Long, name: String) derives ResultSetMapper
  case class BatchRow(id: Int, name: String | Null, opt: Option[Int]) derives ResultSetMapper
  case class SimpleRow(id: Int, name: String) derives ResultSetMapper
  case class NullableFields(id: Int, name: String | Null, empty: BigDecimal | Null) derives ResultSetMapper

  final class Color(val id: Int, val name: String) extends DbEnum
  object Color:
    val Red = new Color(1, "red")
    val Blue = new Color(2, "blue")
    given JdbcValueAccessor[Color] =
      new DbEnumJdbcValueAccessor[Color](id => if id == 1 then Red else Blue)

  case class ColorRow(color: Color) derives ResultSetMapper

class JdbcOperationsCoverageTest extends AnyFunSuite:
  import JdbcOperationsCoverageTest.*
  import SampleDB.dataSource

  test("SQLWithArgs interpolation, concatenation and String conversion") {
    val a = sql"select id from test1 where id = ${1}"
    assert(a.sql == "select id from test1 where id = ?")
    assert(a.args.length == 1)
    assert(a.args(0).asInstanceOf[JdbcValue[Int]].value == 1)

    val b = sql" and name = ${"test1"}"
    val c = a + b
    val d = c + " order by id"
    assert(d.sql == "select id from test1 where id = ? and name = ? order by id")
    assert(d.args.length == 2)
    assert(dataSource.rows[Int](d) == List(1))

    val s: SQLWithArgs = "select id from test1"
    assert(dataSource.rows[Int](s) == List(1))
  }

  test("primitive ResultSetMapper givens and rs.getOption") {
    assert(dataSource.rows[Boolean](sql"select is_active from test1") == List(true))
    assert(dataSource.rows[Byte](sql"select tiny_int from test1") == List(1.toByte))
    assert(dataSource.rows[Short](sql"select small_int from test1") == List(500.toShort))
    assert(dataSource.rows[Int](sql"select id from test1") == List(1))
    assert(dataSource.rows[Long](sql"select big_int from test1") == List(4L))
    assert(dataSource.rows[Float](sql"select float_value from test1") == List(1.1f))
    assert(dataSource.rows[Double](sql"select double_value from test1") == List(2.2))
    assert(dataSource.rows[String | Null](sql"select name from test1") == List("test1"))
    assert(dataSource.rows[BigDecimal | Null](sql"select decimal_value from test1") == List(BigDecimal("3.30")))
    assert(dataSource.rows[java.math.BigDecimal | Null](sql"select decimal_value from test1") ==
      List(new java.math.BigDecimal("3.30")))
    assert(dataSource.rows[java.sql.Date | Null](sql"select birthday from test1") ==
      List(java.sql.Date.valueOf("2020-01-01")))
    assert(dataSource.rows[Timestamp | Null](sql"select created_at from test1") ==
      List(Timestamp.valueOf("2020-01-01 00:00:00")))
    assert(dataSource.rows[java.util.Date | Null](sql"select created_at from test1").head.nn.getTime ==
      Timestamp.valueOf("2020-01-01 00:00:00").getTime)

    val result = dataSource.withStatement { stmt =>
      val rs = stmt.executeQuery("select id, name, empty_value, empty_int from test1").nn
      assert(rs.next())
      assert(rs.getOption[Int](1) == Some(1))
      assert(rs.getOption[String](2) == Some("test1"))
      assert(rs.getOption[String](3) == None)
      assert(rs.getOption[Int](4) == None)
      true
    }
    assert(result)
  }

  test("resultset mappers handle Option/Null parameters and present null defaults") {
    val someId: Option[Int] = Some(1)
    val noneId: Option[Int] = None
    val nullName: String | Null = null
    assert(dataSource.rows[Int](sql"select id from test1 where id = ${someId}") == List(1))
    assert(dataSource.rows[Int](sql"select id from test1 where id = ${noneId}").isEmpty)
    assert(dataSource.rows[Int](sql"select id from test1 where name = ${nullName}").isEmpty)
    assert(dataSource.rows[Int](sql"select id from test1 where name is null or name = name").nonEmpty)

    case class Defaulted(
        id: Int,
        emptyInt: Int = 42,
        emptyStr: String = "fallback",
        emptyStr2: String | Null = "fallback"
    ) derives ResultSetMapper

    val rows = dataSource.rows[Defaulted](
      sql"select id, empty_int as emptyInt, empty_value as emptyStr, empty_value as emptyStr2 from test1"
    )
    assert(rows == List(Defaulted(1, 42, "fallback", "fallback")))

    @UseColumnMapper(classOf[Camel2UnderscoreMapper])
    case class Mapped(isActive: Boolean, normalInt: Int) derives ResultSetMapper
    assert(dataSource.rows[Mapped](sql"select is_active, normal_int from test1") == List(Mapped(true, 100000)))

    val nullable = dataSource.rows[NullableFields](
      sql"select id, name, cast(null as decimal(10,2)) as empty from test1"
    )
    assert(nullable == List(NullableFields(1, "test1", null)))
  }

  test("Row typed accessors, case-insensitive lookups and temporal values") {
    val row = dataSource.rows[Row](
      sql"""select id, name, empty_value, is_active, tiny_int, small_int, normal_int, big_int,
                   float_value, double_value, decimal_value, blob_value,
                   birthday, created_at, cast('12:34:56' as time) as time_col,
                   cast(null as date) as null_date,
                   cast(null as time) as null_time,
                   cast(null as timestamp) as null_ts
            from test1"""
    ).head

    assert(row.get[Int]("ID") == 1)
    assert(row.get[String]("Name") == "test1")
    assert(row.get[Boolean]("is_active"))
    assert(row.get[Byte]("tiny_int") == 1)
    assert(row.get[Short]("small_int") == 500)
    assert(row.get[Int]("normal_int") == 100000)
    assert(row.get[Long]("big_int") == 4L)
    assert(row.get[Float]("float_value") == 1.1f)
    assert(row.get[Double]("double_value") == 2.2)
    assert(row.get[BigDecimal]("decimal_value") == BigDecimal("3.30"))
    assert(row.getScalaBigDecimal("decimal_value") == BigDecimal("3.30"))
    assert(row.get[java.math.BigDecimal]("decimal_value") == new java.math.BigDecimal("3.30"))
    assert(row.get[java.sql.Date]("birthday") == java.sql.Date.valueOf("2020-01-01"))
    assert(row.get[java.sql.Timestamp]("created_at") == Timestamp.valueOf("2020-01-01 00:00:00"))
    assert(row.get[java.util.Date]("created_at").getTime == Timestamp.valueOf("2020-01-01 00:00:00").getTime)
    assert(row.getTime("time_col") == java.sql.Time.valueOf("12:34:56"))
    assert(row.get[Array[Byte]]("blob_value").toList == "test".getBytes.nn.toList)
    assert(row.get[String | Null]("empty_value") == null)
    assert(row.get[Option[String]]("empty_value") == None)
    assert(row.get[java.sql.Date | Null]("null_date") == null)
    assert(row.getTime("null_time") == null)
    assert(row.get[java.sql.Timestamp | Null]("null_ts") == null)
    assert(row.getObject("id").nn.toString == "1")
  }

  test("dataSource and connection lifecycle operations, queryInt, row and eachRow") {
    var capturedStmt: Option[java.sql.Statement] = None
    val answer = dataSource.withStatement { stmt =>
      capturedStmt = Some(stmt)
      val rs = stmt.executeQuery("select 1").nn
      assert(rs.next())
      rs.getInt(1)
    }
    assert(answer == 1)
    assert(capturedStmt.exists(_.isClosed))

    var capturedConn: Option[java.sql.Connection] = None
    val value = dataSource.withConnection { conn =>
      capturedConn = Some(conn)
      conn.withStatement { stmt =>
        val rs = stmt.executeQuery("select 2").nn
        assert(rs.next())
        rs.getInt(1)
      }
    }
    assert(value == 2)
    assert(capturedConn.exists(_.isClosed))

    assert(dataSource.queryInt(sql"select count(*) from test1") == 1)
    assert(dataSource.queryInt(sql"select count(*) from test1 where id = ${-1}") == 0)
    assert(intercept[IllegalArgumentException] {
      dataSource.queryInt(sql"select id from test1 where id = ${-1}")
    }.getMessage.contains("query return no rows"))

    assert(dataSource.row[SimpleRow](sql"select id, name from test1 where id = ${-1}") == None)
    assert(dataSource.row[SimpleRow](sql"select id, name from test1") == Some(SimpleRow(1, "test1")))
    assert(dataSource.row[SimpleRow](sql"select id, name from test1 union all select id, name from test1") ==
      Some(SimpleRow(1, "test1")))

    var seen = List.empty[SimpleRow]
    dataSource.eachRow[SimpleRow](sql"select id, name from test1 union all select id, name from test1") { row =>
      seen = seen :+ row
    }
    assert(seen == List(SimpleRow(1, "test1"), SimpleRow(1, "test1")))
  }

  test("withTransaction commits and rolls back") {
    dataSource.executeUpdate(sql"drop table if exists cov_tx_commit")
    dataSource.executeUpdate(sql"create table cov_tx_commit(id int)")
    dataSource.executeUpdate(sql"drop table if exists cov_tx_rollback")
    dataSource.executeUpdate(sql"create table cov_tx_rollback(id int)")
    try
      val inserted = dataSource.withTransaction { conn =>
        conn.executeUpdate(sql"insert into cov_tx_commit values(${1})")
      }
      assert(inserted == 1)
      assert(dataSource.rows[Int](sql"select id from cov_tx_commit") == List(1))

      val ex = intercept[RuntimeException] {
        dataSource.withTransaction { conn =>
          conn.executeUpdate(sql"insert into cov_tx_rollback values(${2})")
          throw new RuntimeException("rollback-me")
        }
      }
      assert(ex.getMessage == "rollback-me")
      assert(dataSource.rows[Int](sql"select id from cov_tx_rollback") == Nil)
    finally
      dataSource.executeUpdate(sql"drop table if exists cov_tx_commit")
      dataSource.executeUpdate(sql"drop table if exists cov_tx_rollback")
  }

  test("joinRows2/3/4 and joinRow2/3/4") {
    assert(dataSource.joinRows2[IdRow, NameRow](sql"select id, name from test1") ==
      List((IdRow(1), NameRow("test1"))))
    assert(dataSource.joinRows3[IdRow, NameRow, ActiveRow](sql"select id, name, is_active as isActive from test1") ==
      List((IdRow(1), NameRow("test1"), ActiveRow(true))))
    assert(dataSource.joinRows4[IdRow, NameRow, ActiveRow, NormalRow](
      sql"select id, name, is_active as isActive, normal_int as normalInt from test1") ==
      List((IdRow(1), NameRow("test1"), ActiveRow(true), NormalRow(100000))))

    assert(dataSource.joinRow2[IdRow, NameRow](sql"select id, name from test1") ==
      Some((IdRow(1), NameRow("test1"))))
    assert(dataSource.joinRow3[IdRow, NameRow, ActiveRow](sql"select id, name, is_active as isActive from test1") ==
      Some((IdRow(1), NameRow("test1"), ActiveRow(true))))
    assert(dataSource.joinRow4[IdRow, NameRow, ActiveRow, NormalRow](
      sql"select id, name, is_active as isActive, normal_int as normalInt from test1") ==
      Some((IdRow(1), NameRow("test1"), ActiveRow(true), NormalRow(100000))))

    assert(dataSource.joinRows2[IdRow, NameRow](sql"select id, name from test1 where id = ${-1}") == Nil)
    assert(dataSource.joinRow2[IdRow, NameRow](sql"select id, name from test1 where id = ${-1}") == None)
  }

  test("executeUpdateWithGenerateKey and generateKey") {
    dataSource.executeUpdate(sql"drop table if exists cov_keys")
    dataSource.executeUpdate(sql"create table cov_keys(id bigint auto_increment primary key, name varchar(20))")
    try
      assert(dataSource.executeUpdate(sql"insert into cov_keys(name) values(${"a"})") == 1)
      val key = dataSource.generateKey[Long](sql"insert into cov_keys(name) values(${"b"})")
      assert(key > 0)

      var callbackKey: Option[Long] = None
      val count = dataSource.executeUpdateWithGenerateKey(sql"insert into cov_keys(name) values(${"c"})") { rs =>
        if rs.next() then callbackKey = Some(rs.getLong(1))
      }
      assert(count == 1)
      assert(callbackKey.exists(_ > key))
      assert(dataSource.rows[KeyRow](sql"select id, name from cov_keys order by id").map(_.name) == List("a", "b", "c"))
    finally
      dataSource.executeUpdate(sql"drop table if exists cov_keys")
  }

  test("batch explicit commit, flush threshold and null values") {
    dataSource.executeUpdate(sql"drop table if exists cov_batch")
    dataSource.executeUpdate(sql"create table cov_batch(id int, name varchar(20), opt int)")
    val batch = SampleDB.conn.createBatch[BatchRow] { row =>
      sql"insert into cov_batch values(${row.id}, ${row.name}, ${row.opt})"
    }
    try
      batch.autoCommitCount = 2
      batch.addBatch(BatchRow(1, "a", Some(10)))
      batch.addBatch(BatchRow(2, null, None))
      batch.addBatch(BatchRow(3, "c", Some(30)))
      batch.commit()

      val rows = dataSource.rows[BatchRow](sql"select id, name, opt from cov_batch order by id")
      assert(rows == List(
        BatchRow(1, "a", Some(10)),
        BatchRow(2, null, None),
        BatchRow(3, "c", Some(30))
      ))
    finally
      batch.close()
      dataSource.executeUpdate(sql"drop table if exists cov_batch")
  }

  test("dataSource createBatch and createMysqlBatch own connection lifecycle") {
    dataSource.executeUpdate(sql"drop table if exists cov_ds_batch")
    dataSource.executeUpdate(sql"create table cov_ds_batch(id int, name varchar(20), opt int)")
    try
      val batch = dataSource.createBatch[BatchRow] { row =>
        sql"insert into cov_ds_batch values(${row.id}, ${row.name}, ${row.opt})"
      }
      try
        batch.addBatch(BatchRow(1, "a", Some(10)))
        batch.addBatch(BatchRow(2, null, None))
        batch.close()
      finally
        // close() is idempotent for an already closed batch in this test path
        try batch.close() catch case _: Throwable => ()

      assert(dataSource.rows[BatchRow](sql"select id, name, opt from cov_ds_batch order by id") ==
        List(BatchRow(1, "a", Some(10)), BatchRow(2, null, None)))

      val mysqlBatch = dataSource.createMysqlBatch[BatchRow] { row =>
        SQLWithArgs("insert into cov_ds_batch set id = ?, name = ?, opt = ?", Seq(row.id, row.name, row.opt))
      }
      try
        mysqlBatch.addBatch(BatchRow(3, "c", Some(30)))
        mysqlBatch.close()
      finally
        try mysqlBatch.close() catch case _: Throwable => ()

      assert(dataSource.rows[BatchRow](sql"select id, name, opt from cov_ds_batch order by id") ==
        List(BatchRow(1, "a", Some(10)), BatchRow(2, null, None), BatchRow(3, "c", Some(30))))
    finally
      dataSource.executeUpdate(sql"drop table if exists cov_ds_batch")
  }

  test("DbEnum equality, toString and JdbcValueAccessor mapping") {
    val red = Color.Red
    val red2 = new Color(1, "red2")
    assert(red == red)
    assert(red == red2)
    assert(red != Color.Blue)
    assert(red != null)
    assert(red.hashCode == 1)
    assert(red.toString == "1:red")
    assert(!red.equals("1"))
    assert(dataSource.rows[ColorRow](sql"select id as color from test1") == List(ColorRow(red)))
    assert(dataSource.rows[ColorRow](sql"select id as color from test1 where id = ${red}") == List(ColorRow(red)))
    assert(dataSource.rows[ColorRow](sql"select id as color from test1 where id = ${Color.Blue}").isEmpty)
  }
