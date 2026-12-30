package scala39_namedtuple

import org.scalatest.funsuite.AnyFunSuite
import wsql.{*, given}
import wsql_test.SampleDB
import scala.language.implicitConversions

object NamedTupleCoverageTest:
  type Row23 = (
      f01: Int, f02: Int, f03: Int, f04: Int, f05: Int,
      f06: Int, f07: Int, f08: Int, f09: Int, f10: Int,
      f11: Int, f12: Int, f13: Int, f14: Int, f15: Int,
      f16: Int, f17: Int, f18: Int, f19: Int, f20: Int,
      f21: Int, f22: Int, f23: Int
  )

class NamedTupleCoverageTest extends AnyFunSuite:
  import NamedTupleCoverageTest.*

  test("ResultSetMapper maps NamedTuple with more than 22 fields") {
    val rows = SampleDB.dataSource.rows[Row23](
      sql"""select
             1 as f01, 2 as f02, 3 as f03, 4 as f04, 5 as f05,
             6 as f06, 7 as f07, 8 as f08, 9 as f09, 10 as f10,
             11 as f11, 12 as f12, 13 as f13, 14 as f14, 15 as f15,
             16 as f16, 17 as f17, 18 as f18, 19 as f19, 20 as f20,
             21 as f21, 22 as f22, 23 as f23
           from test1"""
    )
    assert(rows.head.f01 == 1)
    assert(rows.head.f11 == 11)
    assert(rows.head.f23 == 23)
    assert(rows.head.asInstanceOf[Tuple].productArity == 23)
  }

  test("BeanBuilder converts a case class to a NamedTuple nested field") {
    case class AddressA(street: String, city: String)
    case class PersonA(name: String, address: AddressA)
    case class WrapperB(name: String, address: (street: String, city: String))

    val result = BeanBuilder.build[WrapperB](PersonA("Alice", AddressA("Main", "NY")))
    assert(result == WrapperB("Alice", (street = "Main", city = "NY")))
  }
