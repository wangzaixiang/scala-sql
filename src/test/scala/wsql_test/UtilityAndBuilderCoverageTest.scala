package wsql_test

import org.scalatest.funsuite.AnyFunSuite
import wsql.{*, given}
import scala.language.implicitConversions

class UtilityAndBuilderCoverageTest extends AnyFunSuite:
  import SampleDB.dataSource

  test("Camel2UnderscoreMapper and IdentityMapping") {
    val camel = new Camel2UnderscoreMapper
    assert(camel.columnName("id") == "id")
    assert(camel.columnName("userName") == "user_name")
    assert(camel.columnName("isActive") == "is_active")
    assert(camel.columnName("normalInt") == "normal_int")
    assert(camel.columnName("updatedAt") == "updated_at")

    val identity = new IdentityMapping
    assert(identity.columnName("id") == "id")
    assert(identity.columnName("userName") == "userName")
  }

  test("MySqlBitSet bit operations and byte representation") {
    val bits = mysql.MySqlBitSet(0b1011L)
    assert(bits.isSet(0))
    assert(bits.isSet(1))
    assert(!bits.isSet(2))
    assert(bits.isSet(3))
    assert(!bits.isSet(4))
    assert(bits.toString == "b'1011'")
    assertThrows[AssertionError] { bits.isSet(64) }
    assertThrows[AssertionError] { bits.isSet(-1) }

    assert(mysql.MySqlBitSet.jdbcValueAccessor.toByteArray(0x0102L).toList == List(0, 0, 0, 0, 0, 0, 1, 2))
    assert(mysql.MySqlBitSet.jdbcValueAccessor.fromByteArray(Array[Byte](1, 2)) == 0x0102L)
  }

  test("BeanBuilder wraps and unwraps Option values") {
    case class SourceInt(name: String, age: Int)
    case class TargetOption(name: String, age: Option[Int])
    case class SourceOption(name: String, age: Option[Int])
    case class TargetInt(name: String, age: Int)

    assert(BeanBuilder.build[TargetOption](SourceInt("Alice", 30)) == TargetOption("Alice", Some(30)))
    assert(BeanBuilder.build[TargetInt](SourceOption("Bob", Some(40))) == TargetInt("Bob", 40))
  }

  test("BeanBuilder converts collection element and container types") {
    import BeanBuilder.CollectionConverters.given
    given Conversion[String, Int] with
      def apply(x: String): Int = Integer.parseInt(x)

    case class Source(name: String, values: Seq[String])
    case class Target(name: String, values: List[Int])

    assert(BeanBuilder.build[Target](Source("a", Seq("1", "2", "3"))) ==
      Target("a", List(1, 2, 3)))
  }

  test("BeanBuilder additions support tuple syntax and provide missing fields") {
    case class Source(name: String)
    case class Target(name: String, age: Int, status: String = "inactive")

    assert(BeanBuilder.build[Target](Source("Alice"))(("age", 35)) ==
      Target("Alice", 35, "inactive"))
    assert(BeanBuilder.build[Target](Source("Alice"))("age" -> 35, "status" -> "active") ==
      Target("Alice", 35, "active"))
  }

  test("BeanBuilder rejects missing required fields at compile time") {
    assertDoesNotCompile("""
      case class MissingSource(name: String)
      case class MissingTarget(name: String, age: Int)
      _root_.wsql.BeanBuilder.build[MissingTarget](MissingSource("Alice"))
    """)
  }
