package scala39_namedtuple

import org.scalatest.funsuite.AnyFunSuite
import scala.compiletime.constValueTuple

class Phase1UpgradeTest extends AnyFunSuite:

  test("task_1_1_scala_390_lts_version") {
    assert(scala.util.Properties.versionNumberString.startsWith("3.9.0"))
  }

  test("task_1_3_scala_390_namedtuple_stdlib") {
    type UserRow = (id: Int, name: String | Null)
    val row: UserRow = (id = 1, name = "alice")
    val mirror = summon[scala.deriving.Mirror.ProductOf[UserRow]]
    val rebuilt = mirror.fromProduct((2, null))

    assert(row.id == 1 && row.name == "alice")
    assert(rebuilt.id == 2 && rebuilt.name == null)
    assert(constValueTuple[scala.NamedTuple.Names[UserRow]] == ("id", "name"))
  }
