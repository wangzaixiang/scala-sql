package scala39_namedtuple

import org.scalatest.funsuite.AnyFunSuite

class Phase1UpgradeTest extends AnyFunSuite:

  test("task_1_1_scala_390_lts_version") {
    assert(scala.util.Properties.versionNumberString.startsWith("3.9.0"))
  }
