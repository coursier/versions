package coursier.version

import utest._

object PreviousTests extends TestSuite {

  def check(version: String, expectedPrevious: String): Unit = {
    val previousOpt = Previous.previousStableVersion(version)
    assert(previousOpt.contains(expectedPrevious))
  }
  def checkEmpty(version: String): Unit = {
    val previousOpt = Previous.previousStableVersion(version)
    assert(previousOpt.isEmpty)
  }

  val tests = Tests {
    test {
      check("0.1.2", "0.1.1")
    }
    test {
      check("1.1", "1.0")
    }
    test {
      check("1.1+3", "1.1")
    }
    test {
      check("1.1-RC2", "1.0")
    }

    test {
      check("1.007", "1.6")
    }
    test {
      check("1.0.2147483647", "1.0.2147483646")
    }
    test {
      check("1.0.2147483648", "1.0.2147483647")
    }
    test {
      check("1.0.20231231120000", "1.0.20231231119999")
    }
    test {
      check("1.0.20231231120000-RC1", "1.0.20231231119999")
    }
    test {
      check("1.0.20231231120000-RC1+3", "1.0.20231231119999")
    }
    test {
      check("1.0.20231231120000+3", "1.0.20231231120000")
    }
    test {
      check("1.0.100000000000000000000000000000", "1.0.99999999999999999999999999999")
    }

    test {
      checkEmpty("1.0.00000000000000000000")
    }
    test {
      checkEmpty("1.0-RC2")
    }
    test {
      checkEmpty("1.0-RC2+43")
    }
    test {
      checkEmpty("0.0.0+3-70919203-SNAPSHOT")
    }
    test("all-zero previous versions") {
      checkEmpty("0.0.1")
      checkEmpty("0.0.1-RC1")
      checkEmpty("0.1")
      checkEmpty("0.0.0+3")
      check("0.0.2", "0.0.1")
      check("0.1.1", "0.1.0")
      check("1.0.1", "1.0.0")
    }
    test("pre-release before build metadata") {
      checkEmpty("1.2.3.RC1+4")
      checkEmpty("1.2.3.SNAPSHOT+4")
      checkEmpty("1.2.3a1+4")
      check("1.2.3-RC1+4", "1.2.2")
    }
    test("release qualifiers before build metadata") {
      check("1.2.3.Final+4", "1.2.3.Final")
      check("1.2.3.GA+4-abcdef", "1.2.3.GA")
    }
    test("malformed versions") {
      checkEmpty("foo1+bar")
      checkEmpty("0.0.\u0660+1")
      checkEmpty("1.\u0662")
    }
  }

}
