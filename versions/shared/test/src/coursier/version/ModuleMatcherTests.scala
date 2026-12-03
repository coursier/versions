package coursier.version

import utest._

object ModuleMatcherTests extends TestSuite {

  def check(matcher: ModuleMatcher, organization: String, name: String): Unit =
    assert(matcher.matches(organization, name))
  def checkNot(matcher: ModuleMatcher, organization: String, name: String): Unit =
    assert(!matcher.matches(organization, name))

  val tests = Tests {
    test("all") {
      check(ModuleMatcher.all, "org.scala-lang", "scala-library")
      check(ModuleMatcher.all, "io.get-coursier", "versions_2.13")
    }

    test("exact") {
      val matcher = ModuleMatcher("io.get-coursier", "versions_2.13")
      check(matcher, "io.get-coursier", "versions_2.13")
      checkNot(matcher, "io.get-coursier", "versions_2.12")
      checkNot(matcher, "io.get-coursier.thing", "versions_2.13")
    }

    test("specialChars") {
      // '.' and '-' are quoted, not interpreted as regex constructs
      val matcher = ModuleMatcher("io.get-coursier", "versions_2.13")
      checkNot(matcher, "ioaget-coursier", "versions_2.13")
      checkNot(matcher, "io.get-coursier", "versions_2a13")
    }

    test("blob") {
      val matcher = ModuleMatcher("io.get-coursier*", "versions_*")
      check(matcher, "io.get-coursier", "versions_2.13")
      check(matcher, "io.get-coursier.scala-cli", "versions_native0.5_2.13")
      checkNot(matcher, "org.get-coursier", "versions_2.13")
      checkNot(matcher, "io.get-coursier", "coursier_2.13")
    }

    test("leadingBlob") {
      val matcher = ModuleMatcher("*", "*_2.13")
      check(matcher, "io.get-coursier", "versions_2.13")
      checkNot(matcher, "io.get-coursier", "versions_2.12")
    }

    test("attributes") {
      val matcher = ModuleMatcher("io.get-coursier", "versions_2.13", Map("scope" -> "*"))
      assert(matcher.matches("io.get-coursier", "versions_2.13", Map("scope" -> "test")))
      assert(!matcher.matches("io.get-coursier", "versions_2.13", Map.empty))
      assert(!matcher.matches("io.get-coursier", "versions_2.13", Map("other" -> "test")))
      // modules must have exactly the attributes the matcher has matchers for
      assert(
        !matcher.matches("io.get-coursier", "versions_2.13", Map("scope" -> "test", "other" -> "a"))
      )
      val matcher2 = ModuleMatcher("*", "*", Map("a" -> "*", "b" -> "x*"))
      assert(matcher2.matches("org", "name", Map("a" -> "", "b" -> "xy")))
      assert(!matcher2.matches("org", "name", Map("a" -> "", "c" -> "xy")))
      assert(!matcher2.matches("org", "name", Map("a" -> "", "b" -> "y")))
      assert(!matcher2.matches("org", "name", Map("a" -> "")))
      assert(!matcher2.matches("org", "name", Map("a" -> "", "b" -> "x", "c" -> "")))
    }

    test("manyBlobs") {
      // these used to trigger catastrophic regex backtracking (seconds to hours)
      val start = System.nanoTime()
      checkNot(ModuleMatcher("*" * 12 + "x", "*"), "a" * 24, "b")
      checkNot(ModuleMatcher("*a" * 20 + "*x", "*"), "a" * 200, "b")
      checkNot(ModuleMatcher("*", "*a" * 20 + "*x"), "org", "a" * 200)
      check(ModuleMatcher("*" * 12 + "x", "*"), "a" * 24 + "x", "b")
      check(ModuleMatcher("*a" * 20 + "*x", "*"), "a" * 200 + "x", "b")
      val durationMs = (System.nanoTime() - start) / 1000000L
      assert(durationMs < 5000L)
    }

    test("blobEdgeCases") {
      check(ModuleMatcher("", "**"), "", "")
      checkNot(ModuleMatcher("", "*"), "a", "")
      check(ModuleMatcher("a*b*c", "*"), "abc", "n")
      check(ModuleMatcher("a*b*c", "*"), "aXbYbZc", "n")
      checkNot(ModuleMatcher("a*b*c", "*"), "aXbYcZ", "n")
      check(ModuleMatcher("*ab", "*"), "aab", "n")
      check(ModuleMatcher("*aab", "*"), "aaab", "n")
      checkNot(ModuleMatcher("*ab*", "*"), "aa", "n")
      checkNot(ModuleMatcher("a", "*"), "aa", "n")
      // regex metacharacters are literal
      check(ModuleMatcher("a.b+[c]\\E(d)", "*"), "a.b+[c]\\E(d)", "n")
      checkNot(ModuleMatcher("a.b", "*"), "axb", "n")
    }

    test("newlines") {
      // `*` stands for any sequence of characters, line terminators included
      // (the former regex-based implementation used `.*` without DOTALL)
      check(ModuleMatcher.all, "org\nline2", "name")
      check(ModuleMatcher.all, "org", "na\r\nme")
      check(ModuleMatcher("org*", "*"), "org\n", "name")
      check(ModuleMatcher("a*b", "*"), "a\n\nb", "name")
      assert(ModuleMatcher("*", "*", Map("k" -> "*")).matches("org", "name", Map("k" -> "v\n")))
      checkNot(ModuleMatcher("org", "*"), "org\n", "name")
      checkNot(ModuleMatcher("a*b", "*"), "a\nc", "name")
    }

    test("allAndAttributes") {
      // A matcher only matches modules with exactly the attributes it has matchers for,
      // including ModuleMatcher.all (unlike ModuleMatchers.all, that matches anything)
      assert(!ModuleMatcher.all.matches("org", "name", Map("scalaVersion" -> "2.13")))
      assert(ModuleMatchers.all.matches("org", "name", Map("scalaVersion" -> "2.13")))
    }
  }
}
