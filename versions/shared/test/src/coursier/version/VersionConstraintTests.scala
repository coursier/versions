package coursier.version

import utest._

object VersionConstraintTests extends TestSuite {

  val tests = Tests {
    test("parse") {
      test("empty") {
        val c0 = VersionParse.versionConstraint("")
        assert(c0 == VersionConstraint.empty)
      }
      test("basicVersion") {
        val c0 = VersionParse.versionConstraint("1.2")
        assert(c0 == VersionConstraint.fromPreferred("1.2", Version("1.2")))
      }
      test("basicVersionInterval") {
        val c0 = VersionParse.versionConstraint("(,1.2]")
        assert(c0 == VersionConstraint.fromInterval("(,1.2]", VersionInterval(None, Some(Version("1.2")), false, true)))
      }
      test("latestSubRevision") {
        val c0 = VersionParse.versionConstraint("1.2.3-+")
        assert(c0 == VersionConstraint.fromInterval("1.2.3-+", VersionInterval(Some(Version("1.2.3")), Some(Version("1.2.3-max")), true, true)))
      }
      test("latestSubRevisionWithLiteral") {
        val c0 = VersionParse.versionConstraint("1.2.3-rc-+")
        assert(c0 == VersionConstraint.fromInterval("1.2.3-rc-+", VersionInterval(Some(Version("1.2.3-rc")), Some(Version("1.2.3-rc-max")), true, true)))
      }
      test("latestSubRevisionWithZero") {
        val c0 = VersionParse.versionConstraint("1.0.+")
        assert(c0 == VersionConstraint.fromInterval("1.0.+", VersionInterval(Some(Version("1.0")), Some(Version("1.0.max")), true, true)))
      }
      test("latestSubRevisionWithUnderscore") {
        val c0 = VersionParse.versionConstraint("1.2_+")
        assert(c0 == VersionConstraint.fromInterval("1.2_+", VersionInterval(Some(Version("1.2")), Some(Version("1.2_max")), true, true)))
        assert(c0.interval.contains(Version("1.2")))
        assert(c0.interval.contains(Version("1.2_1")))
        assert(c0.interval.contains(Version("1.2_10_3")))
        assert(!c0.interval.contains(Version("1.3")))
        assert(!c0.interval.contains(Version("1.1_9")))
      }
      test("latestSubRevisionContains") {
        for (s <- Seq("1.2+", "1.2.+", "1.2-+", "1.2_+")) {
          val itv = VersionParse.ivyLatestSubRevisionInterval(s).getOrElse(sys.error(s"no interval for $s"))
          assert(itv.contains(Version("1.2.1")))
          assert(itv.contains(Version("1.2-1")))
          assert(itv.contains(Version("1.2_1")))
          assert(!itv.contains(Version("1.3")))
        }
      }
      test("latestSubRevisionDoubleSeparator") {
        // no sensible interval for these, they're not sub-revision selectors
        for (s <- Seq("1._+", "1.2_.+", "1.2__+", "1.2-_+", "_+"))
          assert(VersionParse.ivyLatestSubRevisionInterval(s).isEmpty)
      }
    }

    test("empty") {
      val c0 = VersionConstraint("")
      assert(c0 == VersionConstraint.empty)
      assert(c0.preferred.isEmpty)
      assert(!c0.interval.contains(Version("0")))
      assert(!c0.interval.contains(Version("1")))
      // not even versions below the empty version
      for (v <- Seq("0-SNAPSHOT", "0-alpha", "0.0.0-RC1", "alpha", "min"))
        assert(!c0.interval.contains(Version(v)))
    }

    test("merge with empty") {
      // the empty constraint contains no version, so merging it with others gives nothing, even
      // if their versions are below the empty version
      for (other <- Seq("0-SNAPSHOT", "1.0", "(,2.0)", "(,)", "[0-alpha,0-beta]", "latest.release")) {
        assert(VersionConstraint.merge(VersionConstraint.empty, VersionConstraint(other)).isEmpty)
        assert(VersionConstraint.merge(VersionConstraint(other), VersionConstraint.empty).isEmpty)
      }
      // merging it alone or with itself is unchanged
      assert(VersionConstraint.merge(VersionConstraint.empty) == Some(VersionConstraint.empty))
      assert(VersionConstraint.merge(VersionConstraint.empty, VersionConstraint("")) == Some(VersionConstraint.empty))
    }

    test("interval") {
      test("checkZero") {
        val v103 = Version("1.0.3")
        val v107 = Version("1.0.7")
        val v112 = Version("1.1.2")
        val c0 = VersionInterval(Some(Version("1.0")), Some(Version("1.0.max")), true, true)
        assert(c0.contains(v103))
        assert(c0.contains(v107))
        assert(!c0.contains(v112))
      }
      test("subRevision") {
        val v = Version("1.2.3-rc")
        val c0 = VersionInterval(Some(v),  Some(Version("1.2.3-rc-max")), true, true)
        assert(c0.contains(v))
        assert(c0.contains(Version("1.2.3-rc-500")))
        assert(!c0.contains(Version("1.2.3-final")))
      }
    }

    test("repr") {
      test("empty") {
        val s0 = VersionConstraint.empty.generateString
        assert(s0 == "")
      }
      test("preferred") {
        val s0 = VersionConstraint.fromPreferred("2.1", Version("2.1")).generateString
        assert(s0 == "2.1")
      }
      test("interval") {
        val s0 = VersionConstraint.fromInterval("(,2.1]", VersionInterval(None, Some(Version("2.1")), false, true)).generateString
        assert(s0 == "(,2.1]")
      }
    }

    test("merge") {
      test("invalid intervals are not healed") {
        // invalid on their own...
        for (s <- Seq("[,]", "[,2.0]", "[1.0,]"))
          assert(VersionConstraint.merge(VersionConstraint(s)).isEmpty)
        // ... and still invalid once merged with other constraints
        val cases = Seq(
          "[,]"    -> "1.0",
          "[,2.0]" -> "[1.0,3.0]",
          "[1.0,]" -> "[0.5,2.0]",
          "[,2.0]" -> "(,3.0]",
          "[1.0,]" -> "[0.5,)"
        )
        for ((invalid, other) <- cases) {
          assert(VersionConstraint.merge(VersionConstraint(invalid), VersionConstraint(other)).isEmpty)
          assert(VersionConstraint.merge(VersionConstraint(other), VersionConstraint(invalid)).isEmpty)
        }
      }

      test {
        val s0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,3.2]"),
          VersionParse.versionConstraint("[3.0,4.0)")).get.generateString
        assert(s0 == "[3.0,3.2]")
      }

      test {
        val c0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,2.0)"),
          VersionParse.versionConstraint("[3.0,4.0)"))
        assert(c0.isEmpty)
      }

      test {
        val c0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,2.0)"),
          VersionParse.versionConstraint("[3.0,4.0)"),
          VersionParse.versionConstraint("2.8"))
        assert(c0.isEmpty)
      }

      test {
        val c0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,3.2)"),
          VersionParse.versionConstraint("[3.0,4.0)"),
          VersionParse.versionConstraint("2.8")).get.generateString
        assert(c0 == "[3.0,3.2)")
      }

      test {
        val c0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,3.2)"),
          VersionParse.versionConstraint("[3.0,4.0)"),
          VersionParse.versionConstraint("3.0")).get.generateString
        assert(c0 == "[3.0,3.2)&3.0")
      }

      test {
        val c0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,3.2)"),
          VersionParse.versionConstraint("[3.0,4.0)"),
          VersionParse.versionConstraint("3.1")).get.generateString
        assert(c0 == "[3.0,3.2)&3.1")
      }

      test {
        val c0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,3.2)"),
          VersionParse.versionConstraint("[3.0,4.0)"),
          VersionParse.versionConstraint("3.2"))
        assert(c0.isEmpty)
      }

      test {
        val c0 = VersionConstraint.merge(
          VersionParse.versionConstraint("[1.0,3.2)"),
          VersionParse.versionConstraint("[3.0,4.0)"),
          VersionParse.versionConstraint("4.0"))
        assert(c0.isEmpty)
      }

      test("emptyVersionLowerBound") {
        // both render as (,1.0], but parsing that gives the latter
        val withEmpty = VersionConstraint.from(VersionInterval(Some(Version("")), Some(Version("1.0")), false, true), None, None)
        val withNone = VersionConstraint.from(VersionInterval(None, Some(Version("1.0")), false, true), None, None)
        val expected = Some(VersionInterval(None, Some(Version("1.0")), false, true))
        assert(VersionConstraint.merge(withEmpty, withNone).map(_.interval) == expected)
        assert(VersionConstraint.merge(withNone, withEmpty).map(_.interval) == expected)
      }

      test("sameStringDifferentInterval") {
        // built by hand, these don't go through the normalization of from, and only share
        // their string representation
        val below = Version("alpha")
        assert(below.compareSemantic(Version.zero) < 0)
        val bounded = VersionConstraint.Eager("(alpha,)", VersionInterval(Some(below), Some(Version.zero), false, false), None, None)
        val unbounded = VersionConstraint.from(VersionInterval(Some(below), None, false, false), None, None)
        assert(bounded == unbounded)
        val expected = Some(VersionInterval(Some(below), Some(Version.zero), false, false))
        assert(VersionConstraint.merge(bounded, unbounded).map(_.interval) == expected)
        assert(VersionConstraint.merge(unbounded, bounded).map(_.interval) == expected)
      }
    }

    test("from") {
      test("emptyVersionLowerBound") {
        val c0 = VersionConstraint.from(VersionInterval(Some(Version("")), Some(Version("1.0")), true, true), None, None)
        val c1 = VersionConstraint.from(VersionInterval(None, Some(Version("1.0")), false, true), None, None)
        assert(c0.asString == "(,1.0]")
        assert(c0 == c1)
        assert(c0.interval == c1.interval)
        assert(c0.interval == VersionParse.versionConstraint(c0.asString).interval)
      }
      test("emptyVersionLowerBoundWithPreferred") {
        val c0 = VersionConstraint.from(VersionInterval(Some(Version("")), Some(Version("2.0")), false, false), Some(Version("1.0")), None)
        assert(c0.asString == "(,2.0)&1.0")
        assert(c0.interval == VersionInterval(None, Some(Version("2.0")), false, false))
      }
      test("emptyVersionBounds") {
        val c0 = VersionConstraint.from(VersionInterval(Some(Version("")), Some(Version("")), false, false), None, None)
        assert(c0 == VersionConstraint.empty)
        assert(c0.interval == VersionInterval.empty)
      }
      test("empty") {
        val c0 = VersionConstraint.from(VersionInterval.empty, None, None)
        assert(c0 == VersionConstraint.empty)
        assert(c0.interval == VersionInterval.empty)
      }
    }

    test("isValid") {
      def constraint(interval: String, preferred: String) =
        VersionConstraint.from(
          VersionParse.versionInterval(interval).getOrElse(sys.error(s"Invalid interval $interval")),
          Some(Version(preferred)),
          None
        )
      test("preferredInInterval") {
        assert(constraint("[2.0,3.0]", "2.0").isValid)
        assert(constraint("[2.0,3.0]", "2.5").isValid)
        assert(constraint("[2.0,3.0]", "3.0").isValid)
        assert(constraint("[2.0,)", "4.0").isValid)
      }
      test("preferredAboveUpperBound") {
        assert(!constraint("[2.0,3.0]", "3.1").isValid)
        assert(!constraint("[2.0,3.0)", "3.0").isValid)
        assert(!constraint("(,3.0)", "3.0").isValid)
      }
      test("preferredBelowLowerBound") {
        // the lower bound takes precedence over the preferred version, no conflict
        assert(constraint("[2.0,3.0]", "1.0").isValid)
        assert(constraint("(2.0,3.0]", "2.0").isValid)
        assert(constraint("[2.0,)", "1.0").isValid)
      }
      test("invalidInterval") {
        assert(!VersionConstraint.from(VersionInterval(Some(Version("3.0")), Some(Version("2.0")), true, true), Some(Version("2.5")), None).isValid)
      }
    }

    test("compare") {
      test("sharedLowerBound") {
        val a = VersionConstraint("[1.0,2.0)")
        val b = VersionConstraint("[1.0,3.0)")
        assert(a.compare(b) < 0)
        assert(b.compare(a) > 0)
        assert(scala.collection.immutable.TreeSet(a, b).size == 2)
      }
      test("upperBound") {
        val sorted = Seq("[1.0,)", "[1.0,2.0]", "(1.0,3.0)", "[1.0,2.0)")
          .map(VersionConstraint(_))
          .sorted
          .map(_.asString)
        assert(sorted == Seq("[1.0,2.0)", "[1.0,2.0]", "(1.0,3.0)", "[1.0,)"))
      }
      test("noLowerBound") {
        val a = VersionConstraint("(,1.0)")
        val b = VersionConstraint("(,2.0)")
        assert(a.compare(b) < 0)
        assert(scala.collection.immutable.TreeMap(a -> 1, b -> 2).size == 2)
      }
      test("latest") {
        val sorted = Seq("latest.integration", "latest.stable", "latest.release", "")
          .map(VersionConstraint(_))
          .sorted
          .map(_.asString)
        assert(sorted == Seq("", "latest.stable", "latest.release", "latest.integration"))
        assert(VersionConstraint("RELEASE").compare(VersionConstraint("latest.release")) != 0)
      }
      test("preferredFirst") {
        // the preferred version, or lower bound, still comes first
        assert(VersionConstraint("[1.0,3.0)").compare(VersionConstraint("[2.0,2.5)")) < 0)
        assert(VersionConstraint("2.0").compare(VersionConstraint("[1.0,3.0)")) > 0)
        assert(VersionConstraint("1.0").compare(VersionConstraint("1.0.0")) != 0)
      }
      test("equal") {
        assert(VersionConstraint("[1.0,2.0)").compare(VersionConstraint("[1.0,2.0)")) == 0)
        val merged = VersionConstraint.merge(VersionConstraint("[1.0,3.0)"), VersionConstraint("[0.5,2.0)")).get
        assert(merged.compare(VersionConstraint(merged.asString)) == 0)
      }
    }

    test("relaxedMerge") {
      test {
        val s0 = VersionConstraint.relaxedMerge(
          VersionParse.versionConstraint("[1.0,2.0)"),
          VersionParse.versionConstraint("[3.0,4.0)")).generateString
        assert(s0 == "[3.0,4.0)")
      }

      test {
        val s0 = VersionConstraint.relaxedMerge(
          VersionParse.versionConstraint("[1.0,2.0)"),
          VersionParse.versionConstraint("[3.0,4.0)"),
          VersionParse.versionConstraint("2.8")).generateString
        assert(s0 == "[3.0,4.0)")
      }

      test("latestInAsString") {
        val res = VersionConstraint.relaxedMerge(
          VersionConstraint("latest.release"),
          VersionConstraint("[1.0,2.0)"),
          VersionConstraint("[3.0,4.0)")
        )
        assert(res.latest == Some(Latest.Release))
        assert(res.generateString == "[3.0,4.0)&latest.release")
        assert(res.asString == res.generateString)
        assert(res != VersionConstraint("[3.0,4.0)"))
      }

      test("orderIndependent") {
        val constraints = Seq(
          VersionConstraint("(,1.0)"),
          VersionConstraint("(,3.0)"),
          VersionConstraint("[2.0,4.0)")
        )
        val results = constraints.permutations
          .map(l => VersionConstraint.relaxedMerge(l: _*).asString)
          .toSet
        assert(results == Set("[2.0,3.0)"))

        val constraints0 = Seq(
          VersionConstraint("latest.release"),
          VersionConstraint("[2.0,1.0]"),
          VersionConstraint("[1.0,2.0)"),
          VersionConstraint("[3.0,4.0)"),
          VersionConstraint("1.5")
        )
        val results0 = constraints0.permutations
          .map(l => VersionConstraint.relaxedMerge(l: _*).asString)
          .toSet
        assert(results0 == Set("[3.0,4.0)&latest.release"))
      }

      test("invalidConstraintsIgnored") {
        val res = VersionConstraint.relaxedMerge(
          VersionConstraint("[2.0,1.0]"),
          VersionConstraint("[1.0,2.0]")
        )
        assert(res.asString == "[1.0,2.0]")
        assert(res.isValid)

        val res0 = VersionConstraint.relaxedMerge(
          VersionConstraint("[1.0,2.0]"),
          VersionConstraint("[2.0,1.0]")
        )
        assert(res0.asString == "[1.0,2.0]")
      }

      test("onlyInvalidConstraints") {
        // nothing valid to pick from: keep giving the highest constraint
        val res = VersionConstraint.relaxedMerge(
          VersionConstraint("[2.0,1.0]"),
          VersionConstraint("[4.0,3.0]")
        )
        assert(res.asString == "[4.0,3.0]")
      }
    }
  }

}
