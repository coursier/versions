package coursier.version

import utest._

object VersionIntervalTests extends TestSuite {

  val tests = TestSuite{
    test("invalid") {
      test("basic") {
        assert(VersionInterval.zero.isValid)

        val itv1 = VersionInterval(None, None, true, true)
        val itv2 = VersionInterval(None, None, false, true)
        val itv3 = VersionInterval(None, None, true, false)

        assert(!itv1.isValid)
        assert(!itv2.isValid)
        assert(!itv3.isValid)
      }
      test("halfBounded") {
        val itv1 = VersionInterval(Some(Version("1.2")), None, true, true)
        val itv2 = VersionInterval(Some(Version("1.2")), None, false, true)
        val itv3 = VersionInterval(None, Some(Version("1.2")), true, true)
        val itv4 = VersionInterval(None, Some(Version("1.2")), true, false)

        assert(!itv1.isValid)
        assert(!itv2.isValid)
        assert(!itv3.isValid)
        assert(!itv4.isValid)
      }
      test("order") {
        val itv1 = VersionInterval(Some(Version("2")), Some(Version("1")), true, true)
        val itv2 = VersionInterval(Some(Version("2")), Some(Version("1")), false, true)
        val itv3 = VersionInterval(Some(Version("2")), Some(Version("1")), true, false)
        val itv4 = VersionInterval(Some(Version("2")), Some(Version("1")), false, false)

        assert(!itv1.isValid)
        assert(!itv2.isValid)
        assert(!itv3.isValid)
        assert(!itv4.isValid)
      }
      test("bound") {
        val itv1 = VersionInterval(Some(Version("2")), Some(Version("2")), false, true)
        val itv2 = VersionInterval(Some(Version("2")), Some(Version("2")), true, false)
        val itv3 = VersionInterval(Some(Version("2")), Some(Version("2")), false, false)

        assert(!itv1.isValid)
        assert(!itv2.isValid)
        assert(!itv3.isValid)

        val itv4 = VersionInterval(Some(Version("2")), Some(Version("2")), true, true)
        assert(itv4.isValid)
      }
    }

    test("merge") {
      test("basic") {
        val itv0m = VersionInterval.zero.merge(VersionInterval.zero)
        assert(itv0m == Some(VersionInterval.zero))

        val itv1 = VersionInterval(Some(Version("1")), Some(Version("2")), false, true)
        val itv1m = itv1.merge(VersionInterval.zero)
        val itv1m0 = VersionInterval.zero.merge(itv1)
        assert(itv1m == Some(itv1))
        assert(itv1m0 == Some(itv1))
      }
      test("noIntersec") {
        val itv1 = VersionInterval(Some(Version("1")), Some(Version("2")), true, false)
        val itv2 = VersionInterval(Some(Version("3")), Some(Version("5")), false, true)
        val itvm = itv1 merge itv2
        val itvm0 = itv2 merge itv1
        assert(itvm == None)
        assert(itvm0 == None)
      }
      test("noIntersecSameFrontierOpenClose") {
        val itv1 = VersionInterval(Some(Version("1")), Some(Version("2")), true, false)
        val itv2 = VersionInterval(Some(Version("2")), Some(Version("4")), true, true)
        val itvm = itv1 merge itv2
        val itvm0 = itv2 merge itv1
        assert(itvm == None)
        assert(itvm0 == None)
      }
      test("noIntersecSameFrontierCloseOpen") {
        val itv1 = VersionInterval(Some(Version("1")), Some(Version("2")), true, true)
        val itv2 = VersionInterval(Some(Version("2")), Some(Version("4")), false, true)
        val itvm = itv1 merge itv2
        val itvm0 = itv2 merge itv1
        assert(itvm == None)
        assert(itvm0 == None)
      }
      test("noIntersecSameFrontierOpenOpen") {
        val itv1 = VersionInterval(Some(Version("1")), Some(Version("2")), true, false)
        val itv2 = VersionInterval(Some(Version("2")), Some(Version("4")), false, true)
        val itvm = itv1 merge itv2
        val itvm0 = itv2 merge itv1
        assert(itvm == None)
        assert(itvm0 == None)
      }
      test("intersecSameFrontierCloseClose") {
        val itv1 = VersionInterval(Some(Version("1")), Some(Version("2")), true, true)
        val itv2 = VersionInterval(Some(Version("2")), Some(Version("4")), true, true)
        val itvm = itv1 merge itv2
        val itvm0 = itv2 merge itv1
        val expected = VersionInterval(Some(Version("2")), Some(Version("2")), true, true)
        assert(itvm == Some(expected))
        assert(itvm0 == Some(expected))
      }
      test("intersec") {
        val bools = Seq(true, false)
        for (l1 <- bools; l2 <- bools; r1 <- bools; r2 <- bools) {
          val itv1 = VersionInterval(Some(Version("1")), Some(Version("3")), l1, r1)
          val itv2 = VersionInterval(Some(Version("2")), Some(Version("4")), l2, r2)
          val itvm = itv1 merge itv2
          val itvm0 = itv2 merge itv1
          val expected = VersionInterval(Some(Version("2")), Some(Version("3")), l2, r1)
          assert(itvm == Some(expected))
          assert(itvm0 == Some(expected))
        }
      }
      test("empty") {
        val others = Seq(
          VersionInterval.zero,
          VersionInterval.empty,
          VersionInterval(None, Some(Version("2.0")), false, false),
          VersionInterval(Some(Version("0-alpha")), Some(Version("0-beta")), true, true),
          VersionInterval(None, Some(Version("0-SNAPSHOT")), false, true)
        )
        for (other <- others) {
          assert(VersionInterval.empty.merge(other) == None)
          assert(other.merge(VersionInterval.empty) == None)
        }
      }
      test("invalid") {
        val invalid = Seq(
          VersionInterval(None, None, true, true),                     // [,]
          VersionInterval(None, Some(Version("2.0")), true, true),     // [,2.0]
          VersionInterval(Some(Version("1.0")), None, true, true),     // [1.0,]
          VersionInterval(Some(Version("2.0")), Some(Version("1.0")), true, true) // [2.0,1.0]
        )
        val others = Seq(
          VersionInterval.zero,
          VersionInterval(Some(Version("0.5")), Some(Version("3.0")), true, true),
          VersionInterval(None, Some(Version("3.0")), false, true),
          VersionInterval(Some(Version("0.5")), None, true, false)
        )
        for (itv <- invalid) {
          assert(!itv.isValid)
          assert(itv.merge(itv) == None)
          for (other <- others) {
            assert(other.isValid)
            assert(itv.merge(other) == None)
            assert(other.merge(itv) == None)
          }
        }
      }
    }

    test("contains") {
      val v21 = Version("2.1")
      val v22 = Version("2.2")
      val v23 = Version("2.3")
      val v24 = Version("2.4")
      val v25 = Version("2.5")
      val v26 = Version("2.6")
      val v27 = Version("2.7")
      val v28 = Version("2.8")

      test("empty") {
        for (v <- Seq("0-SNAPSHOT", "0-alpha", "0.0.0-RC1", "alpha", "min", "", "0", "1.0"))
          assert(!VersionInterval.empty.contains(Version(v)))
        // the empty version is a real upper bound in other intervals
        val itv = VersionInterval(Some(Version("alpha")), Some(Version.zero), false, false)
        assert(itv.contains(Version("beta")))
      }

      test("basic") {
        val itv = VersionParse.versionInterval("[2.2,)").get

        assert(!itv.contains(v21))
        assert(itv.contains(v22))
        assert(itv.contains(v23))
        assert(itv.contains(v24))
      }
      test("open") {
        val itv = VersionParse.versionInterval("(2.2,)").get

        assert(!itv.contains(v21))
        assert(!itv.contains(v22))
        assert(itv.contains(v23))
        assert(itv.contains(v24))
      }
      test("segment") {
        val itv = VersionParse.versionInterval("[2.2,2.8]").get

        assert(!itv.contains(v21))
        assert(itv.contains(v22))
        assert(itv.contains(v23))
        assert(itv.contains(v24))
        assert(itv.contains(v25))
        assert(itv.contains(v26))
        assert(itv.contains(v27))
        assert(itv.contains(v28))
      }
    }

    test("parse") {
      test("malformed") {
        val s2 = "(1.1)"
        val itv2 = VersionParse.versionInterval(s2)
        assert(itv2 == None)

        val s3 = "()"
        val itv3 = VersionParse.versionInterval(s3)
        assert(itv3 == None)

        val s4 = "[1.1,1.3"
        val itv4 = VersionParse.versionInterval(s4)
        assert(itv4 == None)

        val s5 = "1.1,1.3)"
        val itv5 = VersionParse.versionInterval(s5)
        assert(itv5 == None)
      }
      test("basic") {
        val s1 = "[1.1,1.3]"
        val itv1 = VersionParse.versionInterval(s1)
        assert(itv1 == Some(VersionInterval(Some(Version("1.1")), Some(Version("1.3")), true, true)))

        val s2 = "(1.1,1.3]"
        val itv2 = VersionParse.versionInterval(s2)
        assert(itv2 == Some(VersionInterval(Some(Version("1.1")), Some(Version("1.3")), false, true)))

        val s3 = "[1.1,1.3)"
        val itv3 = VersionParse.versionInterval(s3)
        assert(itv3 == Some(VersionInterval(Some(Version("1.1")), Some(Version("1.3")), true, false)))

        val s4 = "(1.1,1.3)"
        val itv4 = VersionParse.versionInterval(s4)
        assert(itv4 == Some(VersionInterval(Some(Version("1.1")), Some(Version("1.3")), false, false)))

        val s5 = "(1.11.0, 1.12.0]"
        val itv5 = VersionParse.versionInterval(s5)
        assert(itv5 == Some(VersionInterval(Some(Version("1.11.0")), Some(Version("1.12.0")), false, true)))
      }
      test("leftEmptyVersions") {
        val s1 = "[,1.3]"
        val itv1 = VersionParse.versionInterval(s1)
        assert(itv1 == Some(VersionInterval(None, Some(Version("1.3")), true, true)))
        assert(!itv1.get.isValid)

        val s2 = "(,1.3]"
        val itv2 = VersionParse.versionInterval(s2)
        assert(itv2 == Some(VersionInterval(None, Some(Version("1.3")), false, true)))
        assert(itv2.get.isValid)

        val s3 = "[,1.3)"
        val itv3 = VersionParse.versionInterval(s3)
        assert(itv3 == Some(VersionInterval(None, Some(Version("1.3")), true, false)))
        assert(!itv3.get.isValid)

        val s4 = "(,1.3)"
        val itv4 = VersionParse.versionInterval(s4)
        assert(itv4 == Some(VersionInterval(None, Some(Version("1.3")), false, false)))
        assert(itv4.get.isValid)
      }
      test("rightEmptyVersions") {
        val s1 = "[1.3,]"
        val itv1 = VersionParse.versionInterval(s1)
        assert(itv1 == Some(VersionInterval(Some(Version("1.3")), None, true, true)))
        assert(!itv1.get.isValid)

        val s2 = "(1.3,]"
        val itv2 = VersionParse.versionInterval(s2)
        assert(itv2 == Some(VersionInterval(Some(Version("1.3")), None, false, true)))
        assert(!itv2.get.isValid)

        val s3 = "[1.3,)"
        val itv3 = VersionParse.versionInterval(s3)
        assert(itv3 == Some(VersionInterval(Some(Version("1.3")), None, true, false)))
        assert(itv3.get.isValid)

        val s4 = "(1.3,)"
        val itv4 = VersionParse.versionInterval(s4)
        assert(itv4 == Some(VersionInterval(Some(Version("1.3")), None, false, false)))
        assert(itv4.get.isValid)
      }
      test("bothEmptyVersions") {
        val s1 = "[,]"
        val itv1 = VersionParse.versionInterval(s1)
        assert(itv1 == Some(VersionInterval(None, None, true, true)))
        assert(!itv1.get.isValid)

        val s2 = "(,]"
        val itv2 = VersionParse.versionInterval(s2)
        assert(itv2 == Some(VersionInterval(None, None, false, true)))
        assert(!itv2.get.isValid)

        val s3 = "[,)"
        val itv3 = VersionParse.versionInterval(s3)
        assert(itv3 == Some(VersionInterval(None, None, true, false)))
        assert(!itv3.get.isValid)

        val s4 = "(,)"
        val itv4 = VersionParse.versionInterval(s4)
        assert(itv4 == Some(VersionInterval(None, None, false, false)))
        assert(itv4 == Some(VersionInterval.zero))
        assert(itv4.get.isValid)
        assert(itv4.get.contains(Version("1.0")))
      }

      test("fixedVersion") {
        test {
          val itv = VersionParse.versionInterval("[1.2]")
          assert(itv == Some(VersionInterval(Some(Version("1.2")), Some(Version("1.2")), true, true)))
        }

        test {
          val itv = VersionParse.versionInterval("[1.2)")
          assert(itv.isEmpty)
        }

        test {
          val itv = VersionParse.versionInterval("(1.2]")
          assert(itv.isEmpty)
        }

        test {
          val itv = VersionParse.versionInterval("(1.2)")
          assert(itv.isEmpty)
        }

        test {
          val itv = VersionParse.versionInterval("[]")
          assert(itv.isEmpty)
        }

        test {
          val itv = VersionParse.versionInterval("[0.0]")
          assert(itv == Some(VersionInterval(Some(Version("0.0")), Some(Version("0.0")), true, true)))
          assert(itv.get.isValid)
        }
      }

      test("zeroBounds") {
        // 0, 0.0, … compare like an empty version, but are actual bounds, unlike empty ones

        test("upperExcluded") {
          val itv = VersionParse.versionInterval("(,0)")
          assert(itv == Some(VersionInterval(None, Some(Version("0")), false, false)))
          assert(itv.get.isValid)
          assert(!itv.get.contains(Version("0")))
          assert(!itv.get.contains(Version("1.0")))
          assert(itv.get.contains(Version("0-alpha")))
        }

        test("upperIncluded") {
          val itv = VersionParse.versionInterval("(,0.0]")
          assert(itv == Some(VersionInterval(None, Some(Version("0.0")), false, true)))
          assert(itv.get.isValid)
          assert(itv.get.contains(Version("0")))
          assert(!itv.get.contains(Version("1.0")))
        }

        test("lowerIncluded") {
          val itv = VersionParse.versionInterval("[0,1.0]")
          assert(itv == Some(VersionInterval(Some(Version("0")), Some(Version("1.0")), true, true)))
          assert(itv.get.isValid)
          assert(itv.get.contains(Version("0")))
          assert(itv.get.contains(Version("0.5")))
          assert(!itv.get.contains(Version("0-alpha")))
        }

        test("lowerExcluded") {
          val itv = VersionParse.versionInterval("(0,1.0]")
          assert(itv == Some(VersionInterval(Some(Version("0")), Some(Version("1.0")), false, true)))
          assert(itv.get.isValid)
          assert(!itv.get.contains(Version("0")))
          assert(itv.get.contains(Version("0.5")))
        }

        test("lowerOnly") {
          val itv = VersionParse.versionInterval("[0,)")
          assert(itv == Some(VersionInterval(Some(Version("0")), None, true, false)))
          assert(itv.get.isValid)
          assert(itv.get.contains(Version("0")))
          assert(itv.get.contains(Version("999.0")))
          assert(!itv.get.contains(Version("0-alpha")))
        }

        test("both") {
          val itv = VersionParse.versionInterval("(0,0)")
          assert(itv == Some(VersionInterval(Some(Version("0")), Some(Version("0")), false, false)))
          assert(!itv.get.isValid)

          val itv1 = VersionParse.versionInterval("[0,0]")
          assert(itv1 == Some(VersionInterval(Some(Version("0")), Some(Version("0")), true, true)))
          assert(itv1.get.isValid)
          assert(itv1.get.contains(Version("0")))
          assert(!itv1.get.contains(Version("1.0")))
        }

        test("reversed") {
          val itv = VersionParse.versionInterval("(1.0, 0)")
          assert(itv == Some(VersionInterval(Some(Version("1.0")), Some(Version("0")), false, false)))
          assert(!itv.get.isValid)
        }

        test("constraint") {
          val c = VersionParse.versionConstraint("(,0)")
          assert(c.interval == VersionInterval(None, Some(Version("0")), false, false))
          assert(!c.interval.contains(Version("1.0")))
        }
      }

      test("multiRange") {
        test {
          val itv = VersionParse.multiVersionInterval("[1.0,2.0)")
          assert(itv == Some(VersionInterval(Some(Version("1.0")), Some(Version("2.0")), fromIncluded = true, toIncluded = false)))
        }

        test {
          val itv = VersionParse.multiVersionInterval("[1.0,2.0),[3.0,4.0)")
          assert(itv == Some(VersionInterval(Some(Version("3.0")), Some(Version("4.0")), fromIncluded = true, toIncluded = false)))
        }

        test {
          val itv = VersionParse.multiVersionInterval("[1.0,2.0),[3.0,4.0),[5.0,6.0)")
          assert(itv == Some(VersionInterval(Some(Version("5.0")), Some(Version("6.0")), fromIncluded = true, toIncluded = false)))
        }

        test {
          val itv = VersionParse.multiVersionInterval("(1.0,2.0),[3.0,4.0),(5.0,6.0)")
          assert(itv == Some(VersionInterval(Some(Version("5.0")), Some(Version("6.0")), fromIncluded = false, toIncluded = false)))
        }

        test("whitespace") {
          val expected = Some(VersionInterval(Some(Version("1.3")), None, fromIncluded = true, toIncluded = false))
          assert(VersionParse.multiVersionInterval("[1.0,1.2), [1.3,)") == expected)
          assert(VersionParse.multiVersionInterval("[1.0,1.2) ,[1.3,)") == expected)
          assert(VersionParse.multiVersionInterval("[1.0, 1.2)  ,  [1.3,)") == expected)
          assert(VersionParse.multiVersionInterval("[1.0,1.2),\t[1.3,)") == expected)
        }

        test("whitespaceConstraint") {
          val c = VersionParse.versionConstraint("[1.0,1.2), [1.3,)")
          assert(c.interval == VersionInterval(Some(Version("1.3")), None, fromIncluded = true, toIncluded = false))
          assert(c.preferred.isEmpty)
        }

        test("malformed") {
          val malformed = Seq(
            "",
            "1.0",
            "foo(bar),[1.3,)",
            "[not an interval],[1.3,)",
            "[1.0;1.2),[1.3,)",
            "garbage(),[1.3,)",
            "[1.0,1.2)foo,[1.3,)",
            "[1.0,1.2)[1.3,)",
            "[1.0,1.2),,[1.3,)",
            "[1.0,1.2),",
            ",[1.3,)",
            "[1.0,1.2),[1.3,)foo",
            "[1.0,1.2),[1.3,",
            "[1.0,1.2),1.3",
            "[1.0,1.2),[1.3,)]"
          )
          for (s <- malformed) {
            val res = VersionParse.multiVersionInterval(s)
            assert((s, res) == ((s, None)))
          }
        }
      }
    }

    test("constraint") {
      test("none") {
        val s1 = "(,)"
        val c1 = VersionParse.versionInterval(s1).map(_.constraint)
        assert(c1 == Some(VersionConstraint.empty))
      }
      test("preferred") {
        val s1 = "[1.3,)"
        val c1 = VersionParse.versionInterval(s1).map(_.constraint)
        assert(c1 == Some(VersionConstraint.fromPreferred("1.3", VersionParse.version("1.3").get)))
      }
      test("interval") {
        val s1 = "[1.3,2.4)"
        val c1 = VersionParse.versionInterval(s1).map(_.constraint)
        assert(c1 == Some(VersionConstraint.fromInterval(s1, VersionInterval(VersionParse.version("1.3"), VersionParse.version("2.4"), true, false))))
      }
      test("emptyVersionLowerBound") {
        val c0 = VersionInterval(Some(Version("")), Some(Version("1.0")), true, true).constraint
        val c1 = VersionInterval(None, Some(Version("1.0")), false, true).constraint
        assert(c0 == c1)
        assert(c0.asString == "(,1.0]")
        assert(c0.interval == VersionInterval(None, Some(Version("1.0")), false, true))
      }
      test("emptyVersionLowerBoundPreRelease") {
        // the few versions below the empty one are excluded by an empty-version lower bound, but
        // not by a missing one, which the constraint gets, like parsing its representation gives
        val itv = VersionInterval(Some(Version("")), Some(Version("1.0")), true, true)
        val c0 = itv.constraint
        val parsed = VersionParse.versionConstraint(c0.asString)
        for (v <- Seq("0-alpha", "0-SNAPSHOT", "rc").map(Version(_))) {
          assert(v.compareSemantic(Version.zero) < 0)
          assert(!itv.contains(v))
          assert(c0.interval.contains(v))
          assert(parsed.interval.contains(v))
        }
        for (v <- Seq("0", "0.1", "1.0-RC1", "1.0").map(Version(_))) {
          assert(itv.contains(v))
          assert(c0.interval.contains(v))
        }
        assert(!itv.contains(Version("1.1")))
        assert(!c0.interval.contains(Version("1.1")))
      }
      test("emptyVersionLowerBoundOnly") {
        assert(VersionInterval(Some(Version("")), None, true, false).constraint == VersionConstraint.empty)
        assert(VersionInterval(Some(Version("")), None, false, false).constraint == VersionConstraint.empty)
      }
      test("empty") {
        val c0 = VersionInterval.empty.constraint
        assert(c0 == VersionConstraint.empty)
        assert(c0.asString == "")
        assert(c0.interval == VersionInterval.empty)
        // VersionInterval.empty contains no version, unlike the interval of (,), which contains
        // all of them: their constraints shouldn't be equal
        assert(c0 != VersionConstraint("(,)"))
        assert(c0 == VersionConstraint.from(VersionInterval.empty, None, None))
      }
    }
  }

}
