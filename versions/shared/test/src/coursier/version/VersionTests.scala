package coursier.version

import coursier.version.Version
import utest._

object VersionTests extends TestSuite {

  def compare(first: String, second: String) =
    Version(first).compareSemantic(Version(second))

  def compareTotal(first: String, second: String) =
    Version(first).compare(Version(second))

  def increasing(versions: String*): Boolean =
    versions.iterator.sliding(2).withPartial(false).forall{case Seq(a, b) => compare(a, b) < 0 }

  def increasingTotal(versions: String*): Boolean =
    versions.iterator.sliding(2).withPartial(false).forall{case Seq(a, b) => compareTotal(a, b) < 0 }


  val tests = Tests {

    test("stackOverflow") {
      val s = "." * 100000
      val v = Version(s)
      assert(v.isEmpty)
    }

    test("empty") {
      val v0 = Version("0")
      val v = Version("")

      assert(v0.isEmpty)
      assert(v.isEmpty)
    }

    test("max") {
      val v21 = Version("2.1")
      val v22 = Version("2.2")
      val v23 = Version("2.3")
      val v24 = Version("2.4")
      val v241 = Version("2.4.1")

      val l = Seq(v21, v22, v23, v24, v241)
      val max = l.max

      assert(max == v241)
    }

    test("buildMetadata") {
      test {
        assert(compare("1.2", "1.2+foo") == 0)
        assert(compare("2.0", "2.0+20130313144700") == 0)
        assert(compare("2.0+20130313144700", "2.0.2") < 0)

        // Semver § 10: two versions that differ only in the build metadata, have the same precedence
        assert(compare("1.2+bar", "1.2+foo") == 0)
        assert(compare("1.2+bar.1", "1.2+bar.2") == 0)
      }

      test("total") {
        // build metadata doesn't take part in precedence, but it still tells versions
        // apart, so that the order stays total (see #13)
        assert(compareTotal("1.2", "1.2+foo") < 0)
        assert(compareTotal("2.0", "2.0+20130313144700") < 0)
        assert(compareTotal("2.0+20130313144700", "2.0.2") < 0)

        assert(compareTotal("1.2+bar", "1.2+foo") < 0)
        assert(compareTotal("1.2+bar.1", "1.2+bar.2") < 0)

        // scalajs-scalalib is published as <scalaVersion>+<scalaJsVersion>
        assert(compareTotal("2.13.16+1.18.2", "2.13.16+1.19.0") < 0)
      }

      test("shouldNotParseMetadata") {
        test {
          val items = Version("1.2+bar.2").items
          val expectedItems = Seq(
            Version.Number(1), Version.Number(2), Version.BuildMetadata("bar.2")
          )
          assert(items == expectedItems)
        }

        test {
          val items = Version("1.2+bar-2").items
          val expectedItems = Seq(
            Version.Number(1), Version.Number(2), Version.BuildMetadata("bar-2")
          )
          assert(items == expectedItems)
        }

        test {
          val items = Version("1.2+bar+foo").items
          val expectedItems = Seq(
            Version.Number(1), Version.Number(2), Version.BuildMetadata("bar+foo")
          )
          assert(items == expectedItems)
        }
      }
    }

    // Adapted from aether-core/aether-util/src/test/java/org/eclipse/aether/util/version/GenericVersionTest.java
    // (its caseInsensitiveOrderingOfQualifiersIsLocaleIndependent test lives in the JVM-only VersionTokenizerLocaleTests)

    test("emptyVersion") {
      assert(compare("0", "" ) == 0)
    }


    test("numericOrdering") {
      assert(compare("2", "10" ) < 0)
      assert(compare("1.2", "1.10" ) < 0)
      assert(compare("1.0.2", "1.0.10" ) < 0)
      assert(compare("1.0.0.2", "1.0.0.10" ) < 0)
      assert(compare("1.0.20101206.111434.1", "1.0.20101206.111435.1" ) < 0)
      assert(compare("1.0.20101206.111434.2", "1.0.20101206.111434.10" ) < 0)
    }


    test("delimiters") {
      assert(compare("1.0", "1-0" ) == 0)
      assert(compare("1.0", "1_0" ) == 0)
      assert(compare("1.a", "1a" ) == 0)
    }


    test("leadingZerosAreSemanticallyIrrelevant") {
      assert(compare("1", "01" ) == 0)
      assert(compare("1.2", "1.002" ) == 0)
      assert(compare("1.2.3", "1.2.0003" ) == 0)
      assert(compare("1.2.3.4", "1.2.3.00004" ) == 0)
    }


    test("trailingZerosAreSemanticallyIrrelevant") {
      assert(compare("1", "1.0.0.0.0.0.0.0.0.0.0.0.0.0" ) == 0)
      assert(compare("1", "1-0-0-0-0-0-0-0-0-0-0-0-0-0" ) == 0)
      assert(compare("1", "1.0-0.0-0.0-0.0-0.0-0.0-0.0" ) == 0)
      assert(compare("1", "1.0000000000000" ) == 0)
      assert(compare("1.0", "1.0.0" ) == 0)
    }


    test("trailingZerosBeforeQualifierAreSemanticallyIrrelevant") {
      assert(compare("1.0-ga", "1.0.0-ga" ) == 0)
      assert(compare("1.0.ga", "1.0.0.ga" ) == 0)
      assert(compare("1.0ga", "1.0.0ga" ) == 0)

      assert(compare("1.0-alpha", "1.0.0-alpha" ) == 0)
      assert(compare("1.0.alpha", "1.0.0.alpha" ) == 0)
      assert(compare("1.0alpha", "1.0.0alpha" ) == 0)
      assert(compare("1.0-alpha-snapshot", "1.0.0-alpha-snapshot" ) == 0)
      assert(compare("1.0.alpha.snapshot", "1.0.0.alpha.snapshot" ) == 0)

      assert(compare("1.x.0-alpha", "1.x.0.0-alpha" ) == 0)
      assert(compare("1.x.0.alpha", "1.x.0.0.alpha" ) == 0)
      assert(compare("1.x.0-alpha-snapshot", "1.x.0.0-alpha-snapshot" ) == 0)
      assert(compare("1.x.0.alpha.snapshot", "1.x.0.0.alpha.snapshot" ) == 0)

      assert(compare("1.1.0.0-alpha-1", "1.1.0-beta") < 0)
      assert(compare("1.1.0.0-alpha.1", "1.1.0-beta") < 0)
      assert(compare("1.3.0.Beta1", "1.3.0.Final") < 0)

      assert(compare("4.1.0-173", "4.1.1-178") < 0)
    }


    test("trailingDelimitersAreSemanticallyIrrelevant") {
      assert(compare("1", "1............." ) == 0)
      assert(compare("1", "1-------------" ) == 0)
      assert(compare("1.0", "1............." ) == 0)
      assert(compare("1.0", "1-------------" ) == 0)
    }


    test("initialDelimiters") {
      assert(compare("0.1", ".1" ) == 0)
      assert(compare("0.0.1", "..1" ) == 0)
      assert(compare("0.1", "-1" ) == 0)
      assert(compare("0.0.1", "--1" ) == 0)
    }


    test("consecutiveDelimiters") {
      assert(compare("1.0.1", "1..1" ) == 0)
      assert(compare("1.0.0.1", "1...1" ) == 0)
      assert(compare("1.0.1", "1--1" ) == 0)
      assert(compare("1.0.0.1", "1---1" ) == 0)
    }


    test("unlimitedNumberOfVersionComponents") {
      assert(compare("1.0.1.2.3.4.5.6.7.8.9.0.1.2.10", "1.0.1.2.3.4.5.6.7.8.9.0.1.2.3" ) > 0)
    }


    test("unlimitedNumberOfDigitsInNumericComponent") {
      assert(compare("1.1234567890123456789012345678901", "1.123456789012345678901234567891" ) > 0)
    }


    test("transitionFromDigitToLetterAndViceVersaIsEqualivantToDelimiter") {
      assert(compare("1alpha10", "1.alpha.10" ) == 0)
      assert(compare("1alpha10", "1-alpha-10" ) == 0)

      assert(compare("1.alpha10", "1.alpha2" ) > 0)
      assert(compare("10alpha", "1alpha" ) > 0)
    }


    test("wellKnownQualifierOrdering") {
      assert(compare("1-dev1", "1-alpha1" ) < 0)
      assert(compare("1-alpha1", "1-a1" ) == 0)
      assert(compare("1-alpha", "1-beta" ) < 0)
      assert(compare("1-beta1", "1-b1" ) == 0)
      assert(compare("1-beta", "1-pre" ) < 0)
      assert(compare("1-pre", "1-milestone" ) < 0)
      assert(compare("1-milestone1", "1-m1" ) == 0)
      assert(compare("1-milestone", "1-rc" ) < 0)
      assert(compare("1-rc", "1-cr" ) == 0)
      assert(compare("1-rc", "1-snapshot" ) < 0)
      assert(compare("1-snapshot", "1" ) < 0)
      // ga, final and sp all denote releases, and the total order puts them after the empty
      // item, in that order, so that no two of them compare equal. ga and final stand for the
      // absence of a qualifier though, so they don't change what a version means.
      assert(compareTotal("1", "1-ga" ) < 0)
      assert(compareTotal("1", "1.ga.0.ga" ) < 0)
      assert(compareTotal("1.0", "1-ga" ) < 0)
      assert(compareTotal("1", "1-ga.ga" ) < 0)
      assert(compareTotal("1", "1-ga-ga" ) < 0)
      assert(compareTotal("A", "A.ga.ga" ) < 0)
      assert(compareTotal("A", "A-ga-ga" ) < 0)
      assert(compareTotal("1-ga", "1-final" ) < 0)
      assert(compareTotal("1", "1-final" ) < 0)
      assert(compare("1", "1-ga" ) == 0)
      assert(compare("1", "1-ga-ga" ) == 0)
      assert(compare("1-ga", "1-final" ) == 0)
      // sp is a release of its own, it isn't equivalent to the empty item
      assert(compare("1-final", "1-sp" ) < 0)
      assert(compare("1", "1-sp" ) < 0)

      assert(compare("2.12.4-bin-typelevel-4", "2.12.4" ) > 0)

      assert(compare("A.rc.1", "A.ga.1" ) < 0)
      assert(compare("A.sp.1", "A.ga.1" ) > 0)
      assert(compare("A.rc.x", "A.ga.x" ) < 0)
      assert(compare("A.sp.x", "A.ga.x" ) > 0)
    }


    test("wellKnownQualifierVersusUnknownQualifierOrdering") {
      assert(compare("1-milestone", "1-rc" ) < 0)
      assert(compare("1-milestone", "1-beta" ) > 0)
      assert(compare("1-M1", "1-rc1" ) < 0)

      // unknown qualifiers are plain literal items, they go after all the known
      // qualifiers and after the empty item, but before non-zero numeric items
      assert(compare("1-abc", "1-alpha" ) > 0)
      assert(compare("1-abc", "1-beta" ) > 0)
      assert(compare("1-abc", "1-milestone" ) > 0)
      assert(compare("1-abc", "1-pre" ) > 0)
      assert(compare("1-abc", "1-rc" ) > 0)
      assert(compare("1-abc", "1-snapshot" ) > 0)
      assert(compare("1-abc", "1" ) > 0)
      assert(compare("1-abc", "1-sp" ) > 0)

      assert(compare("1.0m", "1.0" ) > 0)
      assert(compare("1.0-m", "1.0" ) > 0)
      assert(compare("1.0.m", "1.0" ) > 0)

      assert(compare("1.0m1", "1.0" ) < 0)
      assert(compare("1.0-m1", "1.0" ) < 0)
      assert(compare("1.0.m1", "1.0" ) < 0)
      assert(compare("1.0m.1", "1.0" ) > 0)
      assert(compare("1.0m-1", "1.0" ) > 0)

      assert(compare("1.0.1-MF", "1.0.0" ) > 0)
      assert(compare("1.0.1-MF", "1.0.1" ) > 0)
      assert(compare("1.0.1-MF", "1.0.2" ) < 0)
      assert(compare("1.0.1-X20", "1.0.0" ) > 0)
      assert(compare("1.0.1-X20", "1.0.1" ) > 0)
      assert(compare("1.0.1-X20", "1.0.2" ) < 0)
      assert(compare("1.0.1-SNAP12", "1.0.0" ) > 0)
      assert(compare("1.0.1-SNAP12", "1.0.1" ) > 0)
      assert(compare("1.0.1-SNAP12", "1.0.2" ) < 0)
    }


    test("wellKnownSingleCharQualifiersOnlyRecognizedIfImmediatelyFollowedByNumber") {
      // not followed by a digit, so plain literal items, which go after the empty item
      assert(compare("1.0a", "1.0" ) > 0)
      assert(compare("1.0-a", "1.0" ) > 0)
      assert(compare("1.0.a", "1.0" ) > 0)
      assert(compare("1.0b", "1.0" ) > 0)
      assert(compare("1.0-b", "1.0" ) > 0)
      assert(compare("1.0.b", "1.0" ) > 0)
      assert(compare("1.0m", "1.0" ) > 0)
      assert(compare("1.0-m", "1.0" ) > 0)
      assert(compare("1.0.m", "1.0" ) > 0)

      // directly followed by a digit, so alpha / beta / milestone qualifiers
      assert(compare("1.0a1", "1.0" ) < 0)
      assert(compare("1.0-a1", "1.0" ) < 0)
      assert(compare("1.0.a1", "1.0" ) < 0)
      assert(compare("1.0b1", "1.0" ) < 0)
      assert(compare("1.0-b1", "1.0" ) < 0)
      assert(compare("1.0.b1", "1.0" ) < 0)
      assert(compare("1.0m1", "1.0" ) < 0)
      assert(compare("1.0-m1", "1.0" ) < 0)
      assert(compare("1.0.m1", "1.0" ) < 0)

      // followed by a separator rather than a digit, so plain literal items again
      assert(compare("1.0a.1", "1.0" ) > 0)
      assert(compare("1.0a-1", "1.0" ) > 0)
      assert(compare("1.0b.1", "1.0" ) > 0)
      assert(compare("1.0b-1", "1.0" ) > 0)
      assert(compare("1.0m.1", "1.0" ) > 0)
      assert(compare("1.0m-1", "1.0" ) > 0)
    }


    test("unknownQualifierOrdering") {
      assert(compare("1-abc", "1-abcd" ) < 0)
      assert(compare("1-abc", "1-bcd" ) < 0)
      assert(compare("1-abc", "1-aac" ) > 0)
    }


    test("caseInsensitiveOrderingOfQualifiers") {
      assert(compare("1.alpha", "1.ALPHA" ) == 0)
      assert(compare("1.alpha", "1.Alpha" ) == 0)

      assert(compare("1.beta", "1.BETA" ) == 0)
      assert(compare("1.beta", "1.Beta" ) == 0)

      assert(compare("1.milestone", "1.MILESTONE" ) == 0)
      assert(compare("1.milestone", "1.Milestone" ) == 0)

      assert(compare("1.rc", "1.RC" ) == 0)
      assert(compare("1.rc", "1.Rc" ) == 0)
      assert(compare("1.cr", "1.CR" ) == 0)
      assert(compare("1.cr", "1.Cr" ) == 0)

      assert(compare("1.snapshot", "1.SNAPSHOT" ) == 0)
      assert(compare("1.snapshot", "1.Snapshot" ) == 0)

      assert(compare("1.ga", "1.GA" ) == 0)
      assert(compare("1.ga", "1.Ga" ) == 0)
      assert(compare("1.final", "1.FINAL" ) == 0)
      assert(compare("1.final", "1.Final" ) == 0)

      assert(compare("1.sp", "1.SP" ) == 0)
      assert(compare("1.sp", "1.Sp" ) == 0)

      assert(compare("1.unknown", "1.UNKNOWN" ) == 0)
      assert(compare("1.unknown", "1.Unknown" ) == 0)
    }


    test("qualifierVersusNumberOrdering") {
      assert(compare("1-ga", "1-1" ) < 0)
      assert(compare("1.ga", "1.1" ) < 0)
      // 1-ga and 1.0 mean the same version, only the total order tells them apart
      assert(compareTotal("1-ga", "1.0" ) > 0)
      assert(compareTotal("1.ga", "1.0" ) > 0)
      assert(compare("1-ga", "1.0" ) == 0)

      // 1-0-1 has a longer numeric prefix, so 1-ga-1 is padded to 1-0-0-ga-1, and the
      // comparison is settled at the third item, before reaching the ga tag
      assert(compare("1-ga-1", "1-0-1" ) < 0)
      assert(compare("1.ga.1", "1.0.1" ) < 0)

      assert(compare("1.sp", "1.0" ) > 0)
      assert(compare("1.sp", "1.1" ) < 0)

      assert(compare("1-abc", "1-1" ) < 0)
      assert(compare("1.abc", "1.1" ) < 0)

      assert(compare("1-xyz", "1-1" ) < 0)
      assert(compare("1.xyz", "1.1" ) < 0)
    }

    test("releaseQualifiersMidVersion") {
      // ga and final are equivalent to the empty item wherever they sit, not only at the end
      // of a version, so that comparisons stay transitive. They still end the numeric prefix
      // versions are padded to, like other qualifiers.
      assert(compare("1.rc.0.ga", "1.rc" ) == 0)
      assert(compare("1.rc.ga1", "1.rc.0.ga" ) > 0)
      assert(compare("1.rc.ga1", "1.rc" ) > 0)
      assert(compare("1.rc.ga1", "1.rc.0.1" ) == 0)
      assert(compare("1-a.0", "1a" ) == 0)
      assert(compare("1a", "1a-ga0" ) == 0)
      assert(compare("1-a.0", "1a-ga0" ) == 0)
      assert(compare("1.rc-0", "1.0rc" ) == 0)
      assert(compare("1.0rc", "1.rc.final" ) == 0)
      assert(compare("1.rc-0", "1.rc.final" ) == 0)
      assert(compare("1.final.", "1-0" ) == 0)
      assert(compare("1-0", "1final.final" ) == 0)
      assert(compare("1.final.", "1final.final" ) == 0)
      assert(compare("1final.final", "1-.final.0" ) == 0)
      assert(compare("1-rc-ga-1", "1-rc-0-1" ) == 0)
      assert(compare("1-rc-ga-1", "1-rc-1" ) < 0)
      assert(compare("1ga2-0", "1.final.1" ) > 0)
      // 1-ga-pre is padded to 1-0-ga-pre against 1-0-pre
      assert(compare("1-ga-pre", "1-0-pre" ) > 0)
      assert(compare("1-ga-pre", "1" ) < 0)
    }

    test("compareRefinesCompareSemantic") {
      // compare only departs from compareSemantic for versions it considers equivalent
      def check(first: String, second: String): Unit = {
        val semantic = math.signum(compare(first, second))
        assert(math.signum(compareTotal(first, second)) * semantic >= 0)
        assert(math.signum(compareTotal(second, first)) * semantic <= 0)
        assert(compareTotal(first, second) != 0)
      }
      check("1-ga-pre", "1")
      check("1final.final", "1-.final.0")
      check("1ga2-0", "1.final.1")
      check("1-ga-1", "1-0-1")
      check("1.ga.1", "1.0.1")

      assert(compareTotal("1-ga-pre", "1") < 0)
      assert(compareTotal("1ga2-0", "1.final.1") > 0)
      assert(compareTotal("1-ga-1", "1-0-1") < 0)
    }



    test("minimumSegment") {
      assert(compare("1.min", "1.0-alpha-1" ) < 0)
      assert(compare("1.min", "1.0-SNAPSHOT" ) < 0)
      assert(compare("1.min", "1.0" ) < 0)
      assert(compare("1.min", "1.9999999999" ) < 0)

      assert(compare("1.min", "1.MIN" ) == 0)

      assert(compare("1.min", "0.99999" ) > 0)
      assert(compare("1.min", "0.max" ) > 0)
    }


    test("maximumSegment") {
      assert(compare("1.max", "1.0-alpha-1" ) > 0)
      assert(compare("1.max", "1.0-SNAPSHOT" ) > 0)
      assert(compare("1.max", "1.0" ) > 0)
      assert(compare("1.max", "1.9999999999" ) > 0)

      assert(compare("1.*", "1.9999999999" ) > 0)
      assert(compare("1.+", "1.9999999999" ) > 0)
      assert(compare("1.x", "1.9999999999" ) > 0)

      assert(compare("1.max", "1.MAX" ) == 0)

      assert(compare("1.max", "2.0-alpha-1" ) < 0)
      assert(compare("1.max", "2.min" ) < 0)
    }


    test("versionEvolution") {
      assert(increasing( "0.9.9-SNAPSHOT", "0.9.9", "0.9.10-SNAPSHOT", "0.9.10", "1.0-alpha-2-SNAPSHOT", "1.0-alpha-2",
        "1.0-alpha-10-SNAPSHOT", "1.0-alpha-10", "1.0-beta-1-SNAPSHOT", "1.0-beta-1",
        "1.0-rc-1-SNAPSHOT", "1.0-rc-1", "1.0-SNAPSHOT", "1.0", "1.0-sp-1-SNAPSHOT", "1.0-sp-1"))
      assert(compare("1.0-sp-1", "1.0.1-alpha-1-SNAPSHOT") < 0)
      assert(increasing("1.0.1-alpha-1-SNAPSHOT",
      "1.0.1-alpha-1", "1.0.1-beta-1-SNAPSHOT", "1.0.1-beta-1",
        "1.0.1-rc-1-SNAPSHOT", "1.0.1-rc-1", "1.0.1-SNAPSHOT", "1.0.1", "1.1-SNAPSHOT", "1.1" ))

      assert(increasing( "1.0-alpha", "1.0", "1.0-1" ))
      assert(increasing( "1.0.alpha", "1.0", "1.0-1" ))
      assert(increasing( "1.0-alpha", "1.0", "1.0.1" ))
      assert(increasing( "1.0.alpha", "1.0", "1.0.1" ))

      // M1 is a milestone, while MF, X1 and a are plain literal items, which sort
      // after 1.0 rather than before it
      assert(increasing( "1.0-alpha1", "1.0-M1", "1.0-RC1", "1.0", "1.0-MF", "1.0-X1", "2.0", "2.0.2"))
      assert(increasing( "1.0.0-alpha3", "1.0.0-beta3", "1.0.0-pre3", "1.0.0-M3", "1.0.0-RC3", "1.0.0" ))
      assert(increasing( "1.0.0-pre1", "1.0.0-pre2", "1.0.0-PRE10", "1.0.0" ))
      assert(increasing( "1.0.0.pre3", "1.0.0" ))
      assert(increasing( "1.0-RC1", "1.0", "1.0a", "1.0-MF", "1.0-X1", "2.0", "2.0.2"))
    }

    test("specialStartChar") {
      val items = Version("[1.2.0]").items
      val expectedItems = Seq(Version.Tag("["), Version.Number(1), Version.Number(2), Version.Number(0), Version.Tag("]"))
      assert(items == expectedItems)
    }


    test("xhandling") {
      val items = Version("1.x.0-alpha").items
      val expectedItems = Seq(Version.Number(1), Version.Max, Version.Number(0), Version.Tag("alpha"))
      assert(items == expectedItems)
    }

    test("totalOrder") {
      // https://github.com/coursier/versions/issues/13
      // Versions that compareSemantic considers equal, but that aren't equal.
      // ga, final and the empty item are distinct qualifiers, and single letter
      // qualifiers are only expanded when followed by a digit, so 1-ga, 1-final
      // and 1.0-a aren't part of any of these groups.
      val equivalent = Seq(
        Seq("1", "1.0", "1.0.0", "1.0.0.0", "1.0000000000000", "01", "1-"),
        Seq("1.2", "1.2+foo", "1.2+bar", "1.02"),
        // a lone a is a plain literal, not alpha - it only expands when followed by a digit
        Seq("1.0-alpha", "1.0.0-alpha", "1.0alpha", "1.0.ALPHA", "1.0_alpha"),
        Seq("1.0-rc", "1.0-cr", "1.0.0-rc", "1.0rc", "1.0.RC"),
        Seq("1.0-m1", "1.0-milestone-1", "1.0m1", "1.0.0-milestone-1"),
        Seq("1.1.0", "1.1", "1.1.0.Final", "1.1.0.GA", "1.1.0-final", "1.1.0-ga")
      )

      test("consistentWithEquals") {
        for {
          group <- equivalent
          first <- group
          second <- group
        } {
          val a = Version(first)
          val b = Version(second)
          // compare is only 0 for versions that are equal, unlike compareSemantic
          assert((a.compare(b) == 0) == (a == b))
          assert(a.compareSemantic(b) == 0)
        }
      }

      test("antisymmetric") {
        for {
          group <- equivalent
          first <- group
          second <- group
        } {
          val a = Version(first)
          val b = Version(second)
          assert(math.signum(a.compare(b)) == -math.signum(b.compare(a)))
        }
      }

      test("sortedAndHashedAgree") {
        for (group <- equivalent) {
          val versions = group.map(Version(_))
          val hashed = versions.toSet
          val sorted = scala.collection.immutable.TreeSet.empty[Version] ++ versions
          assert(hashed.size == group.distinct.length)
          assert(sorted.size == hashed.size)
          assert(sorted == hashed)
        }
      }

      test("hashCodeConsistent") {
        for {
          group <- equivalent
          first <- group
          second <- group
          if Version(first) == Version(second)
        } assert(Version(first).hashCode == Version(second).hashCode)
      }

      test("pvp") {
        // PVP orders versions by the lexicographic ordering of their components,
        // so extra trailing components make a version greater
        assert(compareTotal("1.0.0", "1.0.0.0") < 0)
        assert(compareTotal("1", "1.0") < 0)
        assert(compareTotal("2.0.1", "1.3.2") > 0)
      }

      test("releaseQualifiers") {
        // ga and final stand for the absence of a qualifier, so they don't change
        // what a version means
        assert(compare("1.1.0", "1.1.0.Final") == 0)
        assert(compare("1.1.0", "1.1.0.GA") == 0)
        assert(compare("1.1.0.GA", "1.1.0.Final") == 0)
        assert(compare("4.1.100.Final", "4.1.100") == 0)

        // compare still tells them apart, in the documented qualifier order
        assert(compareTotal("1.1.0", "1.1.0.GA") < 0)
        assert(compareTotal("1.1.0.GA", "1.1.0.Final") < 0)
        assert(compareTotal("1.1.0.Final", "1.1.0.sp") < 0)

        // only ga and final are collapsed, sp is a release of its own
        assert(compare("1.1.0", "1.1.0.sp") < 0)
        assert(compare("1.1.0-SNAPSHOT", "1.1.0.Final") < 0)
      }

      test("semanticOrderStillWins") {
        // the tie-break only kicks in for versions that compareSemantic considers equal
        assert(compareTotal("1.9", "1.10") < 0)
        assert(compareTotal("1.0-SNAPSHOT", "1.0") < 0)
        assert(compareTotal("1.0.0.0.0.1", "1.0.1") < 0)
      }
    }

    test("isStable") {
      assert(Version("1.2.3").isStable)
      assert(Version("1.2.3-3").isStable)
      assert(!Version("1.2.3-SNAPSHOT").isStable)
      assert(!Version("1.2.3-snapshot").isStable)
      assert(!Version("1.2.3-Snapshot").isStable)
      assert(!Version("1.2.3.SNAPSHOT").isStable)
      assert(!Version("1.2.3-SNAPSHOT+4").isStable)
      assert(!Version("1.2.3-SNAPSHOT.1").isStable)
      assert(!Version("1.2.3-g12eafd3").isStable)
      assert(!Version("1.2.3-M2").isStable)
      assert(!Version("1.2.3-RC1").isStable)
      assert(!Version("9.4.25.v20191220").isStable)

      // release qualifiers, in any case
      assert(Version("3.10.1.Final").isStable)
      assert(Version("3.10.1.FINAL").isStable)
      assert(Version("3.10.1-final").isStable)
      assert(Version("1.2.3.GA").isStable)
      assert(Version("1.2.3-ga").isStable)
      assert(Version("1.2.3.SP").isStable)
      assert(Version("1.2.3.SP1").isStable)
      assert(Version("1.2.3.sp1").isStable)
      assert(Version("1.2.3.SP+4").isStable)
      assert(Version("1.2.3.Final+4").isStable)
      assert(Version("1.2.3_Final").isStable)
      assert(Version("1.2.3.GA1").isStable)

      // release qualifiers along with anything else
      assert(!Version("1.2.3.Final-SNAPSHOT").isStable)
      assert(!Version("1.2.3.final-snapshot").isStable)
      assert(!Version("1.2.3.SP1-RC1").isStable)
      assert(!Version("1.2.3.Final-foo").isStable)
      assert(!Version("1.2.3.Final.x").isStable)
      assert(!Version("1.2.3.Final.max").isStable)
      assert(!Version("1.2.3.GA+a").isStable)
      assert(!Version("1.2.3.GA-!").isStable)
      assert(!Version("1.2.3.GA\u00e9").isStable)
      // lower-cased to "fi\u0307nal" on all platforms
      assert(!Version("1.2.3.F\u0130NAL").isStable)

      // pre-release qualifiers and their abbreviations
      assert(!Version("1.2.3-alpha").isStable)
      assert(!Version("1.2.3a1").isStable)
      assert(!Version("1.2.3-b2").isStable)
      assert(!Version("1.2.3-m1").isStable)
      assert(!Version("1.2.3-CR1").isStable)
      assert(!Version("1.2.3-dev").isStable)
      assert(!Version("1.2.3-pre").isStable)
      assert(!Version("1.2.3.Final-CR1").isStable)

      // other qualifier spellings are plain literals
      assert(!Version("1.2.3.RELEASE").isStable)
      assert(!Version("1.2.3.Rel").isStable)
      assert(!Version("1.2.3.FIN").isStable)
      assert(!Version("1.2.3.G.A").isStable)
      assert(!Version("1.2.3.S.P").isStable)

      // other letters
      assert(!Version("1.2.3.Finale").isStable)
      assert(!Version("1.2.3.a1").isStable)
      assert(!Version("1.2.3.max").isStable)
      assert(!Version("1.2.min").isStable)
      assert(!Version("1.2.x").isStable)
      assert(!Version("1.2.3+Final").isStable)
      assert(!Version("1.2.3+foo").isStable)
      assert(!Version("1.2.3.\u00e9").isStable)
      // no other letter stands for a release qualifier
      val nonAsciiLetters = (128 until 0x10000).map(_.toChar).filter(_.isLetter)
      for {
        qualifier <- Seq("Final", "GA", "SP")
        idx <- qualifier.indices
        c <- nonAsciiLetters
      } {
        val repr = "1.2.3." + qualifier.updated(idx, c)
        assert(!Version(repr).isStable)
      }

      // no leading number
      assert(!Version("Final").isStable)
      assert(!Version("final.1").isStable)
      assert(!Version(".Final").isStable)
      assert(!Version("-Final").isStable)

      // segments longer than 5 chars
      assert(!Version("1.2.3Final").isStable)
      assert(!Version("1.2.3.Final1").isStable)
      assert(!Version("1.2.3.123456").isStable)
      assert(!Version("1.2.3_123456").isStable)
      assert(!Version("1.2.3+123456").isStable)
      assert(!Version("1.2.3.Final+20200101").isStable)
      assert(!Version("1.0.0+3-12345678").isStable)
      assert(!Version("123456").isStable)
      assert(!Version("123456.1").isStable)
      assert(!Version("1..123456").isStable)
      assert(!Version("1.2.3.Final.123456").isStable)

      // segments of at most 5 chars
      assert(Version("12345").isStable)
      assert(Version("12345.12345-12345_12345+12345").isStable)
      assert(Version("1.2.3.Final.12345").isStable)
      assert(Version("1..2--3__4++5").isStable)
      assert(Version("1.2.3.").isStable)
      assert(Version(".12345").isStable)
      assert(Version("").isStable)

      // same as splitting on the separators of the tokenizer, like isStable used to do
      val rnd = new scala.util.Random(42)
      val alphabet = "0123456789.-_+"
      for (_ <- 1 to 10000) {
        val repr     = Seq.fill(rnd.nextInt(16))(alphabet(rnd.nextInt(alphabet.length))).mkString
        val expected = repr.split(Array('.', '-', '_', '+')).forall(_.lengthCompare(5) <= 0)
        assert(Version(repr).isStable == expected)
      }

      // build metadata
      assert(!Version("1.2.3+build").isStable)
      assert(!Version("1.2.3+build.1").isStable)
      assert(!Version("1.2.3+4-g12eafd3").isStable)
      assert(Version("1.2.3+4.5-6").isStable)

      // all the separators of the tokenizer delimit segments
      assert(Version("1_2_3_4").isStable)
      assert(Version("1.2.33+4567").isStable)
      assert(Version("1.2.3_4").isStable)

      // no letters
      assert(Version("").isStable)
      assert(Version("1.2.3+4").isStable)
      assert(Version("1.2.*").isStable)
      assert(Version("1.2.3-!").isStable)
    }

    test("isSnapshot") {
      // SNAPSHOT suffix
      assert(Version("SNAPSHOT").isSnapshot)
      assert(Version("1.2.3-SNAPSHOT").isSnapshot)
      assert(Version("1.2.3.SNAPSHOT").isSnapshot)
      assert(Version("1.2.3-RC1-SNAPSHOT").isSnapshot)
      assert(Version("0.1.0+3-70919203-SNAPSHOT").isSnapshot)

      // timestamped snapshots
      assert(Version("20260101.120000-1").isSnapshot)
      assert(Version("1.2.3-20260101.120000-1").isSnapshot)
      assert(Version("1.2.3-20260101.120000-42").isSnapshot)
      assert(Version("1.2.3-RC1-20260101.120000-1").isSnapshot)

      // non-snapshots
      assert(!Version("").isSnapshot)
      assert(!Version("1.2.3").isSnapshot)
      assert(!Version("1.2.3-RC1").isSnapshot)
      assert(!Version("1.2.3-M1").isSnapshot)
      assert(!Version("1.2.3.Final").isSnapshot)

      // case-sensitive and suffix-only
      assert(!Version("1.2.3-snapshot").isSnapshot)
      assert(!Version("1.2.3-Snapshot").isSnapshot)
      assert(!Version("1.2.3-SNAPSHOT.1").isSnapshot)
      assert(!Version("1.2.3-SNAPSHOT+4").isSnapshot)

      // malformed or non-matching timestamps
      assert(!Version("1.2.3-20260101.120000").isSnapshot)
      assert(!Version("1.2.3-20260101.120000-").isSnapshot)
      assert(!Version("1.2.3-2026010.120000-1").isSnapshot)
      assert(!Version("1.2.3-20260101.12000-1").isSnapshot)
      assert(!Version("1.2.3.20260101.120000-1").isSnapshot)
      assert(!Version("1.2.3-20260101.120000-1-extra").isSnapshot)
      assert(!Version("1.2.3-20260101.120000-1a").isSnapshot)
    }

    // All the examples from
    // https://get-coursier.io/docs/other-version-handling.html#ordering
    test("orderingDocExamples") {
      // "1.0.1 has the same ordering as 1.0-1 (actual separators don't matter)"
      assert(compare("1.0.1", "1.0-1") == 0)

      // "1.0.1 or 1.0.1.0 goes before 1.0.1e (literal e goes after empty / zero items)"
      assert(compare("1.0.1", "1.0.1e") < 0)
      assert(compare("1.0.1.0", "1.0.1e") < 0)

      // "1.0.1e goes before 1.0.1.2 (literal e goes before non-zero numeric item 2)"
      assert(compare("1.0.1e", "1.0.1.2") < 0)

      // "1.1.0 has same ordering as 1.1 (zero or empty items are equivalent)"
      assert(compare("1.1.0", "1.1") == 0)

      // "1.1-alpha goes before 1.1-rc (qualifier alpha before rc)"
      assert(compare("1.1-alpha", "1.1-rc") < 0)

      // "1.1-rc goes before 1.1-final (qualifier rc before final)"
      assert(compare("1.1-rc", "1.1-final") < 0)

      // "1.1 goes before 1.1-final (empty item before qualifier final)" - in the total order.
      // final stands for the absence of a qualifier, so both mean the same version.
      assert(compareTotal("1.1", "1.1-final") < 0)
      assert(compare("1.1", "1.1-final") == 0)

      // "1.1 goes before 1.1a (empty item before literal a)"
      assert(compare("1.1", "1.1a") < 0)

      // "1.1a goes before 1.1-foo (literal item a before literal foo)"
      assert(compare("1.1a", "1.1-foo") < 0)

      // "1.1a is not equivalent to 1.1-alpha, as a is not followed by a digit. On the
      // other hand, 1.1a1 is equivalent to 1.1-alpha-1, and 1.1a-1 is not, as a is
      // followed by -, not by a digit."
      assert(compare("1.1a", "1.1-alpha") != 0)
      assert(compare("1.1a1", "1.1-alpha-1") == 0)
      assert(compare("1.1a-1", "1.1-alpha-1") != 0)

      // "A last rule consists in ignoring any 0 items before a literal. For example:
      // both 1.0-alpha-1 and 1.0.0-alpha-1 go before 1-beta, 1.0-beta, and 1.0.0-beta"
      assert(compare("1.0-alpha-1", "1-beta") < 0)
      assert(compare("1.0-alpha-1", "1.0-beta") < 0)
      assert(compare("1.0-alpha-1", "1.0.0-beta") < 0)
      assert(compare("1.0.0-alpha-1", "1-beta") < 0)
      assert(compare("1.0.0-alpha-1", "1.0-beta") < 0)
      assert(compare("1.0.0-alpha-1", "1.0.0-beta") < 0)
    }

    // "Some literal items have a special meaning. These are, in comparison order: alpha
    // (or a if directly followed by a digit), beta (or b if directly followed by a digit),
    // milestone (or m if directly followed by a digit), cr or rc, snapshot, then the empty
    // item itself, ga, final, sp. They all go before the plain literal items."
    test("orderingDocQualifierList") {
      // that list is the total order - ga and final are equivalent to the empty item for
      // compareSemantic, see the totalOrder tests
      assert(increasingTotal(
        "1-alpha", "1-beta", "1-milestone", "1-rc", "1-snapshot", "1", "1-ga", "1-final",
        "1-sp", "1-zzz", "1-1"
      ))
      // cr and rc are two spellings of the same qualifier, so are m1 and milestone1
      assert(compare("1-cr", "1-rc") == 0)
      assert(compare("1-m1", "1-milestone1") == 0)
      // dev and pre are coursier extensions, they aren't part of the documented list
      assert(compare("1-dev", "1-alpha") < 0)
      assert(compare("1-beta", "1-pre") < 0)
      assert(compare("1-pre", "1-milestone") < 0)
    }

    test("numberNext") {
      assert(Version.Number(0).next == Version.Number(1))
      assert(Version.Number(Int.MaxValue - 1).next == Version.Number(Int.MaxValue))
      assert(Version.BigNumber(BigInt(Int.MaxValue)).next == Version.BigNumber(BigInt(Int.MaxValue) + 1))
      // parsed numbers never get close to Int.MaxValue: 10 digits or more give a BigNumber
      assert(Version("999999999").items == Vector(Version.Number(999999999)))
      assert(Version("2147483647").items == Vector(Version.BigNumber(BigInt(Int.MaxValue))))
      // used to silently wrap around to Int.MinValue
      val overflow = scala.util.Try(Version.Number(Int.MaxValue).next)
      assert(overflow.failed.toOption.exists(_.isInstanceOf[ArithmeticException]))
      val overflow0 = scala.util.Try((Version.Number(Int.MaxValue): Version.Numeric).next)
      assert(overflow0.failed.toOption.exists(_.isInstanceOf[ArithmeticException]))
    }
  }

}
