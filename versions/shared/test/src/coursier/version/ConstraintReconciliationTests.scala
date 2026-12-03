package coursier.version

import utest._

import scala.util.Try

object ConstraintReconciliationTests extends TestSuite {

  val tests = Tests {
    test("parse") {
      assert(ConstraintReconciliation("default") == Some(ConstraintReconciliation.Default))
      assert(ConstraintReconciliation("relaxed") == Some(ConstraintReconciliation.Relaxed))
      assert(ConstraintReconciliation("strict") == Some(ConstraintReconciliation.Strict))
      assert(ConstraintReconciliation("foo").isEmpty)
    }

    test("semver") {
      // Unlike VersionCompatibility("semver"), which throws as "semver" is ambiguous there,
      // "semver" is a valid, non-ambiguous, constraint reconciliation
      assert(ConstraintReconciliation("semver") == Some(ConstraintReconciliation.SemVer))
      assert(Try(VersionCompatibility("semver")).isFailure)
      // there are no early-semver / semver-spec reconciliations
      assert(ConstraintReconciliation("early-semver").isEmpty)
      assert(ConstraintReconciliation("semver-spec").isEmpty)
    }

    test("fromCompatibility") {
      assert(ConstraintReconciliation(VersionCompatibility.Always) == ConstraintReconciliation.Relaxed)
      // semantic versioning compatibilities don't map to ConstraintReconciliation.SemVer
      assert(ConstraintReconciliation(VersionCompatibility.EarlySemVer) == ConstraintReconciliation.Default)
      assert(ConstraintReconciliation(VersionCompatibility.SemVerSpec) == ConstraintReconciliation.Default)
      assert(ConstraintReconciliation(VersionCompatibility.Strict) == ConstraintReconciliation.Default)
      assert(ConstraintReconciliation(VersionCompatibility.PackVer) == ConstraintReconciliation.Default)
      assert(ConstraintReconciliation(VersionCompatibility.Default) == ConstraintReconciliation.Default)
    }

    test("strictAndSemVerBehaveLikeDefault") {
      val overlapping = Seq(VersionConstraint("[1.0,2.0)"), VersionConstraint("1.2"))
      val conflicting = Seq(VersionConstraint("[1.0,1.1)"), VersionConstraint("[1.2,1.3)"))
      for (input <- Seq(overlapping, conflicting)) {
        val expected = ConstraintReconciliation.Default.reconcile(input)
        assert(ConstraintReconciliation.SemVer.reconcile(input) == expected)
        assert(ConstraintReconciliation.Strict.reconcile(input) == expected)
      }
      assert(ConstraintReconciliation.SemVer.reconcile(conflicting).isEmpty)
    }
  }
}
