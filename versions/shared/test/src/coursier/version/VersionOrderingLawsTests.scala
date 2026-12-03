package coursier.version

import utest._

import scala.util.Random

/**
 * Seeded property tests for the laws [[Version]], [[VersionInterval]] and [[VersionConstraint]]
 * ordering should follow. Random pairs and triples of unrelated versions mostly differ by their
 * very first item, so the triples here share a prefix, for their differences to sit deeper.
 */
object VersionOrderingLawsTests extends TestSuite {

  private val seed = 20261031L

  private val parts = Vector(
    "0", "1", "2", "10", "a", "b", "alpha", "beta", "rc", "m", "final", "ga", "sp", "snapshot",
    "dev", "pre", "foo", "x", "min", "max", "*", "00", "0000000001", "2147483648", ""
  )
  private val separators = Vector(".", "-", "_", "+", "")

  private val poolSize = 250
  private val tripleCount = 10000
  private val shuffleCount = 50
  private val intervalCount = 10000
  private val mergeCount = 5000

  private def pick[T](rnd: Random, values: Vector[T]): T =
    values(rnd.nextInt(values.length))

  private def genRepr(rnd: Random, maxParts: Int): String = {
    val b = new StringBuilder(pick(rnd, parts))
    for (_ <- 1 until (1 + rnd.nextInt(maxParts))) {
      b ++= pick(rnd, separators)
      b ++= pick(rnd, parts)
    }
    b.result()
  }

  private def genVersion(rnd: Random, maxParts: Int = 5): Version =
    Version(genRepr(rnd, maxParts))

  // merge keeps the first of two equivalent bounds, like 1.0 and 1.0.0, so that the bounds it
  // gives can be spelled differently depending on the order of its inputs
  private def sameBound(a: Option[Version], b: Option[Version]): Boolean =
    (a, b) match {
      case (Some(a0), Some(b0)) => a0.compareSemantic(b0) == 0
      case (None, None) => true
      case _ => false
    }

  private def sameInterval(a: VersionInterval, b: VersionInterval): Boolean =
    sameBound(a.from, b.from) && sameBound(a.to, b.to) &&
      a.fromIncluded == b.fromIncluded && a.toIncluded == b.toIncluded

  private def genRelated(rnd: Random, prefix: String): Version =
    if (rnd.nextInt(8) == 0) Version(prefix)
    else Version(prefix + pick(rnd, separators) + genRepr(rnd, 3))

  private def pool(rnd: Random): Vector[Version] =
    Vector.fill(poolSize)(genVersion(rnd)).distinct

  private def pairs(rnd: Random): Iterator[(Version, Version)] = {
    val versions = pool(rnd)
    for (a <- versions.iterator; b <- versions.iterator) yield (a, b)
  }

  private def triples(rnd: Random): Iterator[(Version, Version, Version)] =
    Iterator.fill(tripleCount) {
      val prefix = genRepr(rnd, 3)
      (genRelated(rnd, prefix), genRelated(rnd, prefix), genRelated(rnd, prefix))
    }

  // Each violation names the offending versions. Stops at the first few of them.
  private def checkLaw[T](cases: Iterator[T])(violation: T => Option[String]): Unit = {
    val violations = cases.flatMap(c => violation(c).iterator).take(20).toVector
    assert(violations.isEmpty)
  }

  private def show(versions: Version*): String =
    versions.map(v => "\"" + v.repr + "\"").mkString(", ")

  private def transitivityViolation(
    a: Version,
    b: Version,
    c: Version,
    name: String
  )(cmp: (Version, Version) => Int): Option[String] = {
    // whichever way the three versions are given
    val orders = Seq((a, b, c), (a, c, b), (b, a, c), (b, c, a), (c, a, b), (c, b, a))
    orders.collectFirst {
      case (x, y, z) if cmp(x, y) <= 0 && cmp(y, z) <= 0 && cmp(x, z) > 0 =>
        s"$name: ${show(x, y, z)} are ordered, but not their ends"
      case (x, y, z) if cmp(x, y) == 0 && cmp(y, z) == 0 && cmp(x, z) != 0 =>
        s"$name: ${show(x, y, z)} are equivalent in a row, but not their ends"
    }
  }

  private def genInterval(rnd: Random): VersionInterval =
    genInterval(rnd, genRepr(rnd, 2))

  private def genInterval(rnd: Random, prefix: String): VersionInterval = {
    def bound() =
      if (rnd.nextInt(5) == 0) None
      else Some(genRelated(rnd, prefix))
    val (from, to) = (bound(), bound()) match {
      case (Some(a), Some(b)) if a.compareSemantic(b) > 0 => (Some(b), Some(a))
      case other => other
    }
    VersionInterval(from, to, from.nonEmpty && rnd.nextBoolean(), to.nonEmpty && rnd.nextBoolean())
  }

  private val latests = Vector("latest.integration", "latest.release", "latest.stable", "RELEASE", "LATEST")

  // Intervals with no empty-version bounds (these render like missing bounds, so that their
  // content can't be told from their string representation), whose lower bound, when there's
  // one, is often exactly the prefix
  private def genConstraintInterval(rnd: Random, prefix: String): VersionInterval = {
    val itv = genInterval(rnd, prefix)
    val from =
      if (itv.from.nonEmpty && rnd.nextBoolean()) Some(Version(prefix))
      else itv.from
    val from0 = from.filter(_.repr.nonEmpty)
    val to0 = itv.to.filter(_.repr.nonEmpty)
    VersionInterval(from0, to0, itv.fromIncluded && from0.nonEmpty, itv.toIncluded && to0.nonEmpty)
  }

  // Constraints, either parsed or built with VersionConstraint.from, around a prefix
  private def genConstraint(rnd: Random, prefix: String): VersionConstraint =
    rnd.nextInt(5) match {
      case 0 => VersionConstraint(pick(rnd, latests))
      case 1 => VersionConstraint(genRelated(rnd, prefix).repr)
      case 2 => VersionConstraint(genConstraintInterval(rnd, prefix).repr)
      case _ =>
        val itv = genConstraintInterval(rnd, prefix)
        val preferred = Some(genRelated(rnd, prefix)).filter(_ => rnd.nextBoolean())
        val latest = Latest(pick(rnd, latests)).filter(_ => rnd.nextBoolean())
        VersionConstraint.from(itv, preferred, latest)
    }

  // Groups of constraints around the same prefix, for many of them to share their preferred
  // version or lower bound, and be told apart by the tie-breakers of compare
  private def constraintGroup(rnd: Random, size: Int): Vector[VersionConstraint] = {
    val prefix = genRepr(rnd, 2)
    Vector.fill(size)(genConstraint(rnd, prefix))
  }

  private def constraintPairs(rnd: Random): Iterator[(VersionConstraint, VersionConstraint)] = {
    val constraints = Vector.fill(poolSize / 5)(constraintGroup(rnd, 5)).flatten
    for (a <- constraints.iterator; b <- constraints.iterator) yield (a, b)
  }

  private def constraintTriples(
    rnd: Random
  ): Iterator[(VersionConstraint, VersionConstraint, VersionConstraint)] =
    Iterator.fill(tripleCount) {
      constraintGroup(rnd, 3) match {
        case Vector(a, b, c) => (a, b, c)
      }
    }

  private def showConstraints(constraints: VersionConstraint*): String =
    constraints.map(c => "\"" + c.asString + "\"").mkString(", ")

  val tests = Tests {

    test("compare") {
      test("reflexivity") {
        checkLaw(pool(new Random(seed)).iterator) { a =>
          if (a.compare(Version(a.repr)) == 0) None
          else Some(s"${show(a)} differs from itself")
        }
      }
      test("antisymmetry") {
        checkLaw(pairs(new Random(seed))) {
          case (a, b) =>
            if (Integer.signum(a.compare(b)) == -Integer.signum(b.compare(a))) None
            else Some(s"${show(a, b)}: ${a.compare(b)} one way, ${b.compare(a)} the other")
        }
      }
      test("transitivity") {
        checkLaw(triples(new Random(seed))) {
          case (a, b, c) => transitivityViolation(a, b, c, "compare")(_.compare(_))
        }
      }
      test("consistentWithEquals") {
        checkLaw(pairs(new Random(seed))) {
          case (a, b) =>
            if ((a.compare(b) == 0) == (a == b)) None
            else Some(s"${show(a, b)}: compare gives ${a.compare(b)}, == gives ${a == b}")
        }
      }
    }

    test("constraintCompare") {
      test("reflexivity") {
        checkLaw(constraintPairs(new Random(seed)).map(_._1)) { a =>
          val b = a match {
            case l: VersionConstraint.Lazy  => VersionConstraint(l.asString)
            case e: VersionConstraint.Eager => e.copy()
          }
          if (a.compare(b) == 0) None
          else Some(s"${showConstraints(a)} differs from itself")
        }
      }
      test("antisymmetry") {
        checkLaw(constraintPairs(new Random(seed))) {
          case (a, b) =>
            if (Integer.signum(a.compare(b)) == -Integer.signum(b.compare(a))) None
            else
              Some(s"${showConstraints(a, b)}: ${a.compare(b)} one way, ${b.compare(a)} the other")
        }
      }
      test("transitivity") {
        checkLaw(constraintTriples(new Random(seed))) {
          case (a, b, c) =>
            val orders = Seq((a, b, c), (a, c, b), (b, a, c), (b, c, a), (c, a, b), (c, b, a))
            orders.collectFirst {
              case (x, y, z) if x.compare(y) <= 0 && y.compare(z) <= 0 && x.compare(z) > 0 =>
                s"${showConstraints(x, y, z)} are ordered, but not their ends"
            }
        }
      }
      test("consistentWithEquals") {
        checkLaw(constraintPairs(new Random(seed))) {
          case (a, b) =>
            if ((a.compare(b) == 0) == (a == b)) None
            else
              Some(s"${showConstraints(a, b)}: compare gives ${a.compare(b)}, == gives ${a == b}")
        }
      }
      test("sorted") {
        val rnd = new Random(seed)
        val constraints = Vector.fill(poolSize / 5)(constraintGroup(rnd, 5)).flatten.distinct
        val expected = constraints.sorted.map(_.asString)
        checkLaw(Iterator.fill(shuffleCount)(rnd.shuffle(constraints))) { shuffled =>
          val sorted = shuffled.sorted.map(_.asString)
          if (sorted == expected) None
          else Some(s"sorting ${shuffled.map(_.asString)} gives $sorted, not $expected")
        }
      }
    }

    test("compareSemantic") {
      test("antisymmetry") {
        checkLaw(pairs(new Random(seed))) {
          case (a, b) =>
            val (ab, ba) = (a.compareSemantic(b), b.compareSemantic(a))
            if (Integer.signum(ab) == -Integer.signum(ba)) None
            else Some(s"${show(a, b)}: $ab one way, $ba the other")
        }
      }
      test("transitivity") {
        checkLaw(triples(new Random(seed))) {
          case (a, b, c) =>
            transitivityViolation(a, b, c, "compareSemantic")(_.compareSemantic(_))
        }
      }
    }

    test("compareRefinesCompareSemantic") {
      def violation(a: Version, b: Version) = {
        val (total, semantic) = (a.compare(b), a.compareSemantic(b))
        if (semantic == 0 || Integer.signum(total) == Integer.signum(semantic)) None
        else Some(s"${show(a, b)}: compare gives $total, compareSemantic gives $semantic")
      }
      test("unrelated") {
        checkLaw(pairs(new Random(seed))) { case (a, b) => violation(a, b) }
      }
      test("related") {
        checkLaw(triples(new Random(seed))) { case (a, b, _) => violation(a, b) }
      }
    }

    test("hashCode") {
      checkLaw(pairs(new Random(seed))) {
        case (a, b) =>
          if (a != b || a.hashCode == b.hashCode) None
          else Some(s"${show(a, b)} are equal, but their hash codes aren't")
      }
      checkLaw(pool(new Random(seed)).iterator) { a =>
        val b = Version(a.repr)
        if (a == b && a.hashCode == b.hashCode) None
        else Some(s"${show(a)} isn't equal to a copy of itself, or has a different hash code")
      }
    }

    test("sorted") {
      val rnd = new Random(seed)
      val versions = pool(rnd)
      val expected = versions.sorted.map(_.repr)
      checkLaw(Iterator.fill(shuffleCount)(rnd.shuffle(versions))) { shuffled =>
        val sorted = shuffled.sorted.map(_.repr)
        if (sorted == expected) None
        else
          Some(
            s"sorting ${shuffled.map(_.repr)} gives $sorted, " +
              s"differing at ${sorted.zip(expected).filter(t => t._1 != t._2).take(2)}"
          )
      }
    }

    test("intervalContains") {
      val rnd = new Random(seed)
      val cases = Iterator.fill(intervalCount)(genInterval(rnd)).map { itv =>
        val version = itv.from.orElse(itv.to).fold(genVersion(rnd))(v => genRelated(rnd, v.repr))
        (itv, version)
      }
      checkLaw(cases) {
        case (itv, v) =>
          val aboveFrom = itv.from.forall { from =>
            val cmp = v.compareSemantic(from)
            cmp > 0 || (cmp == 0 && itv.fromIncluded)
          }
          val belowTo = itv.to.forall { to =>
            val cmp = to.compareSemantic(v)
            cmp > 0 || (cmp == 0 && itv.toIncluded)
          }
          if (itv.contains(v) == (aboveFrom && belowTo)) None
          else Some(s"${itv.repr}.contains(${show(v)}) gives ${itv.contains(v)}")
      }
    }

    test("merge") {
      val rnd = new Random(seed)
      // Empty-version bounds are made more frequent, and some intervals get a twin with their
      // empty-version bounds missing instead, that renders the same way
      def emptied(bound: Option[Version]) =
        if (rnd.nextInt(4) == 0) Some(Version.zero) else bound
      def dropEmpty(bound: Option[Version]) =
        bound.filter(_.repr.nonEmpty)
      val cases = Iterator.fill(mergeCount) {
        val intervals = Vector.fill(2 + rnd.nextInt(3))(genInterval(rnd)).map { itv =>
          val from = emptied(itv.from)
          val to = emptied(itv.to)
          itv.withFrom(from).withTo(to)
            .withFromIncluded(itv.fromIncluded && from.nonEmpty)
            .withToIncluded(itv.toIncluded && to.nonEmpty)
        }
        val twins = intervals.filter(_ => rnd.nextBoolean()).map { itv =>
          val from = dropEmpty(itv.from)
          val to = dropEmpty(itv.to)
          itv.withFrom(from).withTo(to)
            .withFromIncluded(itv.fromIncluded && from.nonEmpty)
            .withToIncluded(itv.toIncluded && to.nonEmpty)
        }
        (intervals ++ twins).map { itv =>
          VersionConstraint.Eager(itv.repr, itv, None, None): VersionConstraint
        }
      }
      checkLaw(cases) { constraints =>
        val shuffled = rnd.shuffle(constraints)
        val first = VersionConstraint.merge(constraints: _*).map(_.interval)
        val second = VersionConstraint.merge(shuffled: _*).map(_.interval)
        val same = (first, second) match {
          case (Some(a), Some(b)) => sameInterval(a, b)
          case (None, None) => true
          case _ => false
        }
        if (same) None
        else
          Some(
            s"merging ${constraints.map(_.asString)} gives ${first.map(_.repr)}, " +
              s"merging ${shuffled.map(_.asString)} gives ${second.map(_.repr)}"
          )
      }
    }
  }
}
