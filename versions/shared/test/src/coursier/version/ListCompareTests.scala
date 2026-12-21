package coursier.version

import utest._

import scala.util.Random

/**
 * Checks that [[Version.listCompare]], which pads numeric prefixes virtually, behaves exactly
 * like the straightforward implementation that builds the padded item lists.
 */
object ListCompareTests extends TestSuite {

  import Version._

  private def isNumericOrMinMax(item: Item): Boolean =
    item match {
      case _: Numeric | Min | Max => true
      case _ => false
    }

  // The implementation of Version.listCompare before padding was made virtual
  private def referenceListCompare(first0: Vector[Item], second0: Vector[Item]): Int = {
    val first = first0.filterNot(isBuildMetadata)
    val second = second0.filterNot(isBuildMetadata)

    def padNum(xs: Vector[Item], original: Int, next: Int): Vector[Item] = {
      val (before, after) = xs.splitAt(original)
      before ++ Vector.fill(next - original)(empty) ++ after
    }
    val num1 = first.segmentLength(isNumericOrMinMax, 0)
    val num2 = second.segmentLength(isNumericOrMinMax, 0)
    val num = math.max(num1, num2)
    compare0(padNum(first, num1, num), padNum(second, num2, num), 0)
  }

  @annotation.tailrec
  private def compare0(first: Vector[Item], second: Vector[Item], idx: Int): Int = {
    val firstDone = idx >= first.length
    val secondDone = idx >= second.length
    if (firstDone && secondDone) 0
    else if (firstDone) {
      var i = idx
      while (i < second.length && second(i).isEmpty) i += 1
      if (i < second.length) -second(i).compareToEmpty else 0
    } else if (secondDone) {
      var i = idx
      while (i < first.length && first(i).isEmpty) i += 1
      if (i < first.length) first(i).compareToEmpty else 0
    } else {
      val rel = first(idx).compare(second(idx))
      if (rel == 0) compare0(first, second, idx + 1)
      else rel
    }
  }

  private def check(first: Vector[Item], second: Vector[Item]): Unit = {
    val expected = referenceListCompare(first, second)
    val obtained = listCompare(first, second)
    assert(Integer.signum(obtained) == Integer.signum(expected))
  }

  private val parts = Vector(
    "0", "1", "2", "10", "a", "alpha", "rc", "final", "ga", "sp", "snapshot", "min", "max", "*",
    "00", "foo", ""
  )
  private val separators = Vector(".", "-", "_", "+", "")

  private def genRepr(rnd: Random): String = {
    val b = new StringBuilder(parts(rnd.nextInt(parts.length)))
    for (_ <- 0 until rnd.nextInt(6)) {
      b ++= separators(rnd.nextInt(separators.length))
      b ++= parts(rnd.nextInt(parts.length))
    }
    b.result()
  }

  val tests = Tests {

    test("padding") {
      val cases = Seq(
        "1" -> "1.0.0",
        "1-ga" -> "1.0.0",
        "1-ga-1" -> "1-0-1",
        "1.0-rc" -> "1.0.0",
        "1.0-sp" -> "1.0.0",
        "1.0.1" -> "1-a",
        "1.max" -> "1.0.0",
        "1.min" -> "1.0.0.1",
        "1.2" -> "1.2-0-0-a",
        "" -> "0.0-a",
        "a" -> "0-a"
      )
      for ((a, b) <- cases) {
        val va = Version(a)
        val vb = Version(b)
        check(va.items, vb.items)
        check(vb.items, va.items)
      }
      assert(Version("1").compareSemantic(Version("1.0.0")) == 0)
      assert(Version("1-ga").compareSemantic(Version("1.0.0")) == 0)
      assert(Version("1-ga-1").compareSemantic(Version("1-0-1")) < 0)
    }

    test("buildMetadataAnywhere") {
      // listCompare is public, and accepts any item list, with build metadata not only last
      val withMeta = Vector[Item](Number(1), BuildMetadata("x"), Number(2), Tag("rc"))
      val without = Vector[Item](Number(1), Number(2), Tag("rc"))
      assert(listCompare(withMeta, without) == 0)
      assert(listCompare(without, withMeta) == 0)
      check(withMeta, Vector[Item](Number(1), Number(2), Number(0), Tag("rc")))
      check(Vector[Item](BuildMetadata("a")), Vector.empty)
    }

    test("random") {
      val rnd = new Random(20261203L)
      val versions = Vector.fill(400)(Version(genRepr(rnd)))
      for (a <- versions; b <- versions) {
        check(a.items, b.items)
        assert(Integer.signum(a.compareSemantic(b)) == Integer.signum(-b.compareSemantic(a)))
      }
    }

    test("randomItems") {
      // arbitrary item lists, like the ones that can be passed to the public listCompare:
      // empty tags, build metadata anywhere, min / max in the middle of numbers
      val rnd = new Random(20261204L)
      val itemPool = Vector[Item](
        Number(0), Number(1), Number(2), Tag(""), Tag("a"), Tag("rc"), Tag("sp"), Tag("snapshot"),
        Min, Max, BuildMetadata("x"), BigNumber(BigInt("2147483648"))
      )
      def genItems(): Vector[Item] =
        Vector.fill(rnd.nextInt(7))(itemPool(rnd.nextInt(itemPool.length)))
      val lists = Vector.fill(500)(genItems())
      for (a <- lists; b <- lists)
        check(a, b)
    }
  }
}
