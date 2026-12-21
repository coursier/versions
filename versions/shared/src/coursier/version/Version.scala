package coursier.version

import coursier.version.internal.Compatibility._

import scala.annotation.nowarn

/**
 *  Used internally by Resolver.
 *
 *  Same kind of ordering as aether-util/src/main/java/org/eclipse/aether/util/version/GenericVersion.java
 */
case class Version(repr: String) extends Ordered[Version] {
  def asString: String = repr
  // Cached parsed items. @volatile ensures safe publication of the computed Vector to
  // other threads, and the field is read only once per call, so that a racy second read
  // can't return null. Concurrent computations are benign (same result, cheap to compute).
  @volatile private var items0: Vector[Version.Item] = null
  def items: Vector[Version.Item] = {
    val cached = items0
    if (cached == null) {
      val computed = Version.items(repr)
      items0 = computed
      computed
    }
    else cached
  }
  /**
   * Total order on versions, consistent with `equals` and `hashCode`.
   *
   * `a.compare(b) == 0` if and only if `a == b`. Versions that are semantically
   * equivalent but spelled differently (`1.0` and `1.0.0`, `1.2` and `1.2+foo`,
   * `1.2+bar` and `1.2+foo`, …) are ordered by their representation, so that
   * sorted collections and hash-based ones agree on which versions are distinct.
   *
   * Use [[compareSemantic]] to compare versions up to that equivalence. This order
   * refines it: whenever `compareSemantic` isn't `0`, `compare` has the same sign.
   */
  def compare(other: Version): Int = {
    if (repr == other.repr) 0 // fast path
    else {
      val semanticCmp = compareSemantic(other)
      if (semanticCmp != 0) semanticCmp
      else {
        // Break ties so that the order is total: versions that differ by release qualifiers
        // (ga and final, which compareSemantic ignores), then by padding, separators, or
        // build metadata, are ordered by their items, then by representation.
        // Items and semantic items only differ for versions having ga or final tags.
        val cmp =
          if ((semanticItems eq items) && (other.semanticItems eq other.items)) 0
          else Version.listCompare(items, other.items)
        if (cmp == 0) repr.compareTo(other.repr)
        else cmp
      }
    }
  }

  /**
   * Compares versions up to the equivalence induced by version parsing.
   *
   * Returns `0` for versions that have the same meaning but different
   * representations, like `1.0` and `1.0.0`, `1.1.0` and `1.1.0.Final`, or
   * `1.2+foo` and `1.2+bar` (Semver § 10: build metadata doesn't take part in
   * precedence).
   *
   * This is *not* consistent with `equals` - it is the order to use to decide
   * whether a version sits in an interval, or whether two versions can be
   * reconciled. Use [[compare]] for sorting or for sorted collections.
   */
  def compareSemantic(other: Version): Int =
    if (repr == other.repr) 0 // fast path
    else Version.listCompare(semanticItems, other.semanticItems)

  // Same caching scheme as items0 above
  @volatile private var semanticItems0: Vector[Version.Item] = null
  private def semanticItems: Vector[Version.Item] = {
    val cached = semanticItems0
    if (cached == null) {
      val computed = Version.semanticItems(items)
      semanticItems0 = computed
      computed
    }
    else cached
  }
  def isEmpty = items.forall(_.isEmpty)

  def withRepr(repr: String): Version =
    copy(repr = repr)

  /**
   * Whether this version is a snapshot version, either ending with `SNAPSHOT` (e.g.
   * `1.2.3-SNAPSHOT`) or carrying a Maven snapshot timestamp (e.g. `1.2.3-20260101.120000-1`).
   */
  def isSnapshot: Boolean =
    repr.endsWith("SNAPSHOT") ||
    (repr.length >= 17 && Version.snapshotTimestamp.pattern.matcher(repr).matches())

  // SNAPSHOT versions, in any case, are unstable as snapshot isn't a release qualifier.
  lazy val isStable: Boolean =
    (!repr.exists(_.isLetter) || lettersAreReleaseQualifiers) &&
    !hasSegmentLongerThan5

  // Whether repr has more than 5 consecutive chars that aren't separators of the tokenizer.
  // Same as repr.split(Array('.', '-', '_', '+')).exists(_.length > 5), without the regex
  // that split builds and compiles on each call.
  private def hasSegmentLongerThan5: Boolean = {
    var run = 0
    var i = 0
    while (i < repr.length) {
      val c = repr.charAt(i)
      if (c == '.' || c == '-' || c == '_' || c == '+')
        run = 0
      else {
        run += 1
        if (run > 5)
          return true
      }
      i += 1
    }
    false
  }

  // Whether the letters of this version all come from the release qualifiers following its
  // leading number, like the Final of 3.10.1.Final.
  private def lettersAreReleaseQualifiers: Boolean =
    // checked on repr, as the tokenizer adds a leading 0 item to versions like .Final
    repr.headOption.exists(_.isDigit) &&
    items.forall {
      case _: Version.Numeric => true
      case t: Version.Tag => t.isQualifier && t.level > Version.Tag.emptyLevel
      case m: Version.BuildMetadata => !m.value.exists(_.isLetter)
      case _ => false
    }

  override lazy val hashCode = repr.hashCode()
}

object Version {

  private val snapshotTimestamp = "(.*-)?[0-9]{8}\\.[0-9]{6}-[0-9]+".r

  private val zero0 = Version("")

  def zero: Version = zero0

  sealed abstract class Item extends Ordered[Item] {
    def compare(other: Item): Int =
      (this, other) match {
        case (a: Number, b: Number) => a.value.compare(b.value)
        case (a: BigNumber, b: BigNumber) => a.value.compare(b.value)
        case (a: Number, b: BigNumber) => -b.value.compare(a.value)
        case (a: BigNumber, b: Number) => a.value.compare(b.value)
        case (a: Tag, b: Tag) => a.compareTag(b)
        // The empty tag, which ga and final become in semantic items, is equivalent to the
        // empty item wherever it sits, like it is at the end of a version. Otherwise, it would
        // go before a zero in the middle of a version, and comparisons wouldn't be transitive:
        // 1.final. <= 1-0 <= 1final.final, but 1.final. > 1final.final.
        case (a: Tag, b: Numeric) if a.level == Tag.emptyLevel => -b.compareToEmpty
        case (a: Numeric, b: Tag) if b.level == Tag.emptyLevel => a.compareToEmpty
        case _ =>
          val rel0 = compareToEmpty
          val rel1 = other.compareToEmpty

          if (rel0 == rel1) order.compare(other.order)
          else rel0.compare(rel1)
      }

    final def isNumber: Boolean =
      this match {
        case _: Numeric => true
        case _ => false
      }

    def order: Int
    def isEmpty: Boolean = compareToEmpty == 0
    def compareToEmpty: Int = 1
  }

  sealed abstract class Numeric extends Item {
    def repr: String
    def next: Numeric
  }
  case class Number(value: Int) extends Numeric {
    val order = 0

    /**
     * The number following this one
     *
     * Throws an `ArithmeticException` if `value` is `Int.MaxValue`, as the next number
     * cannot be represented as a [[Number]]. Note that numbers parsed from version strings are
     * always far below that limit (numbers with 10 digits or more are parsed as [[BigNumber]]).
     */
    def next: Number =
      if (value == Int.MaxValue)
        throw new ArithmeticException(s"Cannot compute the number following $value (Int overflow)")
      else
        Number(value + 1)
    def repr: String = value.toString
    override def compareToEmpty = value.compare(0)
    def withValue(value: Int): Number =
      copy(value = value)
  }
  case class BigNumber(value: BigInt) extends Numeric {
    val order = 0
    def next: BigNumber = BigNumber(value + 1)
    def repr: String = value.toString
    override def compareToEmpty = value.compare(0)
    def withValue(value: BigInt): BigNumber =
      copy(value = value)
  }

  /**
   * Tags represent the literal items of a version, like the prerelease tags typically
   * appearing after - for SemVer compatible versions.
   *
   * A tag is either a qualifier, when its value has a special meaning (see [[Tag.level]]),
   * or a plain literal. Qualifiers are ordered by level, some of them before the empty item
   * and some after it, and plain literals go after all of them, ordered lexicographically.
   */
  case class Tag(value: String) extends Item {
    val order = -1
    lazy val level: Int =
      value match {
        case "dev"       => Tag.devLevel
        case "alpha"     => Tag.alphaLevel
        case "beta"      => Tag.betaLevel
        case "pre"       => Tag.preLevel
        case "milestone" => Tag.milestoneLevel
        case "rc" | "cr" => Tag.rcLevel
        case "snapshot"  => Tag.snapshotLevel
        case ""          => Tag.emptyLevel
        case "ga"        => Tag.gaLevel
        case "final"     => Tag.finalLevel
        case "sp"        => Tag.spLevel
        case _           => Tag.otherLevel
      }

    /** Whether this tag is a qualifier, rather than a plain literal item. */
    def isQualifier: Boolean = level != Tag.otherLevel

    override def compareToEmpty = level.compare(0)
    def isPreRelease: Boolean = level < Tag.emptyLevel

    /**
     * Whether this tag stands for the absence of a qualifier, like the `Final` of
     * `3.10.1.Final` or the `GA` of `1.2.3.GA`.
     *
     * [[Version.compare]] orders those after the empty item, so that no two versions compare
     * equal, while [[Version.compareSemantic]] treats them as the empty item.
     */
    def isReleaseEquivalent: Boolean =
      level == Tag.emptyLevel || level == Tag.gaLevel || level == Tag.finalLevel
    def compareTag(other: Tag): Int = {
      val levelComp = level.compare(other.level)
      if (levelComp == 0 && level == Tag.otherLevel) value.compareToIgnoreCase(other.value)
      else levelComp
    }
    def withValue(value: String): Tag =
      copy(value = value)
  }

  object Tag {
    // Qualifiers, in order. Those below emptyLevel denote pre-releases, those above it
    // denote releases. Unlike Maven, ga and final are distinct, and distinct from the empty
    // item, so that no two of them compare equal and sorting versions stays deterministic.
    // dev and pre aren't part of the documented ordering, they are kept as extensions,
    // below alpha for dev, and between beta and milestone for pre.
    private[version] val devLevel       = -7
    private[version] val alphaLevel     = -6
    private[version] val betaLevel      = -5
    private[version] val preLevel       = -4
    private[version] val milestoneLevel = -3
    private[version] val rcLevel        = -2
    private[version] val snapshotLevel  = -1
    // An empty tag is the only one equivalent to the empty item.
    private[version] val emptyLevel     = 0
    private[version] val gaLevel        = 1
    private[version] val finalLevel     = 2
    private[version] val spLevel        = 3
    // Plain literal items sort after all the qualifiers, and before non-zero numeric items.
    private[version] val otherLevel     = 4

    // alpha, beta and milestone can be abbreviated to their initial, but only when that
    // initial is directly followed by a digit: 1.1a1 is equivalent to 1.1-alpha-1, while
    // 1.1a and 1.1a-1 have a plain literal a in them.
    private[version] def expandAbbreviation(value: String, followedByDigit: Boolean): String =
      if (followedByDigit)
        value match {
          case "a" => "alpha"
          case "b" => "beta"
          case "m" => "milestone"
          case _   => value
        }
      else value
  }
  case class BuildMetadata(value: String) extends Item {
    val order = 1
    override def compareToEmpty = 0
    def withValue(value: String): BuildMetadata =
      copy(value = value)
  }

  case object Min extends Item {
    val order = -8
    override def compareToEmpty = -1
  }
  case object Max extends Item {
    val order = 8
  }

  val empty = Number(0)

  object Tokenizer {
    sealed abstract class Separator
    case object Dot extends Separator
    case object Hyphen extends Separator
    case object Underscore extends Separator
    case object Plus extends Separator
    case object None extends Separator

    // Returns a Stream, deprecated since Scala 2.13. Kept as is for source and binary
    // compatibility (changing it to LazyList would break both, and LazyList doesn't exist
    // in Scala 2.12). Not deprecated itself, as there's no public alternative to it.
    @nowarn("cat=deprecation")
    def apply(str: String): (Item, Stream[(Separator, Item)]) = {
      def helper(idx: Int): Stream[(Separator, Item)] =
        if (idx >= str.length) Stream()
        else {
          val token = nextToken(str, idx)
          (token.separator, token.item) #:: helper(token.end)
        }

      val first = firstToken(str)
      (first.item, helper(first.end))
    }

    // An item, the separator before it, and the index in the input where parsing resumes.
    private[version] final class Token(val separator: Separator, val item: Item, val end: Int)

    private[version] def firstToken(str: String): Token =
      parseItem(str, 0, None)

    // idx must be a valid index of str
    private[version] def nextToken(str: String, idx: Int): Token =
      parseSeparator(str.charAt(idx)) match {
        case Plus => new Token(Plus, BuildMetadata(str.substring(idx + 1)), str.length)
        case None => parseItem(str, idx, None)
        case sep  => parseItem(str, idx + 1, sep)
      }

    private def parseSeparator(c: Char): Separator =
      c match {
        case '.' => Dot
        case '-' => Hyphen
        case '_' => Underscore
        case '+' => Plus
        case _ => None
      }

    private def parseItem(str: String, start: Int, prev: Separator): Token = {
      val len = str.length
      if (start >= len) new Token(prev, empty, start)
      else {
        val c = str.charAt(start)
        var end = start + 1
        // isDigit accepts any Unicode decimal digit (Arabic-Indic, fullwidth, …), not only
        // ASCII ones: they're parsed as numbers, consistently across JVM, JS and Native
        if (c.isDigit) {
          while (end < len && str.charAt(end).isDigit)
            end += 1

          val digits0 = str.substring(start, end)
          val item =
            if (digits0.length >= 10) BigNumber(BigInt(digits0))
            else Number(digits0.toInt)

          new Token(prev, item, end)
        } else if (c.letter) {
          while (end < len && str.charAt(end).letter)
            end += 1

          val letters0 = toLowerCase(str.substring(start, end))
          val item = letters0 match {
            case "x" if prev == Dot => Max
            case "min" => Min
            case "max" => Max
            case _     => Tag(Tag.expandAbbreviation(letters0, end < len && str.charAt(end).isDigit))
          }
          new Token(prev, item, end)
        } else
          (prev, parseSeparator(c)) match {
            case (_, None) =>
              while (end < len && !str.charAt(end).letterOrDigit && parseSeparator(str.charAt(end)) == None)
                end += 1

              val item = toLowerCase(str.substring(start, end))
              // treat .* as .max
              if (prev == Dot && item == "*") new Token(prev, Max, end)
              else new Token(prev, Tag(item), end)
            // treat .+ as .max
            case (Dot, Plus) => new Token(prev, Max, start)
            case _           => new Token(prev, empty, start)
          }
      }
    }
  }

  def isNumeric(item: Item) = item match { case _: Numeric => true; case _ => false }
  private def isNumericOrMinMax(item: Item): Boolean =
    item match {
      case _: Numeric | Min | Max => true
      case _ => false
    }
  def isBuildMetadata(item: Item) = item match { case _: BuildMetadata => true; case _ => false }

  def items(repr: String): Vector[Item] = {
    val b = Vector.newBuilder[Item]
    var token = Tokenizer.firstToken(repr)
    b += token.item
    while (token.end < repr.length) {
      token = Tokenizer.nextToken(repr, token.end)
      b += token.item
    }
    b.result()
  }

  private val emptyTag = Tag("")

  /**
   * Replaces the tags that stand for the absence of a qualifier - `ga` and `final` - by the
   * empty tag, so that `1.1.0`, `1.1.0.GA` and `1.1.0.Final` compare equal.
   *
   * Those tags are ordered right after the empty item, and nothing else sits between them, so
   * that collapsing them keeps the order of everything else unchanged. The empty tag compares
   * equal to the empty item wherever it sits (see [[Item.compare]]), but it isn't numeric, so
   * that it still ends the numeric prefix versions are padded to: `1-ga-1` is padded to
   * `1-0-0-ga-1` against `1-0-1`, and goes before it.
   *
   * Returns `items` itself when none of them is such a tag.
   */
  private def semanticItems(items: Vector[Item]): Vector[Item] = {
    def isReleaseEquivalent(item: Item): Boolean =
      item match {
        case t: Tag => t.isReleaseEquivalent
        case _ => false
      }
    if (items.exists(isReleaseEquivalent))
      items.map(item => if (isReleaseEquivalent(item)) emptyTag else item)
    else items
  }

  // before comparing two versions pad the number parts to the equal number of digits
  // for example, 1-ga, and 1.0.0 comparison will be adjusted first to 1.0.0-ga and 1.0.0.
  def listCompare(first0: Vector[Item], second0: Vector[Item]): Int = {
    // Semver § 10: two versions that differ only in the build metadata, have the same precedence.
    // Most versions have no build metadata: don't copy them in that case.
    def withoutBuildMetadata(items: Vector[Item]): Vector[Item] =
      if (items.exists(isBuildMetadata)) items.filterNot(isBuildMetadata)
      else items
    val first = withoutBuildMetadata(first0)
    val second = withoutBuildMetadata(second0)

    // The shorter numeric prefix is padded with empty items up to the length of the longer one.
    // Padding is virtual (see listCompare0), so that nothing gets allocated here.
    val num1 = first.segmentLength(isNumericOrMinMax, 0)
    val num2 = second.segmentLength(isNumericOrMinMax, 0)
    val num = math.max(num1, num2)
    listCompare0(first, num1, num - num1, second, num2, num - num2)
  }

  /**
   * Compares `first` and `second`, as if `firstPad` (resp. `secondPad`) empty items were inserted
   * in `first` (resp. `second`) at index `firstNum` (resp. `secondNum`).
   */
  private def listCompare0(
    first: Vector[Item],
    firstNum: Int,
    firstPad: Int,
    second: Vector[Item],
    secondNum: Int,
    secondPad: Int
  ): Int = {
    def itemAt(items: Vector[Item], num: Int, pad: Int, idx: Int): Item =
      if (idx < num) items(idx)
      else if (idx < num + pad) empty
      else items(idx - pad)
    def firstAt(idx: Int): Item = itemAt(first, firstNum, firstPad, idx)
    def secondAt(idx: Int): Item = itemAt(second, secondNum, secondPad, idx)

    val firstLen = first.length + firstPad
    val secondLen = second.length + secondPad
    val commonLen = math.min(firstLen, secondLen)

    var idx = 0
    var rel = 0
    while (rel == 0 && idx < commonLen) {
      rel = firstAt(idx).compare(secondAt(idx))
      idx += 1
    }

    if (rel != 0) rel
    else if (idx < secondLen) {
      while (idx < secondLen && secondAt(idx).isEmpty) idx += 1
      if (idx < secondLen) -secondAt(idx).compareToEmpty else 0
    } else {
      while (idx < firstLen && firstAt(idx).isEmpty) idx += 1
      if (idx < firstLen) firstAt(idx).compareToEmpty else 0
    }
  }

}
