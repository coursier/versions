package coursier.version

import scala.annotation.tailrec

/**
 * A version constraint, like `1.2`, `[1.0,2.0)` or `latest.release`
 *
 * Constraints are equal, and share their hash code, when their string representations
 * ([[asString]]) are, whatever their content. That keeps parsed constraints lazy, but means
 * that constraints built in code with a string representation that doesn't match their content
 * (with [[VersionConstraint.Eager]] methods like `withLatest`, for instance) are equal to
 * constraints with the same string but a different content.
 */
sealed abstract class VersionConstraint extends Product with Serializable with Ordered[VersionConstraint] {
  def asString: String
  def interval: VersionInterval

  /**
   * Preferred version, if any
   */
  def preferred: Option[Version]

  def latest: Option[Latest]

  /**
   * A string representation of this constraint, generated from its content
   *
   * Constraints combining an interval, a preferred version, or a latest value, like those
   * [[VersionConstraint.merge]] can return, are rendered like `[1.2,1.4)&1.3` or
   * `1.3;latest.release`. These are meant to be displayed only: they can't be parsed back.
   */
  def generateString: String =
    VersionConstraint.generateString(interval, preferred, latest)

  private lazy val compareKey = preferred.orElse(interval.from).getOrElse(Version.zero)

  /**
   * Orders constraints by their preferred version, or their interval's lower bound if they have
   * no preferred version
   *
   * Constraints sharing that key are then ordered by their interval's upper bound (no upper bound
   * coming last), by whether that bound is included, by their latest value (none coming first),
   * and finally by their string representation. This makes this a total order, consistent with
   * `equals` (which compares string representations) for constraints whose content is the one
   * of their string representation, like parsed constraints. Without these tie-breakers,
   * distinct constraints like `[1.0,2.0)` and `[1.0,3.0)` would be equivalent, and only one of
   * them would be kept in sorted sets or maps.
   */
  def compare(other: VersionConstraint): Int = {
    val keyCmp = compareKey.compareSemantic(other.compareKey)
    if (keyCmp != 0) keyCmp
    else {
      val toCmp = (interval.to, other.interval.to) match {
        case (Some(a), Some(b)) => a.compareSemantic(b)
        case (Some(_), None)    => -1
        case (None, Some(_))    => 1
        case (None, None)       => 0
      }
      if (toCmp != 0) toCmp
      else {
        val toIncludedCmp = interval.toIncluded.compare(other.interval.toIncluded)
        if (toIncludedCmp != 0) toIncludedCmp
        else {
          val latestCmp = (latest, other.latest) match {
            case (Some(a), Some(b)) => a.compare(b)
            case (Some(_), None)    => 1
            case (None, Some(_))    => -1
            case (None, None)       => 0
          }
          if (latestCmp != 0) latestCmp
          else asString.compare(other.asString)
        }
      }
    }
  }

  /**
   * Whether this constraint can be satisfied
   *
   * The interval must be valid, and the preferred version, if any, must not be above the
   * interval's upper bound. A preferred version below the interval's lower bound is accepted:
   * like in [[VersionConstraint.merge]], which drops such preferred versions, the lower bound
   * takes precedence over it rather than conflicting with it.
   */
  def isValid: Boolean =
    interval.isValid && preferred.forall { v =>
      interval.to.forall { to =>
        val cmp = v.compareSemantic(to)
        cmp < 0 || (cmp == 0 && interval.toIncluded)
      }
    }

  def withLatest(latestOpt: Option[Latest]): VersionConstraint
}

object VersionConstraint {
  def apply(version: String): VersionConstraint =
    Lazy(version)
  /**
    * A constraint with the passed interval, preferred version and latest kind
    *
    * An empty-version lower bound of `interval` is made a missing one, as parsing the
    * representation of the constraint would give. So the interval of the constraint contains the
    * few versions below the empty one, like `0-alpha` or `0-SNAPSHOT`, even if `interval` doesn't.
    */
  def from(interval: VersionInterval, preferred: Option[Version], latest: Option[Latest]): VersionConstraint = {
    val interval0 = interval.normalized
    Eager(
      generateString(interval0, preferred, latest),
      interval0,
      preferred,
      latest
    )
  }

  def empty: VersionConstraint =
    empty0

  private def generateString(interval: VersionInterval, preferred: Option[Version], latest: Option[Latest]): String =
    if (preferred.isEmpty && latest.isEmpty)
      if (interval == VersionInterval.empty) ""
      else interval.repr
    else {
      val nonIntervalPart = (preferred.iterator.map(_.asString) ++ latest.iterator.map(_.asString)).mkString(";")
      if (interval == VersionInterval.zero) nonIntervalPart
      else s"${interval.repr}&$nonIntervalPart"
    }

  def fromVersion(version: Version): VersionConstraint =
    if (version.repr.isEmpty)
      empty
    else
      Eager(
        version.repr,
        VersionInterval.zero,
        Some(version),
        None
      )

  def merge(constraints0: VersionConstraint*): Option[VersionConstraint] = {
    // Initial pass to filter exact duplicates. Constraints are compared on their string
    // representation only, which some different ones built in code can share, so their content
    // is compared too.
    val constraints = constraints0
      .map(c => (c, c.interval, c.preferred, c.latest))
      .distinct
      .map(_._1)
    if (constraints.isEmpty) Some(empty)
    else if (constraints.lengthCompare(1) == 0) Some(constraints.head).filter(_.isValid)
    else {
      val intervals = constraints.map(_.interval.normalized)

      val intervalOpt =
        intervals.foldLeft(Option(VersionInterval.zero)) {
          case (acc, itv) =>
            acc.flatMap(_.merge(itv))
        }

      val constraintOpt = intervalOpt.map { interval =>
        val preferreds = {
          val allPreferred = constraints.flatMap(_.preferred)
          interval.from match {
            case Some(from) =>
              allPreferred.filter { v =>
                val cmp = from.compareSemantic(v)
                cmp < 0 || (cmp == 0 && interval.fromIncluded)
              }
            case None =>
              allPreferred
          }
        }
        val latests = constraints.flatMap(_.latest)
        from(
          interval,
          Some(preferreds).filter(_.nonEmpty).map(_.max),
          Some(latests).filter(_.nonEmpty).map(_.max)
        )
      }

      constraintOpt.filter(_.isValid)
    }
  }

  // 1. drop invalid constraints (unless all of them are invalid), that can't be satisfied
  //    and would make the merges below fail (or be returned as is, if they sort highest)
  // 2. sort constraints in ascending order.
  // 3. from the right, merge them two-by-two with the merge method above
  // 4. return the last successful merge
  // The highest latest value of all input constraints is added to the result.
  def relaxedMerge(constraints: VersionConstraint*): VersionConstraint = {
    val validConstraints = {
      val valid = constraints.filter(_.isValid)
      if (valid.isEmpty) constraints else valid
    }
    validConstraints.toList.sorted.reverse match {
      case Nil      => VersionConstraint.empty
      case h :: Nil => h
      case h :: t   =>

        @tailrec
        def mergeByTwo(head: VersionConstraint, rest: List[VersionConstraint]): VersionConstraint =
          rest match {
            case next :: xs =>
              merge(head, next) match {
                case Some(success) => mergeByTwo(success, xs)
                case _             => head
              }
            case Nil => head
          }

        val latestOpt = {
          val it = constraints.iterator.flatMap(_.latest.iterator)
          if (it.hasNext) Some(it.max) else None
        }

        val merged = mergeByTwo(h, t)

        // Not using withLatest, which doesn't update asString
        if (merged.latest == latestOpt) merged
        else from(merged.interval, merged.preferred, latestOpt)
    }
  }


  private[version] def fromPreferred(input: String, version: Version): Eager =
    if (input.isEmpty) empty0
    else Eager(input, VersionInterval.zero, Some(version), None)
  private[version] def fromInterval(input: String, interval: VersionInterval): Eager =
    Eager(input, interval, None, None)
  private[version] def fromLatest(input: String, latest: Latest): Eager =
    Eager(input, VersionInterval.zero, None, Some(latest))

  private[version] val empty0 = Eager("", VersionInterval.empty, None, None)

  private[coursier] val parsedValueAsToString: ThreadLocal[Boolean] = new ThreadLocal[Boolean] {
    override protected def initialValue(): Boolean =
      false
  }

  case class Lazy(asString: String) extends VersionConstraint {
    // Same caching scheme as Version.items0: safely published, read once per call
    @volatile private var parsed0: Eager = null
    private def parsed: Eager = {
      val cached = parsed0
      if (cached == null) {
        val computed = VersionParse.eagerVersionConstraint(asString)
        parsed0 = computed
        computed
      }
      else cached
    }
    def interval: VersionInterval = parsed.interval
    def preferred: Option[Version] = parsed.preferred
    def latest: Option[Latest] = parsed.latest

    override def toString: String =
      if (parsedValueAsToString.get()) asString
      else
        s"VersionConstraint.Lazy($asString, ${if (parsed0 == null) "[unparsed]" else s"$interval, $preferred, $latest"})"
    override def hashCode(): Int =
      (VersionConstraint, asString).hashCode()
    override def equals(obj: Any): Boolean =
      obj.isInstanceOf[VersionConstraint] && {
        val other = obj.asInstanceOf[VersionConstraint]
        asString == other.asString
      }

    def withLatest(latestOpt: Option[Latest]): VersionConstraint =
      parsed.withLatest(latestOpt)

    def withAsString(asString: String): Lazy =
      copy(asString = asString)
  }
  case class Eager(
    asString: String,
    interval: VersionInterval,
    preferred: Option[Version],
    latest: Option[Latest]
  ) extends VersionConstraint {
    def withAsString(asString: String): Eager =
      copy(asString = asString)

    def withInterval(interval: VersionInterval): Eager =
      copy(interval = interval)

    def withPreferred(preferred: Option[Version]): Eager =
      copy(preferred = preferred)

    def withLatest(latestOpt: Option[Latest]): Eager =
      copy(latest = latestOpt)

    override def toString: String =
      if (parsedValueAsToString.get()) asString
      else
        s"VersionConstraint.Eager($asString, $interval, $preferred, $latest)"
    override def hashCode(): Int =
      (VersionConstraint, asString).hashCode()
    override def equals(obj: Any): Boolean =
      obj.isInstanceOf[VersionConstraint] && {
        val other = obj.asInstanceOf[VersionConstraint]
        asString == other.asString
      }
  }
}
