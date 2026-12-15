package coursier.version

/**
  * An interval of versions, whose bounds are compared with [[Version.compareSemantic]]
  *
  * @param from lower bound, if any
  * @param to upper bound, if any
  * @param fromIncluded whether the lower bound is part of the interval
  * @param toIncluded whether the upper bound is part of the interval
  */
case class VersionInterval(
  from: Option[Version],
  to: Option[Version],
  fromIncluded: Boolean,
  toIncluded: Boolean
) {

  /** Whether the bounds of this interval are in order, and exist if they're said to be included */
  def isValid: Boolean = {
    val fromToOrder =
      for {
        f <- from
        t <- to
        cmd = f.compareSemantic(t)
      } yield cmd < 0 || (cmd == 0 && fromIncluded && toIncluded)

    fromToOrder.forall(x => x) && (from.nonEmpty || !fromIncluded) && (to.nonEmpty || !toIncluded)
  }

  /**
    * Whether `version` is in this interval
    *
    * Always `false` for [[VersionInterval.empty]], which contains no version, even though its
    * upper bound (the empty version) is above a few versions, like `0-SNAPSHOT` or `0-alpha`.
    */
  def contains(version: Version): Boolean = {
    def isEmpty = this == VersionInterval.empty
    val fromCond =
      from.forall { from0 =>
        val cmp = from0.compareSemantic(version)
        cmp < 0 || cmp == 0 && fromIncluded
      }
    lazy val toCond =
      to.forall { to0 =>
        val cmp = version.compareSemantic(to0)
        cmp < 0 || cmp == 0 && toIncluded
      }

    !isEmpty && fromCond && toCond
  }

  def withFrom(from: Option[Version]): VersionInterval =
    copy(from = from)

  def withTo(to: Option[Version]): VersionInterval =
    copy(to = to)

  def withFromIncluded(fromIncluded: Boolean): VersionInterval =
    copy(fromIncluded = fromIncluded)

  def withToIncluded(toIncluded: Boolean): VersionInterval =
    copy(toIncluded = toIncluded)

  /**
    * The intersection of this interval and `other`, if it's not empty
    *
    * Returns `None` if either interval is invalid (see [[isValid]]): merging must not turn an
    * invalid interval, like `[,1.0]` (an included missing bound), into a valid one.
    *
    * Returns `None` too if either interval is [[VersionInterval.empty]], which contains no version.
    */
  def merge(other: VersionInterval): Option[VersionInterval] = {
    val (newFrom, newFromIncluded) =
      (from, other.from) match {
        case (Some(a), Some(b)) =>
          val cmp = a.compareSemantic(b)
          if (cmp < 0) (Some(b), other.fromIncluded)
          else if (cmp > 0) (Some(a), fromIncluded)
          else (Some(a), fromIncluded && other.fromIncluded)

        case (Some(a), None) => (Some(a), fromIncluded)
        case (None, Some(b)) => (Some(b), other.fromIncluded)
        case (None, None) => (None, false)
      }

    val (newTo, newToIncluded) =
      (to, other.to) match {
        case (Some(a), Some(b)) =>
          val cmp = a.compareSemantic(b)
          if (cmp < 0) (Some(a), toIncluded)
          else if (cmp > 0) (Some(b), other.toIncluded)
          else (Some(a), toIncluded && other.toIncluded)

        case (Some(a), None) => (Some(a), toIncluded)
        case (None, Some(b)) => (Some(b), other.toIncluded)
        case (None, None) => (None, false)
      }

    def isEmpty = this == VersionInterval.empty || other == VersionInterval.empty
    if (isValid && other.isValid && !isEmpty)
      Some(VersionInterval(newFrom, newTo, newFromIncluded, newToIncluded))
        .filter(_.isValid)
    else
      None
  }

  /**
    * This interval, with an empty-version lower bound made a missing one
    *
    * Both render the same way, and parsing gives a missing bound for either, so that the
    * constraints built from intervals can be told apart by their representation. The upper bound
    * is left as is, as an empty version there excludes about every version, unlike a missing one
    * (see [[VersionInterval.empty]]).
    *
    * This slightly widens the interval: the few versions below the empty one, like `0-alpha`,
    * `0-SNAPSHOT` or `rc`, are not above an empty-version lower bound, but are above a missing
    * one. That is intended, so that the interval agrees with its representation, and with what
    * parsing it gives back.
    */
  private[version] def normalized: VersionInterval =
    if (from.exists(_.repr.isEmpty)) copy(from = None, fromIncluded = false)
    else this

  /**
    * A constraint with this interval
    *
    * [[VersionInterval.empty]] gives [[VersionConstraint.empty]], like
    * [[VersionConstraint.from]] does. [[VersionInterval.zero]] gives it too, for compatibility's
    * sake, although its interval contains all versions.
    *
    * An empty-version lower bound is made a missing one, as parsing the representation of the
    * constraint would give. So the interval of the constraint contains the few versions below the
    * empty one, like `0-alpha` or `0-SNAPSHOT`, even if this interval doesn't.
    */
  def constraint: VersionConstraint =
    normalized match {
      case VersionInterval.zero | VersionInterval.empty => VersionConstraint.empty
      case itv =>
        (itv.from, itv.to, itv.fromIncluded, itv.toIncluded) match {
          case (Some(version), None, true, false) =>
            VersionConstraint.fromPreferred(version.repr, version)
          case _ =>
            VersionConstraint.fromInterval(itv.repr, itv)
        }
    }

  def repr: String = Seq(
    if (fromIncluded) "[" else "(",
    from.map(_.repr).mkString,
    ",",
    to.map(_.repr).mkString,
    if (toIncluded) "]" else ")"
  ).mkString
}

object VersionInterval {

  /** The interval with no bounds, containing all versions */
  val zero = VersionInterval(None, None, fromIncluded = false, toIncluded = false)

  /**
    * The interval containing no version
    *
    * That's the interval of [[VersionConstraint.empty]]. [[VersionInterval.contains]] and
    * [[VersionInterval.merge]] handle it specially, as its upper bound alone (the empty version)
    * would let in the few versions below the empty one, like `0-SNAPSHOT` or `0-alpha`.
    */
  val empty = VersionInterval(None, Some(Version.zero), fromIncluded = false, toIncluded = false)
}
