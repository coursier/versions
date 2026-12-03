package coursier.version

object Previous {

  private val tagPattern = "-[A-Za-z]".r

  private def isAsciiDigit(c: Char): Boolean =
    c >= '0' && c <= '9'

  // assume versions like '0.0.0' aren't published
  private def isPublishable(version: String): Boolean =
    version.exists(c => c >= '1' && c <= '9')

  // Whether version looks like a release: it starts with a number, and its letters, if any,
  // only come from release qualifiers, like the Final of 3.10.1.Final (no RC1, SNAPSHOT, …)
  private def looksLikeRelease(version: String): Boolean =
    version.headOption.exists(isAsciiDigit) &&
    (!version.exists(_.isLetter) || Version(version).items.forall {
      case _: Version.Numeric => true
      case t: Version.Tag     => t.isQualifier && t.level > Version.Tag.emptyLevel
      case _                  => false
    })

  private def fromSimpleVersion(version: String): Option[String] = {

    val stripped = tagPattern.findFirstMatchIn(version)
      .fold(version)(m => version.take(m.start))

    for {
      idx <- Some(stripped.lastIndexOf('.'))
      if idx >= 0
      (base, lastPart) = stripped.splitAt(idx + 1)
      if lastPart.nonEmpty && lastPart.forall(isAsciiDigit)
      num = BigInt(lastPart)
      if num > 0
      previous = s"$base${num - 1}"
      if isPublishable(previous)
    } yield previous
  }

  /**
   * Guesses the stable version preceding `version`, if possible
   *
   * For a version with build metadata (`1.2.3+4-abcdef`), this is the part before the `+`, if it
   * looks like a release (no pre-release part, like `-RC1`, `.RC1` or `.SNAPSHOT`). Otherwise,
   * the last numeric part of the version is decremented (`1.2.3` or `1.2.3-RC1` give `1.2.2`).
   *
   * Versions made only of zeros, like `0.0.0`, are assumed not to be published, and are never
   * returned.
   */
  def previousStableVersion(version: String): Option[String] =
    if (version.contains('+')) {
      val stripped = version.takeWhile(_ != '+')
      if (tagPattern.findFirstMatchIn(stripped).isEmpty && looksLikeRelease(stripped))
        Some(stripped).filter(isPublishable)
      else
        fromSimpleVersion(stripped)
    } else
      fromSimpleVersion(version)

}
