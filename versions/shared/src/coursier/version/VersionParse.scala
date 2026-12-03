package coursier.version

import coursier.version.internal.Compatibility._

object VersionParse {

  def version(s: String): Option[Version] = {
    val trimmed = s.trim
    if (trimmed.isEmpty || trimmed.exists(c => c != '.' && c != '-' && c != '_' && c != '+' && !c.letterOrDigit)) None
    else Some(Version(trimmed))
  }

  // matches revisions with a '+' appended, e.g. "1.2.+", "1.2+", "1.2.3-+" or "1.2_+"
  // ('_' is a separator, like '.' and '-', see Version.Tokenizer)
  private val latestSubRevision = "(.*[^._-])([._-]?)[+]".r

  def ivyLatestSubRevisionInterval(s: String): Option[VersionInterval] =
    s match {
      case latestSubRevision(prefix, delim) =>
        for {
          from <- version(prefix)
          if from.items.nonEmpty
          max = (if (delim.isEmpty) "." else delim) + "max"
          to <- version(prefix + max)
          // to should be from followed by max, the contrary would mean something went wrong
          // in the loose substitution above
          if to.items.lastOption.contains(Version.Max) && to.items.init == from.items
        } yield VersionInterval(Some(from), Some(to), fromIncluded = true, toIncluded = true)
      case _ =>
        None
    }

  def versionInterval(s: String): Option[VersionInterval] = {

    def parseBounds(fromIncluded: Boolean, toIncluded: Boolean, s: String) = {

      val commaIdx = s.indexOf(',')

      if (commaIdx >= 0) {
        val strFrom = s.take(commaIdx)
        val strTo = s.drop(commaIdx + 1)

        for {
          from <- if (strFrom.isEmpty) Some(None) else version(strFrom).map(Some(_))
          to <- if (strTo.isEmpty) Some(None) else version(strTo).map(Some(_))
        } yield VersionInterval(from, to, fromIncluded, toIncluded)
      } else if (s.nonEmpty && fromIncluded && toIncluded)
        for (v <- version(s))
          yield VersionInterval(Some(v), Some(v), fromIncluded, toIncluded)
      else
        None
    }

    for {
      fromIncluded <- if (s.startsWith("[")) Some(true) else if (s.startsWith("(")) Some(false) else None
      toIncluded <- if (s.endsWith("]")) Some(true) else if (s.endsWith(")")) Some(false) else None
      s0 = s.drop(1).dropRight(1)
      itv <- parseBounds(fromIncluded, toIncluded, s0)
    } yield itv
  }

  private def isIntervalStart(c: Char): Boolean = c == '[' || c == '('
  private def isIntervalEnd(c: Char): Boolean = c == ']' || c == ')'

  /**
   * Parses comma-separated intervals, like `[1.0,1.2),[1.3,)`, retaining only the last one
   *
   * Whitespace is accepted around the commas separating intervals, like in `[1.0,1.2), [1.3,)`.
   * Every interval must be valid syntax-wise, and nothing else than intervals and
   * separating commas is accepted, otherwise `None` is returned.
   */
  def multiVersionInterval(s: String): Option[VersionInterval] = {

    // TODO Use a full-fledged (fastparsed-based) parser for this and versionInterval above

    def skipWhitespace(idx: Int): Int = {
      var idx0 = idx
      while (idx0 < s.length && s.charAt(idx0).isWhitespace)
        idx0 += 1
      idx0
    }

    // idx: index of the start of an interval
    @annotation.tailrec
    def loop(idx: Int): Option[VersionInterval] =
      if (idx >= s.length || !isIntervalStart(s.charAt(idx))) None
      else {
        var endIdx = idx + 1
        while (endIdx < s.length && !isIntervalEnd(s.charAt(endIdx)))
          endIdx += 1
        if (endIdx >= s.length) None
        else
          versionInterval(s.substring(idx, endIdx + 1)) match {
            case None => None
            case res @ Some(_) =>
              val nextIdx = skipWhitespace(endIdx + 1)
              if (nextIdx >= s.length) res
              else if (s.charAt(nextIdx) == ',') loop(skipWhitespace(nextIdx + 1))
              else None
          }
      }

    loop(0)
  }

  def versionConstraint(s: String): VersionConstraint =
    eagerVersionConstraint(s)

  private[version] def eagerVersionConstraint(s: String): VersionConstraint.Eager = {
    def noConstraint = if (s.isEmpty) Some(VersionConstraint.empty0) else None

    noConstraint
      .orElse(Latest(s).map(VersionConstraint.fromLatest(s, _)))
      .orElse(ivyLatestSubRevisionInterval(s).map(VersionConstraint.fromInterval(s, _)))
      .orElse(versionInterval(s).orElse(multiVersionInterval(s)).map(VersionConstraint.fromInterval(s, _)))
      .getOrElse(VersionConstraint.fromPreferred(s, Version(s)))
  }

}
