package coursier.version

import java.util.regex.Pattern

import scala.annotation.tailrec
import scala.util.matching.Regex

// Adapted from https://github.com/coursier/coursier/blob/876a6604d0cd0c3783ed729f5399549f52a3a385/modules/coursier/shared/src/main/scala/coursier/util/ModuleMatcher.scala

/**
  * Matches modules from glob-like expressions, in which `*` stands for any sequence of characters
  *
  * @param organizationMatcher expression matching module organizations
  * @param nameMatcher expression matching module names
  * @param attributeMatchers expressions matching module attributes. Modules have to have exactly
  *                          those attributes in order to match.
  */
case class ModuleMatcher(
  organizationMatcher: String,
  nameMatcher: String,
  attributeMatchers: Map[String, String] = Map.empty
) {

  def this(organizationMatcher: String, nameMatcher: String) =
    this(organizationMatcher, nameMatcher, Map.empty)

  import ModuleMatcher.{blobToPattern, globMatches}

  lazy val orgPattern = blobToPattern(organizationMatcher)
  lazy val namePattern = blobToPattern(nameMatcher)
  lazy val attributesPattern = attributeMatchers
    .iterator
    .map {
      case (k, v) =>
        (k, blobToPattern(v))
    }
    .toMap

  def matches(organization: String, name: String): Boolean =
    matches(organization, name, Map.empty)

  def matches(organization: String, name: String, attributes: Map[String, String]): Boolean =
    globMatches(organizationMatcher, organization) &&
      globMatches(nameMatcher, name) &&
      // same size + every matcher key present <=> same key sets, without allocating key sets
      attributes.size == attributeMatchers.size &&
      attributeMatchers.forall {
        case (k, glob) =>
          attributes.get(k).exists(globMatches(glob, _))
      }

  def withOrganizationMatcher(organizationMatcher: String): ModuleMatcher =
    copy(organizationMatcher = organizationMatcher)

  def withNameMatcher(nameMatcher: String): ModuleMatcher =
    copy(nameMatcher = nameMatcher)

  def withAttributeMatchers(attributeMatchers: Map[String, String]): ModuleMatcher =
    copy(attributeMatchers = attributeMatchers)

}

object ModuleMatcher {

  def apply(organizationMatcher: String, nameMatcher: String): ModuleMatcher =
    new ModuleMatcher(organizationMatcher, nameMatcher)

  /**
    * Matches any organization and name, but only for modules without attributes
    *
    * Like any [[ModuleMatcher]], it only matches modules having exactly the attributes it has
    * matchers for, that is none here. Use [[ModuleMatchers.all]] to match any module.
    */
  def all: ModuleMatcher =
    ModuleMatcher("*", "*")

  /**
    * Checks whether `s` matches `glob`, in which `*` stands for any sequence of characters
    *
    * Unlike a regex-based approach, this never backtracks more than once per character of `s`
    * for each `*` (O(glob.length * s.length) in the worst case, typically linear), so that
    * expressions with many wildcards can't make matching hang.
    */
  private def globMatches(glob: String, s: String): Boolean = {
    var g         = 0  // position in glob
    var i         = 0  // position in s
    var starIdx   = -1 // position in glob of the last '*' seen
    var starMatch = 0  // position in s where the last '*' started matching
    while (i < s.length)
      if (g < glob.length && glob.charAt(g) == '*') {
        starIdx = g
        starMatch = i
        g += 1
      }
      else if (g < glob.length && glob.charAt(g) == s.charAt(i)) {
        g += 1
        i += 1
      }
      else if (starIdx >= 0) {
        // let the last '*' consume one more character, and retry from there
        g = starIdx + 1
        starMatch += 1
        i = starMatch
      }
      else
        return false
    while (g < glob.length && glob.charAt(g) == '*')
      g += 1
    g == glob.length
  }

  @tailrec
  private def blobToPattern(s: String, b: StringBuilder = new StringBuilder): Regex =
    if (s.isEmpty)
      b.result().r
    else {
      val idx = s.indexOf('*')
      if (idx < 0) {
        b ++= Pattern.quote(s)
        b.result().r
      } else {
        if (idx > 0)
          b ++= Pattern.quote(s.substring(0, idx))
        b ++= ".*"
        blobToPattern(s.substring(idx + 1), b)
      }
    }

}
