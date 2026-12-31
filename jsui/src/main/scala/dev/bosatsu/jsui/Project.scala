package dev.bosatsu.jsui

import cats.data.{NonEmptyList, NonEmptyMap}
import cats.parse.Parser0
import cats.syntax.all._
import dev.bosatsu.{Package, PackageName}
import scala.collection.immutable.SortedMap

/** The source of one branch: the package in front, and every other package.
  * Holding the front package apart is what makes "there is always a package to
  * show" true by construction. `others` never holds `active`.
  */
final case class Project private (
    active: PackageName,
    activeText: String,
    others: SortedMap[PackageName, String]
) derives CanEqual {

  def files: NonEmptyMap[PackageName, String] =
    NonEmptyMap((active, activeText), others)

  /** Every package, in name order. */
  def names: NonEmptyList[PackageName] =
    files.keys.toNonEmptyList

  def edit(text: String): Project =
    copy(activeText = text)

  /** Bring a package to the front, if there is one of that name. */
  def select(name: PackageName): Option[Project] =
    if (name === active) Some(this)
    else
      others.get(name).map { text =>
        Project(name, text, (others - name).updated(active, activeText))
      }

  /** A new package, which comes to the front. */
  def add(name: PackageName, text: String): Either[Project.Problem, Project] =
    if ((name === active) || others.contains(name))
      Left(Project.Problem.AlreadyExists(name))
    else Right(Project(name, text, others.updated(active, activeText)))

  /** Without the named package. When it was in front, the first of the rest
    * takes its place.
    */
  def remove(name: PackageName): Either[Project.Problem, Project] =
    if (name === active)
      others.headOption match {
        case Some((next, text)) => Right(Project(next, text, others - next))
        case None               => Left(Project.Problem.LastPackage)
      }
    else if (others.contains(name)) Right(copy(others = others - name))
    else Left(Project.Problem.NoSuchPackage(name))

  /** The front package under another name. Its text is not changed. */
  def renameActive(to: PackageName): Either[Project.Problem, Project] =
    if (to === active) Right(this)
    else if (others.contains(to)) Left(Project.Problem.AlreadyExists(to))
    else Right(copy(active = to))

  /** The name the front package's own `package` line gives it, when that is not
    * the name it is filed under.
    */
  def mismatch: Option[PackageName] =
    Project.declaredName(activeText).filterNot(_ === active)
}

object Project {

  /** Why a project cannot change as asked. */
  enum Problem derives CanEqual {
    case AlreadyExists(name: PackageName)
    case NoSuchPackage(name: PackageName)
    case LastPackage

    def message: String =
      this match {
        case AlreadyExists(name) =>
          show"there is already a package named $name"
        case NoSuchPackage(name) => show"there is no package named $name"
        case LastPackage         => "a branch keeps at least one package"
      }
  }

  def single(name: PackageName, text: String): Project =
    Project(name, text, SortedMap.empty)

  /** `front` comes to the front when it names one of `files`; otherwise the
    * first package does.
    */
  def fromFiles(
      files: NonEmptyMap[PackageName, String],
      front: Option[PackageName]
  ): Project = {
    val all = files.toSortedMap
    val (name, text) =
      front.flatMap(n => all.get(n).map((n, _))).getOrElse(files.head)
    Project(name, text, all - name)
  }

  /** The `package` line a text opens with. The playground does not ask for one:
    * a snippet can be pasted in as it is.
    */
  enum Header derives CanEqual {
    case Named(name: PackageName)

    /** There is no `package` line: the package is the one the text is filed
      * under.
      */
    case Missing

    /** There is one, and it cannot be read. The compiler says why. */
    case Malformed
  }

  // Fails only on a `package` line it cannot read; the rest of the text does
  // not have to parse.
  private val headerParser: Parser0[Option[PackageName]] =
    Package.headerPackageNameParser.?

  def header(text: String): Header =
    headerParser.parse(text) match {
      case Right((_, Some(name))) => Header.Named(name)
      case Right((_, None))       => Header.Missing
      case Left(_)                => Header.Malformed
    }

  /** The name on the `package` line, if the text opens with one. */
  def declaredName(text: String): Option[PackageName] =
    header(text) match {
      case Header.Named(name)                => Some(name)
      case Header.Missing | Header.Malformed => None
    }

  /** The `package` line that names a package. */
  def packageLine(name: PackageName): String =
    show"package $name\n\n"

  /** The package a text with no `package` line is filed under, when nothing
    * else names it.
    */
  val snippetName: PackageName = PackageName.parts("WebDemo")

  /** A project from one text, which is how the playground kept its source
    * before it had packages: under the name its `package` line gives, or under
    * [[snippetName]].
    */
  def fromSnippet(text: String): Project =
    single(declaredName(text).getOrElse(snippetName), text)

  /** What a first visit opens: one package with nothing in it, to type or paste
    * into.
    */
  val blank: Project = fromSnippet("")
}
