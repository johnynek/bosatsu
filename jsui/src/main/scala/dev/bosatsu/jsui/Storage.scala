package dev.bosatsu.jsui

import cats.Monad
import cats.data.{NonEmptyList, NonEmptyMap}
import cats.syntax.all._
import dev.bosatsu.PackageName
import io.circe.{Decoder, DecodingFailure, Encoder, Json}
import io.circe.parser.decode
import io.circe.syntax._
import scala.collection.immutable.SortedMap

/** A string store with string keys, which is all the page asks of the browser.
  * Tests supply one that is a plain value.
  */
trait KeyValue[F[_]] {
  def get(key: String): F[Option[String]]
  def set(key: String, value: String): F[Unit]
  def remove(key: String): F[Unit]

  /** Every key that has a value. */
  def keys: F[List[String]]
}

/** How a [[Workspace]] is kept: one entry for each branch, and one saying which
  * branch is current. No entry lists the branches, so none can disagree with
  * them: a branch is there when its entry is. Typing rewrites only the branch
  * being typed in, and another page's branches are left alone.
  */
object Storage {
  // Every site under one host shares one store, so the keys say whose they are.
  private val prefix = "bosatsu.playground.v2."
  private val branchPrefix = prefix + "branch."

  val currentKey: String = prefix + "current"

  def branchKey(name: BranchName): String =
    branchPrefix + name.asString

  /** The branch a key is the entry of, if it is one. */
  def branchOf(key: String): Option[BranchName] =
    if (key.startsWith(branchPrefix))
      BranchName
        .parse(key.drop(branchPrefix.length))
        .toOption
        // Parsing trims: only the key a save would write counts.
        .filter(name => branchKey(name) == key)
    else None

  /** Whether a key is one of the playground's. */
  def owns(key: String): Boolean =
    key.startsWith(prefix)

  /** Where the playground kept its one snippet before it had branches. */
  val snippetKey: String = "state"

  /** One change to what is kept. */
  enum Write derives CanEqual {
    case Branch(name: BranchName, project: Project)
    case Current(name: BranchName)
    case RemoveBranch(name: BranchName)
  }

  // The entry at `currentKey`.
  private val currentEncoder: Encoder[BranchName] =
    Encoder.instance { name =>
      Json.obj("branch" -> Json.fromString(name.asString))
    }

  private val currentDecoder: Decoder[BranchName] =
    Decoder.instance { cursor =>
      val branch = cursor.downField("branch")
      branch.as[String].flatMap { str =>
        BranchName
          .parse(str)
          .leftMap(why => DecodingFailure(why.message, branch.history))
      }
    }

  given projectEncoder: Encoder[Project] =
    Encoder.instance { project =>
      Json.obj(
        "active" -> Json.fromString(project.active.asString),
        "files" -> Json.fromFields(
          project.files.toSortedMap.toList.map { case (name, text) =>
            (name.asString, Json.fromString(text))
          }
        )
      )
    }

  given projectDecoder: Decoder[Project] =
    Decoder.instance { cursor =>
      val filesCursor = cursor.downField("files")
      // The package to bring to the front is a hint: a project with none, or
      // with one that is not the name of a package, still opens.
      val front =
        cursor
          .downField("active")
          .as[String]
          .toOption
          .flatMap(PackageName.parse)
      for {
        named <- filesCursor.as[Map[String, String]]
        files <- named.toList.traverse { case (name, text) =>
          PackageName
            .parse(name)
            .toRight(
              DecodingFailure(s"not a package name: $name", filesCursor.history)
            )
            .map((_, text))
        }
        project <- NonEmptyMap
          .fromMap(SortedMap.from(files))
          .toRight(
            DecodingFailure("a branch with no packages", filesCursor.history)
          )
          .map(Project.fromFiles(_, front))
      } yield project
    }

  // The snippet's old entry was the whole page state. Only its text matters
  // now: a state that was compiling wraps the state before it.
  private val snippetDecoder: Decoder[Option[String]] =
    Decoder.instance { cursor =>
      cursor.downField("type").as[String].flatMap {
        case "Init"      => Right(None)
        case "Compiling" =>
          cursor
            .downField("previousState")
            .downField("editorText")
            .as[String]
            .map(Some(_))
        case _ => cursor.downField("editorText").as[String].map(Some(_))
      }
    }

  /** The text of the snippet kept at [[snippetKey]], if there is one. */
  def snippetText(entry: String): Option[String] =
    decode[Option[String]](entry)(using snippetDecoder).toOption.flatten

  def write[F[_]](store: KeyValue[F], change: Write): F[Unit] =
    change match {
      case Write.Branch(name, project) =>
        store.set(branchKey(name), project.asJson.noSpaces)
      case Write.Current(name) =>
        store.set(currentKey, currentEncoder(name).noSpaces)
      case Write.RemoveBranch(name) =>
        store.remove(branchKey(name))
    }

  /** The writes in order. In an `F` that can fail, the first that fails is the
    * last that is tried: what a later write would remove or point at was to be
    * there first.
    */
  def commit[F[_]: Monad](
      store: KeyValue[F],
      writes: NonEmptyList[Write]
  ): F[Unit] =
    writes.traverse_(write(store, _))

  /** Everything it takes for a store to hold `workspace`, whatever of it the
    * store holds already: every branch, then which is current.
    */
  def writesFor(workspace: Workspace): NonEmptyList[Write] =
    workspace.branches.toNel.map { case (name, project) =>
      Write.Branch(name, project)
    } :+ Write.Current(workspace.current)

  /** What a store had to open.
    *
    * @param saved
    *   whether the workspace is what the store's branch entries hold. It is not
    *   when it came from the old snippet or is the starter: loading writes
    *   nothing, so those are saved with the first change.
    */
  final case class Loaded(workspace: Workspace, saved: Boolean) derives CanEqual

  private def loadBranches[F[_]: Monad](
      store: KeyValue[F]
  ): F[Option[Workspace]] =
    for {
      keys <- store.keys
      found <- keys.mapFilter(branchOf).traverse { name =>
        store
          .get(branchKey(name))
          // A branch that cannot be read is left out, and left alone: the
          // rest still open.
          .map(_.flatMap(decode[Project](_).toOption).map((name, _)))
      }
      current <- store.get(currentKey)
    } yield NonEmptyMap
      .fromMap(SortedMap.from(found.flatten))
      // Which branch is current is a hint: without a good one, the first is.
      .map(
        Workspace.fromBranches(
          _,
          current.flatMap(decode(_)(using currentDecoder).toOption)
        )
      )

  private def loadSnippet[F[_]: Monad](
      store: KeyValue[F]
  ): F[Option[Workspace]] =
    store.get(snippetKey).map { entry =>
      entry
        .flatMap(snippetText)
        .map(text =>
          Workspace.single(BranchName.main, Project.fromSnippet(text))
        )
    }

  /** The saved branches. With none, the old snippet becomes the first branch;
    * with neither, there is [[Workspace.starter]]. Nothing is written.
    */
  def load[F[_]: Monad](store: KeyValue[F]): F[Loaded] =
    loadBranches(store).flatMap {
      case Some(workspace) => Monad[F].pure(Loaded(workspace, saved = true))
      case None            =>
        loadSnippet(store).map { snippet =>
          Loaded(snippet.getOrElse(Workspace.starter), saved = false)
        }
    }
}
