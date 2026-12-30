package dev.bosatsu.jsui

import cats.Order
import cats.data.{EitherT, NonEmptyList, NonEmptyMap, State => Pure}
import dev.bosatsu.PackageName
import org.scalacheck.{Arbitrary, Gen}
import scala.concurrent.duration.DurationInt

/** Generators for the page's model, and a string store that is a plain
  * value.
  */
object Gens {

  /** The entries of a store, threaded through a computation. */
  type Stored[A] = Pure[Map[String, String], A]

  val pureStore: KeyValue[Stored] =
    new KeyValue[Stored] {
      def get(key: String): Stored[Option[String]] =
        Pure.inspect(_.get(key))
      def set(key: String, value: String): Stored[Unit] =
        Pure.modify(_.updated(key, value))
      def remove(key: String): Stored[Unit] =
        Pure.modify(_ - key)
      val keys: Stored[List[String]] =
        Pure.inspect(_.keys.toList)
    }

  val noEntries: Map[String, String] = Map.empty

  /** What a store holds once `workspace` is all that was ever saved in it. */
  def entriesOf(workspace: Workspace): Map[String, String] =
    Storage
      .commit(pureStore, Storage.writesFor(workspace))
      .runS(noEntries)
      .value

  /** A store whose writes can fail.
    *
    * @param script
    *   whether each write to come fails, the next one first; once it runs
    *   out, writes succeed
    */
  final case class Disk(entries: Map[String, String], script: List[Boolean])

  type OnDisk[A] = Pure[Disk, A]

  /** What a failed write says, or what the store answered. A failure keeps
    * what was written before it.
    */
  type Flaky[A] = EitherT[OnDisk, String, A]

  val diskFull: String = "the store is full"

  val flakyStore: KeyValue[Flaky] =
    new KeyValue[Flaky] {
      private def writing(
          change: Map[String, String] => Map[String, String]
      ): Flaky[Unit] =
        EitherT(Pure { disk =>
          disk.script match {
            case true :: rest => (disk.copy(script = rest), Left(diskFull))
            case false :: rest => (Disk(change(disk.entries), rest), Right(()))
            case Nil => (disk.copy(entries = change(disk.entries)), Right(()))
          }
        })

      def get(key: String): Flaky[Option[String]] =
        EitherT.liftF(Pure.inspect(_.entries.get(key)))
      def set(key: String, value: String): Flaky[Unit] =
        writing(_.updated(key, value))
      def remove(key: String): Flaky[Unit] =
        writing(_ - key)
      val keys: Flaky[List[String]] =
        EitherT.liftF(Pure.inspect(_.entries.keys.toList))
    }

  /** Two packages, one importing the other, with a test. The first is in
    * front.
    */
  val demo: Project =
    Project.fromFiles(
      NonEmptyMap.of(
        PackageName.parts("Demo", "Main") ->
          """package Demo/Main
            |
            |from Demo/Util import square
            |
            |# the sum of the first three squares
            |total = [1, 2, 3].map_List(square).foldl_List(0, add)
            |
            |tests = TestSuite("demo", [
            |  Assertion(total.eq_Int(14), "sum of squares"),
            |])
            |""".stripMargin,
        PackageName.parts("Demo", "Util") ->
          """package Demo/Util
            |
            |export square
            |
            |def square(x: Int) -> Int:
            |  x.mul(x)
            |""".stripMargin
      ),
      None
    )

  /** One branch, which holds [[demo]]. */
  val demoWorkspace: Workspace = Workspace.single(BranchName.main, demo)

  /** The branch a test names. */
  def branch(name: String): BranchName =
    BranchName.parse(name) match {
      case Right(branch) => branch
      case Left(why)     => throw new IllegalArgumentException(why.message)
    }

  // Few names, so that two draws often name the same thing.
  val packageName: Gen[PackageName] = {
    val part = Gen.oneOf("Demo", "Main", "Util")
    Gen.zip(part, Gen.oneOf(Gen.const(Nil), part.map(_ :: Nil))).map {
      case (head, tail) => PackageName(NonEmptyList(head, tail))
    }
  }

  private val allowedInBranchName: Gen[Char] =
    Gen.frequency(
      (8, Gen.alphaNumChar),
      (1, Gen.oneOf('-', '_', '.', '/'))
    )

  /** Any string that is a branch name as it stands. */
  val branchNameString: Gen[String] =
    Gen
      .choose(1, BranchName.maxLength)
      .flatMap(Gen.listOfN(_, allowedInBranchName))
      .map(_.mkString)

  private def parsed(str: Gen[String]): Gen[BranchName] =
    str.flatMap { s =>
      BranchName.parse(s) match {
        case Right(name) => Gen.const(name)
        case Left(_)     => Gen.fail
      }
    }

  // Mostly from a few names, so that two draws often name the same branch.
  val branchName: Gen[BranchName] =
    Gen.frequency(
      (5, parsed(Gen.oneOf("main", "idea", "fix/one", "v1.2"))),
      (1, parsed(branchNameString))
    )

  /** Source text: anything at all, or text whose first line names a package. */
  val text: Gen[String] =
    Gen.oneOf(
      Arbitrary.arbitrary[String],
      Gen.asciiPrintableStr,
      packageName.map(Project.packageLine),
      Gen.zip(packageName, Gen.asciiPrintableStr).map { case (name, rest) =>
        Project.packageLine(name) + rest
      }
    )

  private def nonEmptyMapOf[K: Order, V](
      key: Gen[K],
      value: Gen[V]
  ): Gen[NonEmptyMap[K, V]] = {
    val entry = Gen.zip(key, value)
    for {
      first <- entry
      rest <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, entry))
    } yield NonEmptyMap.of(first, rest*)
  }

  val files: Gen[NonEmptyMap[PackageName, String]] =
    nonEmptyMapOf(packageName, text)

  val project: Gen[Project] =
    Gen.zip(files, Gen.option(packageName)).map { case (files, front) =>
      Project.fromFiles(files, front)
    }

  val branches: Gen[NonEmptyMap[BranchName, Project]] =
    nonEmptyMapOf(branchName, project)

  val workspace: Gen[Workspace] =
    Gen.zip(branches, Gen.option(branchName)).map { case (branches, front) =>
      Workspace.fromBranches(branches, front)
    }

  val level: Gen[Inspection.Level] =
    Gen.oneOf(Inspection.Level.Optimized, Inspection.Level.Unoptimized)

  val inspection: Gen[Inspection] =
    Gen.oneOf(
      level.map(Inspection.Typed(_)),
      level.map(Inspection.Matchless(_)),
      Gen.const(Inspection.C),
      Gen.const(Inspection.Python)
    )

  val cmd: Gen[Cmd] =
    Gen.oneOf(
      Gen.const(Cmd.Eval),
      Gen.const(Cmd.Run),
      Gen.const(Cmd.Json),
      Gen.const(Cmd.Yaml),
      Gen.const(Cmd.Test),
      inspection.map(Cmd.Inspect(_))
    )

  val result: Gen[Compiler.Result] =
    Gen.oneOf(
      Gen.asciiPrintableStr.map(Compiler.Result.Succeeded(_)),
      Gen.asciiPrintableStr.map(Compiler.Result.Failed(_))
    )

  // What a person might type as a name: often a good one, sometimes not.
  private val typedName: Gen[String] =
    Gen.frequency(
      (3, packageName.map(_.asString)),
      (3, branchName.map(_.asString)),
      (1, Gen.asciiPrintableStr)
    )

  val prompt: Gen[State.Prompt] =
    Gen.oneOf(
      Gen.const(State.Prompt.Closed),
      typedName.map(State.Prompt.NewPackage(_)),
      typedName.map(State.Prompt.ForkBranch(_)),
      typedName.map(State.Prompt.RenameBranch(_)),
      Gen.const(State.Prompt.DeleteBranch),
      packageName.map(State.Prompt.DeletePackage(_))
    )

  /** Anything that can happen to the page, in any order. */
  val action: Gen[Action] =
    Gen.frequency(
      (3, text.map(Action.CodeEntered(_))),
      (2, packageName.map(Action.SelectPackage(_))),
      (1, Gen.const(Action.RenameToDeclared)),
      (2, branchName.map(Action.SwitchBranch(_))),
      (4, prompt.map(Action.OpenPrompt(_))),
      (1, Gen.const(Action.PromptShown)),
      (1, typedName.map(Action.PromptEdited(_))),
      (4, Gen.const(Action.PromptSubmitted)),
      (1, Gen.const(Action.PromptCancelled)),
      (1, cmd.map(Action.Run(_))),
      (
        1,
        Gen.zip(cmd, result).map { case (cmd, result) =>
          Action.CmdCompleted(cmd, result, 5.millis, Compiler.emptyFileSystem)
        }
      ),
      (1, Gen.asciiPrintableStr.map(Action.StorageFailed(_))),
      (1, Gen.const(Action.StorageChangedElsewhere)),
      (1, Gen.const(Action.SaveAll)),
      (1, Gen.const(Action.NoticeDismissed))
    )
}
