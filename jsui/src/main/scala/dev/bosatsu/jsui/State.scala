package dev.bosatsu.jsui

import dev.bosatsu.{MemoryMain, PackageName}
import scala.concurrent.duration.FiniteDuration

/** Everything the page shows and remembers.
  *
  * @param inspection
  *   the last inspection the compiler was asked for, which is the one the page
  *   asks for when it is not told which
  * @param notice
  *   shown until dismissed
  * @param fileSystem
  *   what the compiler's last finished run left, which holds its cache
  */
final case class State(
    workspace: Workspace,
    run: State.Run,
    inspection: Inspection,
    prompt: State.Prompt,
    notice: Option[State.Notice],
    saving: State.Saving,
    fileSystem: MemoryMain.State
) derives CanEqual

object State {

  /** What the compiler is doing, or what it last did. */
  enum Run derives CanEqual {
    case Idle
    case Running(cmd: Cmd)

    /** Still running, for a branch the page has since left: the compiler is
      * busy, and its answer will not be shown.
      */
    case Abandoned(cmd: Cmd)
    case Finished(cmd: Cmd, result: Compiler.Result, duration: FiniteDuration)

    /** The inspection the page is waiting for or showing: none while it waits
      * for or shows anything else, and none for a run it has left.
      */
    def inspected: Option[Inspection] =
      this match {
        case Running(Cmd.Inspect(what))                           => Some(what)
        case Finished(Cmd.Inspect(what), _, _)                    => Some(what)
        case Idle | Running(_) | Abandoned(_) | Finished(_, _, _) => None
      }
  }

  /** The one question the page can have open at a time. */
  enum Prompt derives CanEqual {
    case Closed
    case NewPackage(text: String)
    case ForkBranch(text: String)
    case RenameBranch(text: String)
    case DeleteBranch
    case DeletePackage(name: PackageName)
  }

  /** How changes reach the browser's storage. */
  enum Saving derives CanEqual {

    /** Each change writes what it changed. */
    case On

    /** Storage may not hold all of the workspace: it has not been saved yet, or
      * a save failed. The next change writes every branch.
      */
    case Owed

    /** Storage could not be read when the page opened, so nothing is written:
      * what is there is not known, and is not to be replaced.
      */
    case Off
  }

  /** Something that went wrong outside the compiler. */
  enum Notice derives CanEqual {
    case StorageUnavailable(detail: String)
    case SaveFailed(detail: String)
    case ChangedElsewhere
    case CannotRename(problem: Project.Problem)

    def message: String =
      this match {
        case StorageUnavailable(detail) =>
          s"This browser's storage could not be read, so nothing is saved: $detail"
        case SaveFailed(detail) =>
          s"A change could not be saved to this browser's storage, and may be gone after a reload: $detail"
        case ChangedElsewhere =>
          "Another tab changed the saved branches. Reload to see them; saving from this tab replaces the branches it has open."
        case CannotRename(problem) =>
          s"The tab cannot be renamed: ${problem.message}"
      }
  }

  def starting(
      workspace: Workspace,
      saving: Saving,
      notice: Option[Notice]
  ): State =
    State(
      workspace,
      Run.Idle,
      Inspection.first,
      Prompt.Closed,
      notice,
      saving,
      Compiler.emptyFileSystem
    )
}
