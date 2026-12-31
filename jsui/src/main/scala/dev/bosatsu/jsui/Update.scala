package dev.bosatsu.jsui

import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.PackageName
import State.{Notice, Prompt, Run, Saving}
import Storage.Write

/** How the page changes: the next state and what to ask of the world, as a
  * function of what happened and the state it happened in.
  */
object Update {

  /** Why the open prompt cannot be submitted. */
  enum Refusal derives CanEqual {
    case NothingAsked
    case NotAPackageName(text: String)
    case NotABranchName(why: BranchName.Invalid)
    case InProject(problem: Project.Problem)
    case InWorkspace(problem: Workspace.Problem)

    def message: String =
      this match {
        case NothingAsked          => "there is nothing to answer"
        case NotAPackageName(text) =>
          if (text.isEmpty) "a package needs a name"
          else
            s"a package name is capitalized words joined by '/', like Demo/Util, not: $text"
        case NotABranchName(why)  => why.message
        case InProject(problem)   => problem.message
        case InWorkspace(problem) => problem.message
      }
  }

  private def currentBranch(workspace: Workspace): Write =
    Write.Branch(workspace.current, workspace.project)

  private def packageName(text: String): Either[Refusal, PackageName] = {
    val trimmed = text.trim
    PackageName.parse(trimmed).toRight(Refusal.NotAPackageName(trimmed))
  }

  private def branchName(text: String): Either[Refusal, BranchName] =
    BranchName.parse(text).leftMap(Refusal.NotABranchName(_))

  /** What answering the open prompt would do: the workspace after it and what
    * to write, in order, for storage to hold it; or why it cannot be answered
    * as it stands.
    */
  def submission(
      prompt: Prompt,
      workspace: Workspace
  ): Either[Refusal, (Workspace, List[Write])] =
    prompt match {
      case Prompt.Closed           => Left(Refusal.NothingAsked)
      case Prompt.NewPackage(text) =>
        for {
          name <- packageName(text)
          project <- workspace.project
            // A new package shows how a package says its name.
            .add(name, Project.packageLine(name))
            .leftMap(Refusal.InProject(_))
          next = workspace.mapProject(_ => project)
        } yield (next, currentBranch(next) :: Nil)
      case Prompt.DeletePackage(name) =>
        workspace.project
          .remove(name)
          .leftMap(Refusal.InProject(_))
          .map { project =>
            val next = workspace.mapProject(_ => project)
            (next, currentBranch(next) :: Nil)
          }
      case Prompt.ForkBranch(text) =>
        for {
          name <- branchName(text)
          next <- workspace.fork(name).leftMap(Refusal.InWorkspace(_))
        } yield (next, currentBranch(next) :: Write.Current(name) :: Nil)
      case Prompt.RenameBranch(text) =>
        for {
          name <- branchName(text)
          next <- workspace.renameCurrent(name).leftMap(Refusal.InWorkspace(_))
        } yield
          if (name === workspace.current) (next, Nil)
          else
            (
              next,
              // The entry under the new name is written before the old one
              // goes: if that write fails, or the page closes after it, the
              // branch is still there under one name or both.
              currentBranch(next) ::
                Write.Current(name) ::
                Write.RemoveBranch(workspace.current) ::
                Nil
            )
      case Prompt.DeleteBranch =>
        workspace.deleteCurrent
          .leftMap(Refusal.InWorkspace(_))
          .map { next =>
            (
              next,
              Write.Current(next.current) ::
                Write.RemoveBranch(workspace.current) ::
                Nil
            )
          }
    }

  private def edited(prompt: Prompt, text: String): Prompt =
    prompt match {
      case Prompt.NewPackage(_)   => Prompt.NewPackage(text)
      case Prompt.ForkBranch(_)   => Prompt.ForkBranch(text)
      case Prompt.RenameBranch(_) => Prompt.RenameBranch(text)
      case Prompt.Closed | Prompt.DeleteBranch | Prompt.DeletePackage(_) =>
        prompt
    }

  private def sameQuestion(open: Prompt, asked: Prompt): Boolean =
    (open, asked) match {
      case (Prompt.NewPackage(_), Prompt.NewPackage(_)) |
          (Prompt.ForkBranch(_), Prompt.ForkBranch(_)) |
          (Prompt.RenameBranch(_), Prompt.RenameBranch(_)) =>
        true
      case _ => false
    }

  // What a run printed was about the branch being left, and so is the answer
  // of a run still going.
  private def leaving(run: Run): Run =
    run match {
      case Run.Running(cmd)                 => Run.Abandoned(cmd)
      case abandoned @ Run.Abandoned(_)     => abandoned
      case Run.Idle | Run.Finished(_, _, _) => Run.Idle
    }

  /** The state with `next` as its workspace, and the save that takes storage
    * there. `writes` is what changed, in the order to write it.
    */
  private def changed(
      state: State,
      next: Workspace,
      writes: List[Write]
  ): (State, List[Effect]) = {
    val moved = state.copy(workspace = next)
    NonEmptyList.fromList(writes) match {
      case None           => (moved, Nil)
      case Some(nonEmpty) =>
        state.saving match {
          case Saving.Off  => (moved, Nil)
          case Saving.On   => (moved, Effect.Save(nonEmpty) :: Nil)
          case Saving.Owed =>
            // Storage may be missing more than this change. Every branch is
            // written, then what this change takes away is taken away. If
            // that fails too, the failure makes the save owed again.
            val removals = writes.collect {
              case remove @ Write.RemoveBranch(_) =>
                remove
            }
            (
              moved.copy(saving = Saving.On),
              Effect.Save(Storage.writesFor(next) ++ removals) :: Nil
            )
        }
    }
  }

  def apply(action: Action, state: State): (State, List[Effect]) =
    action match {
      case Action.CodeEntered(text) =>
        val next = state.workspace.mapProject(_.edit(text))
        changed(state, next, currentBranch(next) :: Nil)

      case Action.SelectPackage(name) =>
        state.workspace.project.select(name) match {
          case Some(project) =>
            val next = state.workspace.mapProject(_ => project)
            // Which package is in front is saved with the branch.
            changed(state, next, currentBranch(next) :: Nil)
          case None => (state, Nil)
        }

      case Action.RenameToDeclared =>
        val project = state.workspace.project
        project.mismatch match {
          case None       => (state, Nil)
          case Some(name) =>
            project.renameActive(name) match {
              case Right(renamed) =>
                val next = state.workspace.mapProject(_ => renamed)
                changed(state, next, currentBranch(next) :: Nil)
              case Left(problem) =>
                (state.copy(notice = Some(Notice.CannotRename(problem))), Nil)
            }
        }

      case Action.SwitchBranch(name) =>
        state.workspace.switchTo(name) match {
          case Some(next) if name =!= state.workspace.current =>
            changed(
              state.copy(prompt = Prompt.Closed, run = leaving(state.run)),
              next,
              Write.Current(name) :: Nil
            )
          case _ => (state, Nil)
        }

      case Action.OpenPrompt(prompt) =>
        // A question that is already open is not asked again: what has been
        // typed in answer to it stays.
        if (sameQuestion(state.prompt, prompt)) (state, Nil)
        else (state.copy(prompt = prompt), Nil)

      case Action.PromptShown =>
        (state, Effect.Focus(ElementId.PromptInput) :: Nil)

      case Action.PromptEdited(text) =>
        (state.copy(prompt = edited(state.prompt, text)), Nil)

      case Action.PromptCancelled =>
        (state.copy(prompt = Prompt.Closed), Nil)

      case Action.PromptSubmitted =>
        submission(state.prompt, state.workspace) match {
          case Right((next, writes)) =>
            val run = state.prompt match {
              case Prompt.DeleteBranch => leaving(state.run)
              case Prompt.Closed | Prompt.NewPackage(_) |
                  Prompt.DeletePackage(_) | Prompt.ForkBranch(_) |
                  Prompt.RenameBranch(_) =>
                state.run
            }
            changed(state.copy(prompt = Prompt.Closed, run = run), next, writes)
          // The prompt stays open and shows why.
          case Left(_) => (state, Nil)
        }

      case Action.Run(cmd) =>
        state.run match {
          // One run at a time.
          case Run.Running(_) | Run.Abandoned(_) => (state, Nil)
          case Run.Idle | Run.Finished(_, _, _)  =>
            (
              state.copy(
                run = Run.Running(cmd),
                inspection = cmd match {
                  case Cmd.Inspect(asked) => asked
                  case Cmd.Eval | Cmd.Run | Cmd.Json | Cmd.Yaml | Cmd.Test =>
                    state.inspection
                }
              ),
              Effect.RunCommand(
                cmd,
                state.workspace.project,
                state.fileSystem
              ) :: Nil
            )
        }

      case Action.CmdCompleted(cmd, result, duration, fileSystem) =>
        (
          state.copy(
            run = state.run match {
              case Run.Running(_)   => Run.Finished(cmd, result, duration)
              case Run.Abandoned(_) => Run.Idle
              // No run was asked for: there is nothing this answers.
              case idle @ Run.Idle                  => idle
              case finished @ Run.Finished(_, _, _) => finished
            },
            // The cache is worth keeping whatever the page went on to do.
            fileSystem = fileSystem
          ),
          Nil
        )

      case Action.StorageFailed(detail) =>
        (
          state.copy(
            notice = Some(Notice.SaveFailed(detail)),
            saving = state.saving match {
              case Saving.On | Saving.Owed => Saving.Owed
              case Saving.Off              => Saving.Off
            }
          ),
          Nil
        )

      case Action.StorageChangedElsewhere =>
        (state.copy(notice = Some(Notice.ChangedElsewhere)), Nil)

      case Action.SaveAll =>
        state.saving match {
          case Saving.Off              => (state, Nil)
          case Saving.On | Saving.Owed =>
            (
              state.copy(saving = Saving.On, notice = None),
              Effect.Save(Storage.writesFor(state.workspace)) :: Nil
            )
        }

      case Action.NoticeDismissed =>
        (state.copy(notice = None), Nil)
    }
}
