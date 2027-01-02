package dev.bosatsu.jsui

import cats.data.{NonEmptyList, NonEmptyMap}
import cats.syntax.all._
import scala.collection.immutable.SortedMap

/** Every saved branch: the one being worked on, and the rest. Holding the
  * current branch apart is what makes "there is always a current branch" true
  * by construction. `others` never holds `current`.
  */
final case class Workspace private (
    current: BranchName,
    project: Project,
    others: SortedMap[BranchName, Project]
) derives CanEqual {

  def branches: NonEmptyMap[BranchName, Project] =
    NonEmptyMap((current, project), others)

  /** Every branch, in name order. */
  def names: NonEmptyList[BranchName] =
    branches.keys.toNonEmptyList

  def mapProject(fn: Project => Project): Workspace =
    copy(project = fn(project))

  /** Work on another branch, if there is one of that name. */
  def switchTo(name: BranchName): Option[Workspace] =
    if (name === current) Some(this)
    else
      others.get(name).map { next =>
        Workspace(name, next, (others - name).updated(current, project))
      }

  /** A copy of the current branch under a new name, which becomes current. */
  def fork(name: BranchName): Either[Workspace.Problem, Workspace] =
    if ((name === current) || others.contains(name))
      Left(Workspace.Problem.BranchExists(name))
    else Right(Workspace(name, project, others.updated(current, project)))

  def renameCurrent(name: BranchName): Either[Workspace.Problem, Workspace] =
    if (name === current) Right(this)
    else if (others.contains(name)) Left(Workspace.Problem.BranchExists(name))
    else Right(copy(current = name))

  /** Without the current branch. The first of the rest becomes current. */
  def deleteCurrent: Either[Workspace.Problem, Workspace] =
    others.headOption match {
      case Some((next, nextProject)) =>
        Right(Workspace(next, nextProject, others - next))
      case None => Left(Workspace.Problem.LastBranch)
    }
}

object Workspace {

  /** Why a workspace cannot change as asked. */
  enum Problem derives CanEqual {
    case BranchExists(name: BranchName)
    case LastBranch

    def message: String =
      this match {
        case BranchExists(name) => show"there is already a branch named $name"
        case LastBranch         => "the only branch cannot be deleted"
      }
  }

  def single(name: BranchName, project: Project): Workspace =
    Workspace(name, project, SortedMap.empty)

  /** `front` becomes current when it names one of `branches`; otherwise the
    * first branch does.
    */
  def fromBranches(
      branches: NonEmptyMap[BranchName, Project],
      front: Option[BranchName]
  ): Workspace = {
    val all = branches.toSortedMap
    val (name, project) =
      front.flatMap(n => all.get(n).map((n, _))).getOrElse(branches.head)
    Workspace(name, project, all - name)
  }

  /** What a first visit opens. */
  val starter: Workspace = single(BranchName.main, Project.blank)
}
