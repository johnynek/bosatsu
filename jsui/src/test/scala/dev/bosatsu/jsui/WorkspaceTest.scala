package dev.bosatsu.jsui

import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class WorkspaceTest extends munit.ScalaCheckSuite {
  import Workspace.Problem

  private def named(workspace: Workspace, name: BranchName): Boolean =
    workspace.branches.contains(name)

  property("fromBranches keeps every branch and makes the named one current") {
    forAll(Gens.branches, Gen.option(Gens.branchName)) { (branches, front) =>
      val workspace = Workspace.fromBranches(branches, front)
      assertEquals(workspace.branches.toSortedMap, branches.toSortedMap)
      assert(!workspace.others.contains(workspace.current))
      val expected = front.filter(branches.contains).getOrElse(branches.head._1)
      assertEquals(workspace.current, expected)
    }
  }

  property("switching changes which branch is current and no branch") {
    forAll(Gens.workspace, Gens.branchName) { (workspace, name) =>
      workspace.switchTo(name) match {
        case Some(switched) =>
          assert(named(workspace, name))
          assertEquals(switched.current, name)
          assertEquals(
            switched.branches.toSortedMap,
            workspace.branches.toSortedMap
          )
          // and back again is where it started
          assertEquals(switched.switchTo(workspace.current), Some(workspace))
        case None => assert(!named(workspace, name))
      }
    }
  }

  property("a fork is the current branch again under a new, current name") {
    forAll(Gens.workspace, Gens.branchName) { (workspace, name) =>
      workspace.fork(name) match {
        case Right(forked) =>
          assert(!named(workspace, name))
          assertEquals(forked.current, name)
          assertEquals(forked.project, workspace.project)
          assertEquals(
            forked.branches.toSortedMap,
            workspace.branches.toSortedMap.updated(name, workspace.project)
          )
        case Left(problem) =>
          assertEquals(problem, Problem.BranchExists(name))
          assert(named(workspace, name))
      }
    }
  }

  property("editing a fork leaves the branch it came from as it was") {
    forAll(Gens.workspace, Gens.branchName, Gens.text) {
      (workspace, name, text) =>
        workspace.fork(name).foreach { forked =>
          val edited = forked.mapProject(_.edit(text))
          assertEquals(
            edited.switchTo(workspace.current).map(_.project),
            Some(workspace.project)
          )
        }
    }
  }

  property("renaming keeps the project and frees the old name") {
    forAll(Gens.workspace, Gens.branchName) { (workspace, name) =>
      workspace.renameCurrent(name) match {
        case Right(renamed) =>
          assertEquals(renamed.current, name)
          assertEquals(renamed.project, workspace.project)
          assertEquals(renamed.others, workspace.others)
        case Left(problem) =>
          assertEquals(problem, Problem.BranchExists(name))
          assert(workspace.others.contains(name))
      }
    }
  }

  property("deleting takes out the current branch, but never the last") {
    forAll(Gens.workspace) { workspace =>
      workspace.deleteCurrent match {
        case Right(deleted) =>
          assertEquals(
            deleted.branches.toSortedMap,
            workspace.others
          )
        case Left(problem) =>
          assertEquals(problem, Problem.LastBranch)
          assert(workspace.others.isEmpty)
      }
    }
  }

  test("a first visit opens one empty package on main") {
    assertEquals(Workspace.starter.current, BranchName.main)
    assertEquals(Workspace.starter.project, Project.blank)
    assert(Workspace.starter.others.isEmpty)
  }
}
