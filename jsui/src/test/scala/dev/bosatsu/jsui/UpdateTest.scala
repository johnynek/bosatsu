package dev.bosatsu.jsui

import cats.data.{Chain, NonEmptyList}
import cats.syntax.all._
import dev.bosatsu.{MemoryMain, PackageName}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.concurrent.duration.DurationInt
import State.{Notice, Prompt, Run, Saving}
import Storage.Write

class UpdateTest extends munit.ScalaCheckSuite {
  import Gens.{
    Disk,
    branch,
    demo,
    demoWorkspace,
    entriesOf,
    flakyStore,
    noEntries,
    pureStore
  }

  private val idea = branch("idea")
  private val util = PackageName.parts("Demo", "Util")
  private val passed = Compiler.Result.Succeeded("1 passed")

  // A page whose workspace is already in storage.
  private def saved(workspace: Workspace): State =
    State.starting(workspace, Saving.On, None)

  private val starting: State = saved(demoWorkspace)

  // A file system that can be told from the empty one.
  private val marker = Chain.one("marker")
  private val marked: MemoryMain.State =
    Compiler.emptyFileSystem
      .withFile(marker, MemoryMain.FileContent.Str("left by a run")) match {
      case Some(fileSystem) => fileSystem
      case None             => fail("could not write the marker")
    }

  private def isMarked(state: State): Boolean =
    state.fileSystem.get(marker).isDefined

  private def after(state: State, actions: Action*): (State, List[Effect]) =
    actions.foldLeft((state, List.empty[Effect])) {
      case ((state, effects), action) =>
        val (next, more) = Update(action, state)
        (next, effects ::: more)
    }

  private def saves(effects: List[Effect]): List[NonEmptyList[Write]] =
    effects.collect { case Effect.Save(writes) => writes }

  private def isRemoval(write: Write): Boolean =
    write match {
      case Write.RemoveBranch(_)                 => true
      case Write.Branch(_, _) | Write.Current(_) => false
    }

  // What a store holds after the saves, none of which fails.
  private def stored(
      effects: List[Effect],
      entries: Map[String, String]
  ): Map[String, String] =
    saves(effects).traverse_(Storage.commit(pureStore, _)).runS(entries).value

  // A page as it opens: already saved, or with nothing saved yet.
  private val opened: Gen[(State, Map[String, String])] =
    Gens.workspace.flatMap { workspace =>
      Gen.oneOf(
        (saved(workspace), entriesOf(workspace)),
        (State.starting(workspace, Saving.Owed, None), noEntries)
      )
    }

  property("once saving, storage holds exactly the workspace on the page") {
    forAll(opened, Gen.listOf(Gens.action)) {
      case ((start, entries), actions) =>
        val (state, effects) = after(start, actions*)
        state.saving match {
          case Saving.On =>
            assertEquals(stored(effects, entries), entriesOf(state.workspace))
          case Saving.Owed =>
            // What is owed is paid by the next change, or by asking.
            val (paid, more) = after(state, Action.SaveAll)
            assertEquals(paid.saving, Saving.On)
            assertEquals(
              stored(effects ::: more, entries),
              entriesOf(state.workspace)
            )
          case Saving.Off => fail("saving was never off")
        }
    }
  }

  property("nothing a save takes away is still wanted, and it goes last") {
    forAll(opened, Gen.listOf(Gens.action)) { case ((start, _), actions) =>
      val steps = actions.scanLeft((start, List.empty[Effect])) {
        case ((state, _), action) => Update(action, state)
      }
      steps.foreach { case (state, effects) =>
        saves(effects).foreach { writes =>
          // A save that fails part way has added entries, never removed one.
          val (kept, removed) = writes.toList.span(w => !isRemoval(w))
          assert(removed.forall(isRemoval), writes)
          assert(kept.nonEmpty || removed.nonEmpty)
          removed.foreach {
            case Write.RemoveBranch(name) =>
              assert(!state.workspace.branches.contains(name), writes)
            case Write.Branch(_, _) | Write.Current(_) => ()
          }
        }
      }
    }
  }

  property("after failed saves, one that works leaves every branch readable") {
    val failures = Gen.listOf(Gen.frequency((3, false), (1, true)))
    forAll(opened, Gen.listOf(Gens.action), failures) {
      case ((start, entries), actions, script) =>
        // The page with a store that fails by the script, each failure told
        // to the page before anything else happens.
        def perform(
            state: State,
            disk: Disk,
            effects: List[Effect]
        ): (State, Disk) =
          saves(effects).foldLeft((state, disk)) {
            case ((state, disk), writes) =>
              Storage.commit(flakyStore, writes).value.run(disk).value match {
                case (next, Right(()))    => (state, next)
                case (next, Left(detail)) =>
                  (Update(Action.StorageFailed(detail), state)._1, next)
              }
          }

        val (state, disk) =
          actions.foldLeft((start, Disk(entries, script))) {
            case ((state, disk), action) =>
              val (next, effects) = Update(action, state)
              perform(next, disk, effects)
          }
        // The store stops failing, and everything is saved again.
        val (asked, effects) = after(state, Action.SaveAll)
        val (last, working) = perform(asked, disk.copy(script = Nil), effects)

        val loaded = Storage.load(pureStore).runA(working.entries).value
        assert(loaded.saved)
        assertEquals(loaded.workspace.current, last.workspace.current)
        // A branch whose removal failed may be left over, but every branch on
        // the page is there as the page has it.
        last.workspace.branches.toSortedMap.foreach { case (name, project) =>
          assertEquals(loaded.workspace.branches(name), Some(project))
        }
    }
  }

  property("with saving off, nothing is ever written") {
    forAll(Gens.workspace, Gen.listOf(Gens.action)) { (workspace, actions) =>
      val (state, effects) =
        after(State.starting(workspace, Saving.Off, None), actions*)
      assertEquals(saves(effects), Nil)
      assertEquals(state.saving, Saving.Off)
    }
  }

  property("the compiler is asked for one run at a time") {
    forAll(Gens.workspace, Gen.listOf(Gens.action)) { (workspace, actions) =>
      // Each state on the way, with what was asked for on leaving it.
      val steps = actions.scanLeft((saved(workspace), 0)) {
        case ((state, _), action) =>
          val (next, effects) = Update(action, state)
          val asked = effects.count {
            case Effect.RunCommand(_, _, _)       => true
            case Effect.Save(_) | Effect.Focus(_) => false
          }
          (next, asked)
      }
      steps.zip(steps.drop(1)).foreach { case ((before, _), (_, asked)) =>
        before.run match {
          case Run.Running(_) | Run.Abandoned(_) => assertEquals(asked, 0)
          case Run.Idle | Run.Finished(_, _, _)  => assert(asked <= 1)
        }
      }
    }
  }

  test("typing saves the branch being typed in") {
    val (state, effects) = after(starting, Action.CodeEntered("package X\n"))
    assertEquals(state.workspace.project.activeText, "package X\n")
    assertEquals(
      saves(effects),
      List(
        NonEmptyList.one(Write.Branch(BranchName.main, state.workspace.project))
      )
    )
  }

  test("choosing a tab fronts its package and saves which is in front") {
    val (state, effects) = after(starting, Action.SelectPackage(util))
    assertEquals(state.workspace.project.active, util)
    assertEquals(
      saves(effects),
      List(
        NonEmptyList.one(Write.Branch(BranchName.main, state.workspace.project))
      )
    )
    val (same, none) =
      after(state, Action.SelectPackage(PackageName.parts("No")))
    assertEquals(same.workspace, state.workspace)
    assertEquals(none, Nil)
  }

  test("answering the fork prompt writes the branch, then makes it current") {
    val (asked, focus) = after(
      starting,
      Action.OpenPrompt(Prompt.ForkBranch("")),
      Action.PromptShown,
      Action.PromptEdited("idea")
    )
    assertEquals(asked.prompt, Prompt.ForkBranch("idea"))
    assertEquals(focus, List(Effect.Focus(ElementId.PromptInput)))

    val (state, effects) = after(asked, Action.PromptSubmitted)
    assertEquals(state.prompt, Prompt.Closed)
    assertEquals(state.workspace.current, idea)
    assertEquals(state.workspace.names.toList, List(idea, BranchName.main))
    assertEquals(
      effects,
      List(
        Effect.Save(
          NonEmptyList.of(Write.Branch(idea, demo), Write.Current(idea))
        )
      )
    )
  }

  test("a question already open is not asked again, so its answer stays") {
    val (typed, _) = after(
      starting,
      Action.OpenPrompt(Prompt.ForkBranch("")),
      Action.PromptEdited("ide")
    )
    assertEquals(
      after(typed, Action.OpenPrompt(Prompt.ForkBranch("")))._1.prompt,
      Prompt.ForkBranch("ide")
    )
    // Another question takes its place.
    assertEquals(
      after(typed, Action.OpenPrompt(Prompt.RenameBranch("main")))._1.prompt,
      Prompt.RenameBranch("main")
    )
    assertEquals(
      after(typed, Action.OpenPrompt(Prompt.DeleteBranch))._1.prompt,
      Prompt.DeleteBranch
    )
  }

  test("an answer that cannot be used leaves the prompt open, and says why") {
    List(
      Prompt.ForkBranch("main") ->
        Update.Refusal.InWorkspace(
          Workspace.Problem.BranchExists(BranchName.main)
        ),
      Prompt.ForkBranch("try idea") ->
        Update.Refusal.NotABranchName(BranchName.Invalid.BadCharacter(' ')),
      Prompt.RenameBranch("") ->
        Update.Refusal.NotABranchName(BranchName.Invalid.Empty),
      Prompt.NewPackage("Demo/Util") ->
        Update.Refusal.InProject(Project.Problem.AlreadyExists(util)),
      Prompt.NewPackage("demo") -> Update.Refusal.NotAPackageName("demo"),
      Prompt.NewPackage("  ") -> Update.Refusal.NotAPackageName(""),
      Prompt.DeletePackage(PackageName.parts("Gone")) ->
        Update.Refusal.InProject(
          Project.Problem.NoSuchPackage(PackageName.parts("Gone"))
        ),
      Prompt.DeleteBranch ->
        Update.Refusal.InWorkspace(Workspace.Problem.LastBranch),
      Prompt.Closed -> Update.Refusal.NothingAsked
    ).foreach { case (prompt, refusal) =>
      assertEquals(
        Update.submission(prompt, demoWorkspace).left.toOption,
        Some(refusal)
      )
      assert(refusal.message.nonEmpty)
      val (state, effects) =
        after(starting, Action.OpenPrompt(prompt), Action.PromptSubmitted)
      assertEquals(state.prompt, prompt)
      assertEquals(state.workspace, demoWorkspace)
      assertEquals(effects, Nil)
    }
    assertEquals(
      Update.Refusal.NotAPackageName("").message,
      "a package needs a name"
    )
    assert(Update.Refusal.NotAPackageName("demo").message.contains("demo"))
  }

  test("a new package starts with its package line and comes to the front") {
    val extra = PackageName.parts("Demo", "Extra")
    val (state, effects) = after(
      starting,
      Action.OpenPrompt(Prompt.NewPackage(" Demo/Extra ")),
      Action.PromptSubmitted
    )
    assertEquals(state.workspace.project.active, extra)
    assertEquals(state.workspace.project.activeText, "package Demo/Extra\n\n")
    assertEquals(state.workspace.project.mismatch, None)
    assertEquals(
      saves(effects),
      List(
        NonEmptyList.one(Write.Branch(BranchName.main, state.workspace.project))
      )
    )
  }

  test("deleting a package takes out that one, and the last cannot go") {
    val (state, effects) = after(
      starting,
      Action.OpenPrompt(Prompt.DeletePackage(util)),
      Action.PromptSubmitted
    )
    assertEquals(
      state.workspace.project.names.toList,
      List(PackageName.parts("Demo", "Main"))
    )
    assertEquals(state.prompt, Prompt.Closed)
    assertEquals(
      saves(effects),
      List(
        NonEmptyList.one(Write.Branch(BranchName.main, state.workspace.project))
      )
    )
    val last = Prompt.DeletePackage(PackageName.parts("Demo", "Main"))
    val refusal = Update.submission(last, state.workspace).left.toOption
    assertEquals(
      refusal,
      Some(Update.Refusal.InProject(Project.Problem.LastPackage))
    )
    assertEquals(
      refusal.map(_.message),
      Some("a branch keeps at least one package")
    )
  }

  test("renaming a branch writes the new entry before the old one goes") {
    val (state, effects) = after(
      starting,
      Action.OpenPrompt(Prompt.RenameBranch("idea")),
      Action.PromptSubmitted
    )
    assertEquals(state.workspace, Workspace.single(idea, demo))
    assertEquals(
      effects,
      List(
        Effect.Save(
          NonEmptyList.of(
            Write.Branch(idea, demo),
            Write.Current(idea),
            Write.RemoveBranch(BranchName.main)
          )
        )
      )
    )
    // Its own name is no change at all.
    val (same, none) = after(
      state,
      Action.OpenPrompt(Prompt.RenameBranch("idea")),
      Action.PromptSubmitted
    )
    assertEquals(same.workspace, state.workspace)
    assertEquals(none, Nil)
  }

  test("deleting a branch stops pointing at it before its entry goes") {
    val (forked, _) = after(
      starting,
      Action.OpenPrompt(Prompt.ForkBranch("idea")),
      Action.PromptSubmitted
    )
    val (state, effects) = after(
      forked,
      Action.OpenPrompt(Prompt.DeleteBranch),
      Action.PromptSubmitted
    )
    assertEquals(state.workspace, demoWorkspace)
    assertEquals(
      effects,
      List(
        Effect.Save(
          NonEmptyList.of(
            Write.Current(BranchName.main),
            Write.RemoveBranch(idea)
          )
        )
      )
    )
  }

  test("a workspace not yet saved is saved whole by the first change") {
    val unsaved = State.starting(demoWorkspace, Saving.Owed, None)
    // Looking around changes nothing, so nothing is written yet.
    val (looked, nothing) = after(
      unsaved,
      Action.OpenPrompt(Prompt.ForkBranch("idea")),
      Action.PromptCancelled,
      Action.Run(Cmd.Test)
    )
    assertEquals(saves(nothing), Nil)
    assertEquals(looked.saving, Saving.Owed)

    // Forking writes main too, which no change has touched.
    val (state, effects) = after(
      unsaved,
      Action.OpenPrompt(Prompt.ForkBranch("idea")),
      Action.PromptSubmitted
    )
    assertEquals(state.saving, Saving.On)
    assertEquals(
      saves(effects),
      List(
        NonEmptyList.of(
          Write.Branch(idea, demo),
          Write.Branch(BranchName.main, demo),
          Write.Current(idea)
        )
      )
    )
    // From then on a change writes what it changed.
    val (_, next) = after(state, Action.CodeEntered("package X\n"))
    assertEquals(saves(next).map(_.size), List(1))
  }

  test("after a failed save the next change writes every branch") {
    val (forked, _) = after(
      starting,
      Action.OpenPrompt(Prompt.ForkBranch("idea")),
      Action.PromptSubmitted
    )
    val (failed, none) =
      after(forked, Action.StorageFailed("the store is full"))
    assertEquals(none, Nil)
    assertEquals(failed.saving, Saving.Owed)
    assertEquals(failed.notice, Some(Notice.SaveFailed("the store is full")))
    assert(failed.notice.exists(_.message.contains("the store is full")))

    // The change is a rename: everything is written, then the old name goes.
    val (state, effects) = after(
      failed,
      Action.OpenPrompt(Prompt.RenameBranch("plan")),
      Action.PromptSubmitted
    )
    val plan = branch("plan")
    assertEquals(state.saving, Saving.On)
    assertEquals(
      saves(effects),
      List(
        NonEmptyList.of(
          Write.Branch(BranchName.main, demo),
          Write.Branch(plan, demo),
          Write.Current(plan),
          Write.RemoveBranch(idea)
        )
      )
    )
  }

  test("saving again writes every branch and takes the notice down") {
    val (failed, _) = after(starting, Action.StorageFailed("the store is full"))
    val (state, effects) = after(failed, Action.SaveAll)
    assertEquals(state.saving, Saving.On)
    assertEquals(state.notice, None)
    assertEquals(saves(effects), List(Storage.writesFor(demoWorkspace)))

    // With storage off there is nothing to save to.
    val off = State.starting(demoWorkspace, Saving.Off, None)
    assertEquals(after(off, Action.SaveAll)._2, Nil)
    val (still, _) = after(off, Action.StorageFailed("no"))
    assertEquals(still.saving, Saving.Off)
  }

  test("a change from another tab is said, and changes nothing else") {
    val (state, effects) = after(starting, Action.StorageChangedElsewhere)
    assertEquals(state.notice, Some(Notice.ChangedElsewhere))
    assertEquals(state.workspace, starting.workspace)
    assertEquals(state.saving, Saving.On)
    assertEquals(effects, Nil)
    assertEquals(after(state, Action.NoticeDismissed)._1.notice, None)
  }

  test("only prompts that ask for text take typing, and cancel closes any") {
    List(
      Prompt.NewPackage("a") -> Prompt.NewPackage("b"),
      Prompt.ForkBranch("a") -> Prompt.ForkBranch("b"),
      Prompt.RenameBranch("a") -> Prompt.RenameBranch("b"),
      Prompt.DeleteBranch -> Prompt.DeleteBranch,
      Prompt.DeletePackage(util) -> Prompt.DeletePackage(util),
      Prompt.Closed -> Prompt.Closed
    ).foreach { case (open, typedInto) =>
      val (typed, _) =
        after(starting, Action.OpenPrompt(open), Action.PromptEdited("b"))
      assertEquals(typed.prompt, typedInto)
      val (cancelled, effects) = after(typed, Action.PromptCancelled)
      assertEquals(cancelled.prompt, Prompt.Closed)
      assertEquals(cancelled.workspace, demoWorkspace)
      assertEquals(effects, Nil)
    }
  }

  test("renaming a tab to its package line, unless that name is taken") {
    val (declared, _) =
      after(starting, Action.CodeEntered("package Demo/Other\n"))
    val (renamed, effects) = after(declared, Action.RenameToDeclared)
    assertEquals(
      renamed.workspace.project.active,
      PackageName.parts("Demo", "Other")
    )
    assertEquals(renamed.workspace.project.mismatch, None)
    assertEquals(
      saves(effects),
      List(
        NonEmptyList.one(
          Write.Branch(BranchName.main, renamed.workspace.project)
        )
      )
    )

    val (taken, _) = after(starting, Action.CodeEntered("package Demo/Util\n"))
    val (refused, none) = after(taken, Action.RenameToDeclared)
    val nameTaken = Notice.CannotRename(Project.Problem.AlreadyExists(util))
    assertEquals(refused.workspace, taken.workspace)
    assertEquals(refused.notice, Some(nameTaken))
    assertEquals(
      nameTaken.message,
      "The tab cannot be renamed: there is already a package named Demo/Util"
    )
    assertEquals(none, Nil)

    // With no mismatch there is nothing to do.
    assertEquals(after(starting, Action.RenameToDeclared)._2, Nil)
  }

  test(
    "a run is given the project and the file system, and one runs at a time"
  ) {
    val (running, effects) = after(starting, Action.Run(Cmd.Test))
    assertEquals(running.run, Run.Running(Cmd.Test))
    effects match {
      case Effect.RunCommand(Cmd.Test, project, _) :: Nil =>
        assertEquals(project, demo)
      case other => fail(s"expected one run, got: $other")
    }
    val (still, none) = after(running, Action.Run(Cmd.Eval))
    assertEquals(still.run, Run.Running(Cmd.Test))
    assertEquals(none, Nil)
  }

  test("a finished run shows its answer and keeps what it left for the next") {
    val (finished, _) = after(
      starting,
      Action.Run(Cmd.Test),
      Action.CmdCompleted(Cmd.Test, passed, 7.millis, marked)
    )
    assertEquals(finished.run, Run.Finished(Cmd.Test, passed, 7.millis))
    assert(isMarked(finished))
    after(finished, Action.Run(Cmd.Eval))._2 match {
      case Effect.RunCommand(Cmd.Eval, _, fileSystem) :: Nil =>
        assert(fileSystem.get(marker).isDefined)
      case other => fail(s"expected one run, got: $other")
    }
  }

  test("an answer for a branch the page has left is not shown") {
    val (forked, _) = after(
      starting,
      Action.OpenPrompt(Prompt.ForkBranch("idea")),
      Action.PromptSubmitted
    )
    val (left, _) =
      after(forked, Action.Run(Cmd.Test), Action.SwitchBranch(BranchName.main))
    assertEquals(left.run, Run.Abandoned(Cmd.Test))
    // The compiler is still busy.
    assertEquals(after(left, Action.Run(Cmd.Test))._2, Nil)
    // Coming back does not make the answer this branch's again.
    assertEquals(
      after(left, Action.SwitchBranch(idea))._1.run,
      Run.Abandoned(Cmd.Test)
    )

    val (answered, _) =
      after(left, Action.CmdCompleted(Cmd.Test, passed, 7.millis, marked))
    assertEquals(answered.run, Run.Idle)
    // The cache it left is still worth keeping.
    assert(isMarked(answered))
  }

  test(
    "leaving a branch, by switching or deleting, clears what a run printed"
  ) {
    val (finished, _) = after(
      starting,
      Action.OpenPrompt(Prompt.ForkBranch("idea")),
      Action.PromptSubmitted,
      Action.Run(Cmd.Test),
      Action.CmdCompleted(Cmd.Test, passed, 7.millis, marked)
    )
    assertEquals(finished.run, Run.Finished(Cmd.Test, passed, 7.millis))
    val (switched, effects) =
      after(finished, Action.SwitchBranch(BranchName.main))
    assertEquals(switched.run, Run.Idle)
    assertEquals(switched.workspace.current, BranchName.main)
    assertEquals(
      saves(effects),
      List(NonEmptyList.one(Write.Current(BranchName.main)))
    )
    val (deleted, _) = after(
      finished,
      Action.OpenPrompt(Prompt.DeleteBranch),
      Action.PromptSubmitted
    )
    assertEquals(deleted.run, Run.Idle)

    // The branch it is already on, or one that is not there: nothing happens.
    List(idea, branch("nowhere")).foreach { name =>
      val (same, none) = after(finished, Action.SwitchBranch(name))
      assertEquals(same.run, finished.run)
      assertEquals(same.workspace, finished.workspace)
      assertEquals(none, Nil)
    }
  }

  property(
    "what is inspected next is the last inspection the compiler was asked for"
  ) {
    forAll(Gens.workspace, Gen.listOf(Gens.action)) { (workspace, actions) =>
      val start = saved(workspace)
      val (end, asked) = actions.foldLeft((start, start.inspection)) {
        case ((state, last), action) =>
          val (next, effects) = Update(action, state)
          val inspections = effects.collect {
            case Effect.RunCommand(Cmd.Inspect(what), _, _) => what
          }
          (next, inspections.lastOption.getOrElse(last))
      }
      assertEquals(end.inspection, asked)
    }
  }

  test("the page remembers what was inspected, through other runs") {
    assertEquals(starting.inspection, Inspection.first)
    val matchless = Inspection.Matchless(Inspection.Level.Unoptimized)
    val (inspecting, effects) =
      after(starting, Action.Run(Cmd.Inspect(matchless)))
    assertEquals(inspecting.inspection, matchless)
    assertEquals(inspecting.run, Run.Running(Cmd.Inspect(matchless)))
    assertEquals(inspecting.run.inspected, Some(matchless))
    effects match {
      case Effect.RunCommand(Cmd.Inspect(asked), project, _) :: Nil =>
        assertEquals(asked, matchless)
        assertEquals(project, demo)
      case other => fail(s"expected one run, got: $other")
    }
    // One that could not start, because the compiler is busy, is not it.
    val (busy, none) = after(inspecting, Action.Run(Cmd.Inspect(Inspection.C)))
    assertEquals(busy.inspection, matchless)
    assertEquals(none, Nil)

    val (inspected, _) = after(
      inspecting,
      Action.CmdCompleted(Cmd.Inspect(matchless), passed, 7.millis, marked)
    )
    assertEquals(inspected.run.inspected, Some(matchless))

    val (tested, _) = after(
      inspected,
      Action.Run(Cmd.Test),
      Action.CmdCompleted(Cmd.Test, passed, 7.millis, marked)
    )
    assertEquals(tested.run, Run.Finished(Cmd.Test, passed, 7.millis))
    assertEquals(tested.inspection, matchless)
    // What is shown is the test's answer, though the page still remembers.
    assertEquals(tested.run.inspected, None)
  }

  test("only an inspection that was asked for here, and not left, is shown") {
    val matchless = Inspection.Matchless(Inspection.Level.Optimized)
    assertEquals(starting.run.inspected, None)
    assertEquals(Run.Running(Cmd.Eval).inspected, None)
    assertEquals(Run.Finished(Cmd.Test, passed, 7.millis).inspected, None)
    val (forked, _) = after(
      starting,
      Action.OpenPrompt(Prompt.ForkBranch("idea")),
      Action.PromptSubmitted,
      Action.Run(Cmd.Inspect(matchless))
    )
    assertEquals(forked.run.inspected, Some(matchless))
    val (left, _) = after(forked, Action.SwitchBranch(BranchName.main))
    assertEquals(left.run, Run.Abandoned(Cmd.Inspect(matchless)))
    assertEquals(left.run.inspected, None)
  }

  property("a branch or a package can be deleted when it is not the only one") {
    forAll(Gens.workspace) { workspace =>
      // The page greys a Delete whose prompt could only be refused.
      assertEquals(
        Update.submission(Prompt.DeleteBranch, workspace).isRight,
        workspace.names.size > 1
      )
      val project = workspace.project
      assertEquals(
        Update
          .submission(Prompt.DeletePackage(project.active), workspace)
          .isRight,
        project.names.size > 1
      )
    }
  }

  test("why the only branch or package stays is said in words") {
    def refused(prompt: Prompt, workspace: Workspace): String =
      Update.submission(prompt, workspace) match {
        case Left(why) => why.message
        case Right(_)  => fail(s"expected a refusal of $prompt")
      }
    val lone = Workspace.single(BranchName.main, Project.blank)
    assertEquals(
      refused(Prompt.DeleteBranch, lone),
      "the only branch cannot be deleted"
    )
    assertEquals(
      refused(Prompt.DeletePackage(lone.project.active), lone),
      "a branch keeps at least one package"
    )
  }

  test("an answer nobody asked for shows nothing") {
    val (state, effects) =
      after(starting, Action.CmdCompleted(Cmd.Test, passed, 7.millis, marked))
    assertEquals(state.run, Run.Idle)
    assertEquals(effects, Nil)
  }
}
