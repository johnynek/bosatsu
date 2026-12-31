package dev.bosatsu.jsui

import cats.data.NonEmptyList
import cats.effect.{IO, Ref, Resource}
import cats.effect.unsafe.implicits.global
import cats.syntax.all._
import dev.bosatsu.CompilerBuildInfo
import io.circe.parser.decode
import scala.concurrent.duration.DurationInt
import State.{Notice, Saving}
import Storage.Write

class StoreTest extends munit.FunSuite {
  import Gens.{branch, demo, demoWorkspace, entriesOf}

  /** A browser that is a few values, and the ways a test looks at them.
    *
    * @param written
    *   each key written or removed, oldest first, with what was written
    * @param elsewhere
    *   as if another page changed a key
    */
  final private case class World(
      browser: Browser,
      entries: IO[Map[String, String]],
      written: IO[List[(String, Option[String])]],
      focused: IO[List[ElementId]],
      elsewhere: Option[String] => IO[Unit]
  )

  /** @param readable
    *   whether storage can be read at all
    * @param refuses
    *   the keys that cannot be written
    */
  private def world(
      holding: Map[String, String],
      readable: Boolean,
      refuses: String => Boolean
  ): IO[World] =
    for {
      entries <- Ref.of[IO, Map[String, String]](holding)
      written <- Ref.of[IO, List[(String, Option[String])]](Nil)
      focused <- Ref.of[IO, List[ElementId]](Nil)
      listeners <- Ref.of[IO, List[Option[String] => IO[Unit]]](Nil)
    } yield {
      def reading[A](read: Map[String, String] => A): IO[A] =
        if (readable) entries.get.map(read)
        else IO.raiseError(new Exception("storage is off"))

      def writing(
          key: String,
          value: Option[String],
          change: Map[String, String] => Map[String, String]
      ): IO[Unit] =
        if (refuses(key)) IO.raiseError(new Exception("the store is full"))
        else entries.update(change) *> written.update((key, value) :: _)

      val browser = new Browser {
        val storage: KeyValue[IO] =
          new KeyValue[IO] {
            def get(key: String): IO[Option[String]] = reading(_.get(key))
            def set(key: String, value: String): IO[Unit] =
              writing(key, Some(value), _.updated(key, value))
            def remove(key: String): IO[Unit] = writing(key, None, _ - key)
            val keys: IO[List[String]] = reading(_.keys.toList)
          }
        def focus(element: ElementId): IO[Unit] = focused.update(element :: _)
        val drawn: IO[Unit] = IO.unit
        def onStorageChange(
            tell: Option[String] => IO[Unit]
        ): Resource[IO, Unit] =
          Resource.make(listeners.update(tell :: _))(_ => listeners.set(Nil))
      }

      World(
        browser,
        entries.get,
        written.get.map(_.reverse),
        focused.get.map(_.reverse),
        key => listeners.get.flatMap(_.traverse_(_(key)))
      )
    }

  private def working(holding: Map[String, String]): IO[World] =
    world(holding, readable = true, _ => false)

  private def store(world: World): Store =
    new Store(CompilerBuildInfo.constant, world.browser)

  // What the page is told while an effect is carried out.
  private def told(world: World, effect: Effect): IO[List[Action]] =
    for {
      heard <- Ref.of[IO, List[Action]](Nil)
      _ <- store(world).perform(effect, a => heard.update(a :: _))
      actions <- heard.get
    } yield actions.reverse

  // Ask again until the answer will do. Effects run after the action that
  // asked for them has been handled, so a test has to wait for them.
  private def eventually[A](ask: IO[A], tries: Int)(good: A => Boolean): IO[A] =
    ask.flatMap { answer =>
      if (good(answer) || (tries <= 0)) IO.pure(answer)
      else IO.sleep(10.millis) *> eventually(ask, tries - 1)(good)
    }

  private val idea = branch("idea")
  private val mainKey = Storage.branchKey(BranchName.main)

  test("a first visit opens the starter, and writes nothing until a change") {
    (for {
      world <- working(Map.empty)
      state <- store(world).initialState
      entries <- world.entries
    } yield {
      assertEquals(state.workspace, Workspace.starter)
      assertEquals(state.saving, Saving.Owed)
      assertEquals(state.notice, None)
      assertEquals(entries, Map.empty)
    }).unsafeToFuture()
  }

  test("an old snippet opens as a branch, still to be saved as one") {
    val old = Map(
      Storage.snippetKey -> """{"type":"WithText","editorText":"main = 1\n"}"""
    )
    (for {
      world <- working(old)
      state <- store(world).initialState
      entries <- world.entries
    } yield {
      assertEquals(
        state.workspace,
        Workspace.single(BranchName.main, Project.fromSnippet("main = 1\n"))
      )
      assertEquals(state.saving, Saving.Owed)
      assertEquals(entries, old)
    }).unsafeToFuture()
  }

  test("saved branches open as they were, with nothing owed") {
    val saved = Workspace.single(idea, demo)
    (for {
      world <- working(entriesOf(saved))
      state <- store(world).initialState
      written <- world.written
    } yield {
      assertEquals(state.workspace, saved)
      assertEquals(state.saving, Saving.On)
      assertEquals(written, Nil)
    }).unsafeToFuture()
  }

  test("when storage cannot be read, the page opens unsaved and says so") {
    (for {
      world <- world(entriesOf(Workspace.starter), readable = false, _ => false)
      state <- store(world).initialState
    } yield {
      assertEquals(state.workspace, Workspace.starter)
      assertEquals(state.saving, Saving.Off)
      assertEquals(
        state.notice,
        Some(Notice.StorageUnavailable("storage is off"))
      )
    }).unsafeToFuture()
  }

  private val rename = Effect.Save(
    NonEmptyList.of(
      Write.Branch(idea, demo),
      Write.Current(idea),
      Write.RemoveBranch(BranchName.main)
    )
  )

  test("a save makes its writes in order and says nothing") {
    (for {
      world <- working(entriesOf(demoWorkspace))
      heard <- told(world, rename)
      written <- world.written
      entries <- world.entries
    } yield {
      assertEquals(heard, Nil)
      assertEquals(
        written.map(_._1),
        List(Storage.branchKey(idea), Storage.currentKey, mainKey)
      )
      assertEquals(entries, entriesOf(Workspace.single(idea, demo)))
    }).unsafeToFuture()
  }

  test("a write that fails is told to the page, and the rest are not made") {
    val before = entriesOf(demoWorkspace)
    (for {
      // The new name cannot be written: the old one must not be removed.
      world <- world(before, readable = true, _ == Storage.branchKey(idea))
      heard <- told(world, rename)
      written <- world.written
      entries <- world.entries
    } yield {
      assertEquals(heard, List(Action.StorageFailed("the store is full")))
      assertEquals(written, Nil)
      assertEquals(entries, before)
    }).unsafeToFuture()
  }

  test("focus is asked of the browser") {
    (for {
      world <- working(Map.empty)
      heard <- told(world, Effect.Focus(ElementId.PromptInput))
      focused <- world.focused
    } yield {
      assertEquals(heard, Nil)
      assertEquals(focused, List(ElementId.PromptInput))
    }).unsafeToFuture()
  }

  test("a run is answered with what the compiler said and what it left") {
    val run =
      Effect.RunCommand(Cmd.Test, demo, Compiler.emptyFileSystem)
    (for {
      world <- working(Map.empty)
      heard <- told(world, run)
    } yield heard match {
      case Action.CmdCompleted(
            Cmd.Test,
            Compiler.Result.Succeeded(output),
            _,
            fileSystem
          ) :: Nil =>
        assert(Ansi.plain(output).contains("1 passed"), output)
        assert(fileSystem.get(Compiler.sourcePath(demo.active)).isDefined)
      case other => fail(s"expected one finished run, got: $other")
    }).unsafeToFuture()
  }

  // The texts saved for the main branch, oldest first.
  private def savedTexts(world: World): IO[List[String]] =
    world.written.map { written =>
      written
        .collect { case (key, Some(entry)) if key == mainKey => entry }
        .flatMap(decode[Project](_)(using Storage.projectDecoder).toOption)
        .map(_.activeText)
    }

  test("through the real store, every change is saved, in the order made") {
    val texts = (1 to 40).toList.map(i => s"package Demo/Main\n\nmain = $i\n")
    (for {
      world <- working(Map.empty)
      saved <- store(world).value.use { page =>
        texts.traverse_(text => page.dispatch(Action.CodeEntered(text))) *>
          eventually(savedTexts(world), 300)(_.sizeIs >= texts.size)
      }
      entries <- world.entries
    } yield {
      assertEquals(saved, texts)
      // The first change of a first visit saved the whole starter.
      val expected = Workspace.starter.mapProject(_.edit(texts.last))
      assertEquals(entries, entriesOf(expected))
    }).unsafeToFuture()
  }

  test("through the real store, a failed save is shown and owed") {
    (for {
      world <- world(Map.empty, readable = true, _ => true)
      state <- store(world).value.use { page =>
        page.dispatch(Action.CodeEntered("package X\n")) *>
          eventually(page.state.get, 300)(_.notice.isDefined)
      }
    } yield {
      assertEquals(state.notice, Some(Notice.SaveFailed("the store is full")))
      assertEquals(state.saving, Saving.Owed)
      assertEquals(state.workspace.project.activeText, "package X\n")
    }).unsafeToFuture()
  }

  test("through the real store, another page's change to our keys is said") {
    (for {
      world <- working(entriesOf(Workspace.starter))
      notices <- store(world).value.use { page =>
        for {
          // Another site's key is none of the page's business.
          _ <- world.elsewhere(Some("another.site"))
          _ <- world.elsewhere(Some(Storage.snippetKey))
          _ <- IO.sleep(50.millis)
          ignored <- page.state.get.map(_.notice)
          _ <- world.elsewhere(Some(mainKey))
          ours <- eventually(page.state.get.map(_.notice), 300)(_.isDefined)
          _ <- page.dispatch(Action.NoticeDismissed)
          _ <- eventually(page.state.get.map(_.notice), 300)(_.isEmpty)
          // Everything cleared, the page's keys with it.
          _ <- world.elsewhere(None)
          cleared <- eventually(page.state.get.map(_.notice), 300)(_.isDefined)
        } yield (ignored, ours, cleared)
      }
    } yield assertEquals(
      notices,
      (None, Some(Notice.ChangedElsewhere), Some(Notice.ChangedElsewhere))
    )).unsafeToFuture()
  }
}
