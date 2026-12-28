package dev.bosatsu.jsui

import cats.effect.{IO, Resource}
import cats.syntax.all._
import dev.bosatsu.CompilerBuildInfo
import State.{Notice, Saving}

/** The page's ff4s store: [[Update]] decides, and this carries out the
  * [[Effect]]s it names. The page passes the generated `BuildInfo` and
  * [[Browser.live]]; tests pass `CompilerBuildInfo.constant` and a browser of
  * their own.
  */
final class Store(buildInfo: CompilerBuildInfo, browser: Browser) {
  private val compiler = new Compiler(buildInfo)

  def perform(effect: Effect, dispatch: Action => IO[Unit]): IO[Unit] =
    effect match {
      case Effect.Save(writes) =>
        Storage
          .commit(browser.storage, writes)
          .handleErrorWith { err =>
            dispatch(Action.StorageFailed(Store.describe(err)))
          }
      case Effect.Focus(element) =>
        browser.focus(element)
      case Effect.RunCommand(cmd, project, fileSystem) =>
        for {
          // The compiler runs on the page's one thread: the running state has
          // to be on screen before the page stops answering.
          _ <- browser.drawn
          start <- IO.monotonic
          ran <- IO(compiler.run(cmd, project, fileSystem))
          (nextFileSystem, result) = ran
          end <- IO.monotonic
          _ <- dispatch(
            Action.CmdCompleted(cmd, result, end - start, nextFileSystem)
          )
        } yield ()
    }

  /** The saved workspace. Opening it writes nothing: what is not in storage
    * yet is owed to it. When storage cannot be read, the page opens on the
    * starter, says so, and saves nothing.
    */
  val initialState: IO[State] =
    Storage.load(browser.storage).attempt.map {
      case Right(loaded) =>
        State.starting(
          loaded.workspace,
          if (loaded.saved) Saving.On else Saving.Owed,
          None
        )
      case Left(err) =>
        State.starting(
          Workspace.starter,
          Saving.Off,
          Some(Notice.StorageUnavailable(Store.describe(err)))
        )
    }

  val value: Resource[IO, ff4s.Store[IO, State, Action]] =
    for {
      init <- Resource.eval(initialState)
      store <- ff4s.Store[IO, State, Action](init) { store => (action, state) =>
        val (next, effects) = Update(action, state)
        // ff4s starts what an action asks for as a fiber of its own, in the
        // order the actions were handled. A save never waits, so on the
        // page's one thread it is done before the next fiber starts: saves
        // land in the order the changes were made.
        (next, effects.traverse_(perform(_, store.dispatch)))
      }
      _ <- browser.onStorageChange { key =>
        // No key means everything was cleared, the playground's keys too.
        if (key.forall(Storage.owns))
          store.dispatch(Action.StorageChangedElsewhere)
        else IO.unit
      }
    } yield store
}

object Store {
  private def describe(err: Throwable): String =
    Option(err.getMessage).getOrElse(err.toString)
}
