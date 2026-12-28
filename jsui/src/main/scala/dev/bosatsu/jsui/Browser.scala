package dev.bosatsu.jsui

import cats.effect.{IO, Resource}
import cats.effect.std.Dispatcher
import org.scalajs.dom.{HTMLElement, StorageEvent, document, window}
import scala.concurrent.duration.DurationInt
import scala.scalajs.js

/** What the page asks of the browser, apart from drawing itself. Tests supply
  * one that needs no browser.
  */
trait Browser {

  /** Storage that lasts across visits. */
  def storage: KeyValue[IO]

  /** Put the keyboard in an element, if the page has it. */
  def focus(element: ElementId): IO[Unit]

  /** Done when the browser has had the chance to draw the page as it stands.
    */
  def drawn: IO[Unit]

  /** While the resource is held, `tell` is run each time another page changes
    * [[storage]], with the key it changed, or none if it cleared them all.
    */
  def onStorageChange(tell: Option[String] => IO[Unit]): Resource[IO, Unit]
}

object Browser {

  /** The browser the page is running in. */
  val live: Browser =
    new Browser {
      val storage: KeyValue[IO] =
        new KeyValue[IO] {
          def get(key: String): IO[Option[String]] =
            IO(Option(window.localStorage.getItem(key)))
          def set(key: String, value: String): IO[Unit] =
            IO(window.localStorage.setItem(key, value))
          def remove(key: String): IO[Unit] =
            IO(window.localStorage.removeItem(key))
          val keys: IO[List[String]] =
            IO {
              val store = window.localStorage
              (0 until store.length).toList.flatMap(i => Option(store.key(i)))
            }
        }

      def focus(element: ElementId): IO[Unit] =
        IO {
          document.getElementById(element.id) match {
            case html: HTMLElement => html.focus()
            // Already gone: there is nothing to put the keyboard in.
            case _ => ()
          }
        }

      // The page is drawn before each frame. The first frame from now draws
      // what the page already asked for, and the second starts once that is
      // on screen.
      private val twoFrames: IO[Unit] =
        IO.async_[Unit] { done =>
          // A frame request answers with a number to cancel it by, which is
          // not needed: nothing here is cancelled.
          val second: js.Function1[Double, Unit] = _ => done(Right(()))
          val first: js.Function1[Double, Unit] = { _ =>
            val _ = window.requestAnimationFrame(second)
          }
          val _ = window.requestAnimationFrame(first)
        }

      // A page that is not showing gets no frames. It is not kept waiting
      // for them.
      val drawn: IO[Unit] =
        IO.race(twoFrames, IO.sleep(250.millis)).void

      def onStorageChange(
          tell: Option[String] => IO[Unit]
      ): Resource[IO, Unit] =
        Dispatcher.sequential[IO].flatMap { dispatcher =>
          Resource
            .make(IO {
              val listener: js.Function1[StorageEvent, Unit] =
                event => dispatcher.unsafeRunAndForget(tell(Option(event.key)))
              window.addEventListener("storage", listener)
              listener
            })(listener => IO(window.removeEventListener("storage", listener)))
            .map(_ => ())
        }
    }
}
