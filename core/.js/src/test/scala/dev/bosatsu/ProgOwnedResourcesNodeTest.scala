package dev.bosatsu

import cats.data.NonEmptyList
import cats.syntax.show.*
import dev.bosatsu.Value.{FnValue, Str, SumValue, UnitValue, VInt, VOption}
import EqCompare.given
import scala.scalajs.js

/** What a run on Node does with the files and directories its program leaves
  * open. Scala.js cannot spawn a process, so a run owns only handles.
  */
class ProgOwnedResourcesNodeTest extends munit.FunSuite {
  private val badFileDescriptor = 14
  // enum OpenMode: Read, WriteExisting, ReadWrite, ...
  private val readWrite: Value = SumValue(2, UnitValue)

  private lazy val fs: js.Dynamic = js.Dynamic.global.require("fs")
  private lazy val pathMod: js.Dynamic = js.Dynamic.global.require("path")
  private lazy val os: js.Dynamic = js.Dynamic.global.require("os")

  private def fn1(f: Value => Value): Value =
    FnValue { case NonEmptyList(a, _) => f(a) }

  private def bind(prog: Value)(next: Value => Value): Value =
    PredefImpl.prog_flat_map(prog, fn1(next))

  private def pure(a: Value): Value = PredefImpl.prog_pure(a)

  private def effect(body: => Value): Value =
    PredefImpl.prog_effect(UnitValue, _ => body)

  // Run a check at this point of the program.
  private def check(body: => Unit): Value =
    effect { body; pure(UnitValue) }

  private def pathValue(path: String): Value =
    PredefImpl.pathValue(Bytes.fromUTF8String(path))

  private def openFile(path: String): Value =
    PredefIoCorePlatform.prog_core_open_file(pathValue(path), readWrite)

  private def run(prog: Value): Value =
    PredefImpl.runProg(prog).result match {
      case Right(value) => value
      case Left(err)    => fail(s"the program failed: ${err.show}")
    }

  private def withTempDir[A](body: String => A): A = {
    val dir = fs
      .mkdtempSync(pathMod.join(os.tmpdir(), "bosatsu-owned-"))
      .asInstanceOf[String]
    try body(dir)
    finally {
      val _ = fs.rmSync(dir, js.Dynamic.literal(recursive = true, force = true))
    }
  }

  private def newFile(dir: String, name: String): String = {
    val path = pathMod.join(dir, name).asInstanceOf[String]
    val _ = fs.writeFileSync(path, "abc")
    path
  }

  // The host hands out the lowest free descriptor, and nothing else in
  // this single-threaded test opens one. So the number a fresh open would
  // get tells whether the run gave back the descriptors it held.
  private def nextDescriptor(probe: String): Int = {
    val fd = fs.openSync(probe, "r").asInstanceOf[Int]
    val _ = fs.closeSync(fd)
    fd
  }

  // A use of a handle after the run that owned it has ended.
  private def assertClosed(what: String, handle: Value): Unit =
    UnownedEffect(
      PredefIoCorePlatform.prog_core_read_utf8(handle, VInt(1))
    ) match {
      case Left(err: SumValue) =>
        assertEquals(err.variant, badFileDescriptor, s"$what: ${err.show}")
      case other => fail(s"$what is still usable: ${other.show}")
    }

  test("a file the program never closes is closed when the run ends") {
    withTempDir { dir =>
      val probe = newFile(dir, "probe")
      val free = nextDescriptor(probe)
      val prog = bind(openFile(newFile(dir, "leaked"))) { h =>
        bind(PredefIoCorePlatform.prog_core_read_utf8(h, VInt(1))) { read =>
          assertEquals(read, VOption.some(Str("a")))
          bind(
            check {
              assertEquals(ProgFibers.ownedHandles, 1)
              // The open file holds the descriptor that was free.
              assertNotEquals(nextDescriptor(probe), free)
            }
          )(_ => pure(h))
        }
      }

      val handle = run(prog)
      assertClosed("the leaked file", handle)
      assertEquals(nextDescriptor(probe), free)
    }
  }

  test("a file the program closed is no longer owned") {
    withTempDir { dir =>
      val probe = newFile(dir, "probe")
      val free = nextDescriptor(probe)
      val prog = bind(openFile(newFile(dir, "closed"))) { h =>
        bind(check(assertEquals(ProgFibers.ownedHandles, 1))) { _ =>
          bind(PredefIoCorePlatform.prog_core_close(h)) { _ =>
            // The registry is empty, so the teardown has nothing to close.
            // A second host close of this descriptor would fail the run.
            check {
              assertEquals(ProgFibers.ownedHandles, 0)
              assertEquals(nextDescriptor(probe), free)
            }
          }
        }
      }

      assertEquals(run(prog), UnitValue)
      assertEquals(nextDescriptor(probe), free)
    }
  }

  test("leaked temporary files and directory handles are closed") {
    withTempDir { dir =>
      val probe = newFile(dir, "probe")
      val free = nextDescriptor(probe)
      val prog =
        bind(
          PredefIoCorePlatform.prog_core_create_temp_file(
            VOption.some(pathValue(dir)),
            Str("leak"),
            Str(".tmp")
          )
        ) { temp =>
          bind(PredefIoCorePlatform.prog_core_open_dir(pathValue(dir))) {
            dirHandle =>
              bind(check(assertEquals(ProgFibers.ownedHandles, 2)))(_ =>
                pure(Value.Tuple(temp.asProduct.get(1), dirHandle))
              )
          }
        }

      run(prog) match {
        case Value.Tuple(tempHandle, dirHandle) =>
          assertClosed("the temporary file", tempHandle)
          assertClosed("the directory", dirHandle)
          assertEquals(nextDescriptor(probe), free)
        case other => fail(s"unexpected result: ${other.show}")
      }
    }
  }

  test("a run that an effect leaves by throwing still closes its files") {
    withTempDir { dir =>
      val probe = newFile(dir, "probe")
      val free = nextDescriptor(probe)
      var file = Option.empty[Value]
      val prog = bind(openFile(newFile(dir, "leaked"))) { h =>
        file = Some(h)
        effect(throw new IllegalStateException("boom"))
      }

      val thrown = intercept[IllegalStateException](PredefImpl.runProg(prog))
      assertEquals(thrown.getMessage, "boom")
      assertClosed(
        "the leaked file",
        file.getOrElse(fail("no file was opened"))
      )
      assertEquals(nextDescriptor(probe), free)
    }
  }

  test(
    "a host close that fails in teardown fails the run and the rest is still closed"
  ) {
    withTempDir { dir =>
      val probe = newFile(dir, "probe")
      val free = nextDescriptor(probe)
      var newest = Option.empty[Int]
      val prog = bind(openFile(newFile(dir, "first"))) { first =>
        // The descriptor the next open gets.
        bind(check { newest = Some(nextDescriptor(probe)) }) { _ =>
          bind(openFile(newFile(dir, "second"))) { second =>
            // Close the newest descriptor behind the runtime's back. The
            // teardown reaches it first and the host rejects that close.
            bind(
              check(newest.foreach { fd =>
                val _ = fs.closeSync(fd)
              })
            )(_ => pure(Value.Tuple(first, second)))
          }
        }
      }

      val failed =
        intercept[ProgFibers.TeardownFailed](PredefImpl.runProg(prog))
      assertEquals(
        failed.getMessage,
        "Prog teardown failed: closing an owned handle"
      )
      assert(Option(failed.getCause).nonEmpty, "the host error is the cause")
      // The older file was closed all the same.
      assertEquals(nextDescriptor(probe), free)
    }
  }

  test("a run releases only its own files: later and nested runs are separate") {
    withTempDir { dir =>
      val innerPath = newFile(dir, "inner")
      val prog = bind(openFile(newFile(dir, "outer"))) { outer =>
        bind(
          effect {
            // A whole run inside one effect of this run.
            val inner = run(openFile(innerPath))
            assertClosed("the inner run's file", inner)
            assertEquals(ProgFibers.ownedHandles, 1)
            pure(UnitValue)
          }
        ) { _ =>
          // The inner teardown left this run's file open.
          bind(PredefIoCorePlatform.prog_core_read_utf8(outer, VInt(1))) {
            read =>
              assertEquals(read, VOption.some(Str("a")))
              pure(outer)
          }
        }
      }

      val outer = run(prog)
      assertClosed("the outer run's file", outer)

      val later = bind(check(assertEquals(ProgFibers.ownedHandles, 0))) { _ =>
        // A handle of an earlier run is closed, and closing it again here
        // is not an error.
        PredefIoCorePlatform.prog_core_close(outer)
      }
      assertEquals(run(later), UnitValue)
    }
  }
}
