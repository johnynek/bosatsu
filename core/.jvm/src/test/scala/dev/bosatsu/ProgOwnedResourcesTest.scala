package dev.bosatsu

import cats.data.NonEmptyList
import cats.syntax.show.*
import dev.bosatsu.Value.{
  FnValue,
  ProductValue,
  Str,
  SumValue,
  UnitValue,
  VInt,
  VList,
  VOption
}
import EqCompare.given
import java.io.IOException
import java.nio.file.{Files, Path}
import java.util.Comparator

/** What a run of the JVM interpreter does with the files, directories, pipes
  * and child processes its program leaves open.
  */
class ProgOwnedResourcesTest extends munit.FunSuite {
  private val badFileDescriptor = 14
  private val unsupported = 19

  // enum OpenMode: Read, WriteExisting, ReadWrite, ...
  private val readWrite: Value = SumValue(2, UnitValue)

  // enum Stdio: Inherit, Pipe, Null, UseHandle(handle)
  private val pipe: Value = SumValue(1, UnitValue)
  private val devNull: Value = SumValue(2, UnitValue)
  private def useHandle(h: Value): Value = SumValue(3, ProductValue.single(h))

  private val shell = Path.of("/bin/sh")

  // Prints its pid and then becomes a process that outlives every test.
  private val sleeper = "echo $$; exec sleep 600"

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

  private def pathValue(path: Path): Value =
    PredefImpl.pathValue(Bytes.fromUTF8String(path.toString))

  private def bytes(text: String): Value =
    PredefImpl.pathValue(Bytes.fromUTF8String(text))

  private def openFile(path: Path): Value =
    PredefImpl.prog_core_open_file(pathValue(path), readWrite)

  private def spawnShell(script: String, stdio: Value): Value =
    JvmCommands.spawnPrepared(
      Value.Tuple(
        Str(shell.toString),
        VList(List(Str("-c"), Str(script))),
        VOption.none,
        Value.False,
        VList(Nil)
      ),
      stdio
    )

  final private case class Spawned(
      process: Value,
      stdin: Option[Value],
      stdout: Option[Value],
      stderr: Option[Value]
  )

  private def spawned(result: Value): Spawned =
    result match {
      case Value.Tuple(process, VOption(in), VOption(out), VOption(err)) =>
        Spawned(process, in, out, err)
      case other => fail(s"unexpected spawn result: ${other.show}")
    }

  private def pipeEnd(end: Option[Value]): Value =
    end.getOrElse(fail("expected a pipe end"))

  // The next line a child writes. No child here writes past a line
  // before the program has read it.
  private def readLine(stdout: Value): Value = {
    def loop(seen: String): Value =
      bind(PredefImpl.prog_core_read_utf8(stdout, VInt(32))) {
        case VOption(Some(Str(more))) if !(seen + more).contains('\n') =>
          loop(seen + more)
        case VOption(Some(Str(more))) =>
          pure(Str((seen + more).takeWhile(_ != '\n')))
        case other => fail(s"the child wrote no line: $seen then ${other.show}")
      }
    loop("")
  }

  // The first line a sleeper writes, as a number: its pid.
  private def readPid(stdout: Value): Value =
    bind(readLine(stdout)) {
      case Str(line) => pure(VInt(BigInt(line.trim)))
      case other     => fail(s"expected a line, found: ${other.show}")
    }

  private def pidOf(value: Value): Long =
    value match {
      case VInt(pid) => pid.longValueExact
      case other     => fail(s"expected a pid, found: ${other.show}")
    }

  private def alive(pid: Long): Boolean = {
    val handle = ProcessHandle.of(pid)
    handle.isPresent && handle.get().isAlive
  }

  // A test that fails must not leave its sleeper behind.
  private def reaping[A](pid: => Option[Long])(body: => A): A =
    try body
    finally
      pid.foreach { p =>
        ProcessHandle.of(p).ifPresent { h =>
          val _ = h.destroyForcibly()
        }
      }

  private def run(prog: Value): Value =
    PredefImpl.runProg(prog).result match {
      case Right(value) => value
      case Left(err)    => fail(s"the program failed: ${err.show}")
    }

  // A use of a handle after the run that owned it has ended.
  private def assertClosed(what: String, use: Value): Unit =
    UnownedEffect(use) match {
      case Left(err: SumValue) =>
        assertEquals(err.variant, badFileDescriptor, s"$what: ${err.show}")
      case other => fail(s"$what is still usable: ${other.show}")
    }

  private def assertFileClosed(what: String, handle: Value): Unit =
    assertClosed(what, PredefImpl.prog_core_write_bytes(handle, bytes("x")))

  private def withTempDir[A](body: Path => A): A = {
    val dir = Files.createTempDirectory("bosatsu-owned-")
    try body(dir)
    finally {
      val walk = Files.walk(dir)
      try
        walk.sorted(Comparator.reverseOrder()).forEach { p =>
          val _ = Files.deleteIfExists(p)
        }
      finally walk.close()
    }
  }

  private def newFile(dir: Path, name: String): Path =
    Files.write(dir.resolve(name), Array[Byte](1, 2, 3))

  private def processTest(name: String)(body: => Unit): Unit =
    test(name) {
      assume(Files.isExecutable(shell), "needs /bin/sh")
      body
    }

  test("a file the program never closes is closed when the run ends") {
    withTempDir { dir =>
      val prog = bind(openFile(newFile(dir, "leaked"))) { h =>
        bind(PredefImpl.prog_core_write_bytes(h, bytes("still open"))) { _ =>
          bind(check(assertEquals(ProgFibers.ownedHandles, 1)))(_ => pure(h))
        }
      }

      val handle = run(prog)
      assertFileClosed("the leaked file", handle)
      assertClosed(
        "the leaked file",
        PredefImpl.prog_core_read_bytes(handle, VInt(1))
      )
    }
  }

  test("a file the program closed is no longer owned") {
    withTempDir { dir =>
      val prog = bind(openFile(newFile(dir, "closed"))) { h =>
        bind(check(assertEquals(ProgFibers.ownedHandles, 1))) { _ =>
          bind(PredefImpl.prog_core_close(h)) { _ =>
            // The registry is empty, so the teardown has nothing to close.
            bind(check(assertEquals(ProgFibers.ownedHandles, 0))) { _ =>
              // Closing again is still the program's own, harmless, close.
              PredefImpl.prog_core_close(h)
            }
          }
        }
      }

      assertEquals(run(prog), UnitValue)
    }
  }

  processTest(
    "a child the program never waits for is killed when the run ends"
  ) {
    var pid = Option.empty[Long]
    val prog = bind(spawnShell(sleeper, Value.Tuple(devNull, pipe, devNull))) {
      result =>
        val child = spawned(result)
        bind(readPid(pipeEnd(child.stdout))) { p =>
          pid = Some(pidOf(p))
          bind(PredefImpl.prog_core_poll(child.process)) { status =>
            assertEquals(status, VOption.none)
            // A child that is still running stays owned after a poll.
            bind(check(assertEquals(ProgFibers.ownedChildren, 1)))(_ => pure(p))
          }
        }
    }

    reaping(pid) {
      val start = System.nanoTime()
      val result = pidOf(run(prog))
      val seconds = (System.nanoTime() - start) / 1000000000L
      assert(
        seconds < 60L,
        s"the run waited $seconds s for a child that sleeps 600"
      )
      assertEquals(pid, Some(result))
      assert(!alive(result), s"child $result outlived the run")
    }
  }

  processTest(
    "a child whose exit status the program collected is no longer owned"
  ) {
    def unowned: Value = check(assertEquals(ProgFibers.ownedChildren, 0))
    def spawnExit(code: Int): Value =
      bind(spawnShell(s"exit $code", Value.Tuple(devNull, devNull, devNull))) {
        result =>
          bind(check(assertEquals(ProgFibers.ownedChildren, 1)))(_ =>
            pure(spawned(result).process)
          )
      }
    // Poll until the child has exited.
    def pollUntilExit(process: Value): Value =
      bind(PredefImpl.prog_core_poll(process)) {
        case VOption(Some(code)) => pure(code)
        case _                   =>
          bind(PredefImpl.prog_core_sleep(VInt(1000000)))(_ =>
            pollUntilExit(process)
          )
      }

    val prog =
      bind(spawnExit(3)) { waited =>
        bind(PredefImpl.prog_core_wait(waited)) { code3 =>
          bind(unowned) { _ =>
            bind(spawnExit(4)) { timed =>
              // One minute, in nanoseconds.
              bind(
                PredefImpl
                  .prog_core_wait_timeout(timed, VInt(BigInt(60000000000L)))
              ) { code4 =>
                bind(unowned) { _ =>
                  bind(spawnExit(5)) { polled =>
                    bind(pollUntilExit(polled)) { code5 =>
                      bind(unowned)(_ => pure(Value.Tuple(code3, code4, code5)))
                    }
                  }
                }
              }
            }
          }
        }
      }

    assertEquals(
      run(prog),
      Value.Tuple(VInt(3), VOption.some(VInt(4)), VInt(5))
    )
  }

  test("leaked directory handles are closed when the run ends") {
    withTempDir { dir =>
      val _ = Files.createDirectory(dir.resolve("child"))
      val prog =
        bind(PredefImpl.prog_core_open_dir(pathValue(dir))) { parent =>
          bind(PredefImpl.prog_core_open_dir_at(parent, bytes("child"))) {
            child =>
              bind(check(assertEquals(ProgFibers.ownedHandles, 2)))(_ =>
                pure(Value.Tuple(parent, child))
              )
          }
        }

      PredefImpl.runProg(prog).result match {
        case Right(Value.Tuple(parent, child)) =>
          assertClosed(
            "the directory",
            PredefImpl.prog_core_list_dir_handle(parent)
          )
          assertClosed(
            "the child directory",
            PredefImpl.prog_core_list_dir_handle(child)
          )
        case Left(err: SumValue) =>
          // Not every JDK has secure directory streams. Without them no
          // directory handle exists to leak.
          assume(
            err.variant != unsupported,
            "this JVM cannot open directory handles"
          )
          fail(s"the program failed: ${err.show}")
        case other => fail(s"unexpected result: ${other.show}")
      }
    }
  }

  processTest("leaked temporary files, pipe ends and lent handles are closed") {
    withTempDir { dir =>
      var pid = Option.empty[Long]
      val lentPath = newFile(dir, "lent")
      val prog =
        bind(
          PredefImpl.prog_core_create_temp_file(
            VOption.some(pathValue(dir)),
            Str("leak"),
            Str(".tmp")
          )
        ) { temp =>
          val tempHandle = temp.asProduct.get(1)
          bind(openFile(lentPath)) { lent =>
            // The child borrows `lent` as its stderr for as long as it
            // lives. It has written to it by the time its pid arrives.
            val script = "echo borrowed >&2; " + sleeper
            bind(spawnShell(script, Value.Tuple(pipe, pipe, useHandle(lent)))) {
              result =>
                val child = spawned(result)
                val stdin = pipeEnd(child.stdin)
                val stdout = pipeEnd(child.stdout)
                // The flush leaves nothing in the pipe's buffer for a close
                // to deliver.
                bind(
                  PredefImpl.prog_core_write_bytes(stdin, bytes("delivered"))
                ) { _ =>
                  bind(PredefImpl.prog_core_flush(stdin)) { _ =>
                    bind(readPid(stdout)) { p =>
                      pid = Some(pidOf(p))
                      bind(
                        check {
                          assertEquals(ProgFibers.ownedHandles, 4)
                          assertEquals(ProgFibers.ownedChildren, 1)
                        }
                      )(_ => pure(Value.Tuple(tempHandle, lent, stdin, stdout)))
                    }
                  }
                }
            }
          }
        }

      reaping(pid) {
        run(prog) match {
          case Value.Tuple(tempHandle, lent, stdin, stdout) =>
            assert(!pid.exists(alive), s"child $pid outlived the run")
            assertFileClosed("the temporary file", tempHandle)
            assertFileClosed("the lent file", lent)
            // The file was closed only after the copy of the child's
            // output into it had finished.
            assertEquals(Files.readString(lentPath), "borrowed\n")
            assertFileClosed("the stdin pipe", stdin)
            assertClosed(
              "the stdout pipe",
              PredefImpl.prog_core_read_bytes(stdout, VInt(1))
            )
          case other => fail(s"unexpected result: ${other.show}")
        }
      }
    }
  }

  processTest("a copy to a lent handle that failed does not fail the teardown") {
    withTempDir { dir =>
      var pid = Option.empty[Long]
      // The child writes to its stderr only when told to, and confirms on
      // its stdout afterwards.
      val script = "echo $$; read go; echo late >&2; echo ok; exec sleep 600"
      val prog =
        bind(openFile(newFile(dir, "lent"))) { lent =>
          bind(spawnShell(script, Value.Tuple(pipe, pipe, useHandle(lent)))) {
            result =>
              val child = spawned(result)
              val stdin = pipeEnd(child.stdin)
              val stdout = pipeEnd(child.stdout)
              bind(readPid(stdout)) { p =>
                pid = Some(pidOf(p))
                // The program closes the file while the child still borrows
                // it, so the copy of what the child writes next must fail.
                bind(PredefImpl.prog_core_close(lent)) { _ =>
                  bind(PredefImpl.prog_core_write_bytes(stdin, bytes("go\n"))) {
                    _ =>
                      bind(PredefImpl.prog_core_flush(stdin)) { _ =>
                        bind(readLine(stdout)) { ok =>
                          assertEquals(ok, Str("ok"))
                          pure(p)
                        }
                      }
                  }
                }
              }
          }
        }

      reaping(pid) {
        // Only a wait would have reported the copy failure, and the program
        // never waited.
        val result = pidOf(run(prog))
        assert(!alive(result), s"child $result outlived the run")
      }
    }
  }

  processTest(
    "a leaked stdin pipe that cannot flush fails the run and the rest is still released"
  ) {
    withTempDir { dir =>
      var pid = Option.empty[Long]
      var opened = List.empty[Value]
      val prog =
        bind(openFile(newFile(dir, "older"))) { older =>
          bind(spawnShell(sleeper, Value.Tuple(pipe, pipe, devNull))) {
            result =>
              val child = spawned(result)
              val stdin = pipeEnd(child.stdin)
              val stdout = pipeEnd(child.stdout)
              // These bytes stay in the pipe's buffer: nothing flushes them.
              // The teardown kills the child first, so its close of the pipe
              // has no reader left to deliver them to.
              bind(PredefImpl.prog_core_write_bytes(stdin, bytes("pending"))) {
                _ =>
                  bind(readPid(stdout)) { p =>
                    pid = Some(pidOf(p))
                    bind(openFile(newFile(dir, "newer"))) { newer =>
                      opened = List(older, stdout, newer)
                      pure(stdin)
                    }
                  }
              }
          }
        }

      reaping(pid) {
        val failed =
          intercept[ProgFibers.TeardownFailed](PredefImpl.runProg(prog))
        assertEquals(
          failed.getMessage,
          "Prog teardown failed: closing an owned handle"
        )
        assertEquals(
          Option(failed.getCause).map(_.getMessage),
          Some("child exited")
        )
        assertEquals(failed.getSuppressed.toList, Nil)
        assert(pid.nonEmpty, "the program never spawned its child")
        assert(!pid.exists(alive), s"child $pid outlived the run")
        // The handles on both sides of the failing close were closed.
        opened match {
          case List(older, stdout, newer) =>
            assertFileClosed("the older file", older)
            assertClosed(
              "the stdout pipe",
              PredefImpl.prog_core_read_bytes(stdout, VInt(1))
            )
            assertFileClosed("the newer file", newer)
          case other => fail(s"the program opened: ${other.show}")
        }
      }
    }
  }

  processTest(
    "a close that fails in teardown fails the run and the rest is still released"
  ) {
    withTempDir { dir =>
      var pid = Option.empty[Long]
      var file = Option.empty[Value]
      val prog =
        bind(openFile(newFile(dir, "leaked"))) { h =>
          file = Some(h)
          bind(spawnShell(sleeper, Value.Tuple(devNull, pipe, devNull))) {
            result =>
              bind(readPid(pipeEnd(spawned(result).stdout))) { p =>
                pid = Some(pidOf(p))
                // The newest handle is closed first, so its failure comes
                // before every other close of this teardown.
                bind(
                  check {
                    val _ =
                      ProgFibers.ownHandle(() => throw new IOException("stuck"))
                  }
                )(_ => pure(p))
              }
          }
        }

      reaping(pid) {
        val failed =
          intercept[ProgFibers.TeardownFailed](PredefImpl.runProg(prog))
        assertEquals(
          failed.getMessage,
          "Prog teardown failed: closing an owned handle"
        )
        assertEquals(Option(failed.getCause).map(_.getMessage), Some("stuck"))
        assertEquals(failed.getSuppressed.toList, Nil)
        assert(pid.nonEmpty, "the program never spawned its child")
        assert(!pid.exists(alive), s"child $pid outlived the run")
        assertFileClosed(
          "the leaked file",
          file.getOrElse(fail("no file was opened"))
        )
      }
    }
  }

  processTest(
    "a run that an effect leaves by throwing still releases what it owns"
  ) {
    withTempDir { dir =>
      var pid = Option.empty[Long]
      var file = Option.empty[Value]
      val prog =
        bind(openFile(newFile(dir, "leaked"))) { h =>
          file = Some(h)
          bind(spawnShell(sleeper, Value.Tuple(devNull, pipe, devNull))) {
            result =>
              bind(readPid(pipeEnd(spawned(result).stdout))) { p =>
                pid = Some(pidOf(p))
                effect(throw new IllegalStateException("boom"))
              }
          }
        }

      reaping(pid) {
        val thrown = intercept[IllegalStateException](PredefImpl.runProg(prog))
        assertEquals(thrown.getMessage, "boom")
        assertEquals(thrown.getSuppressed.toList, Nil)
        assert(pid.nonEmpty, "the program never spawned its child")
        assert(!pid.exists(alive), s"child $pid outlived the run")
        assertFileClosed(
          "the leaked file",
          file.getOrElse(fail("no file was opened"))
        )
      }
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
            assertFileClosed("the inner run's file", inner)
            assertEquals(ProgFibers.ownedHandles, 1)
            pure(UnitValue)
          }
        ) { _ =>
          // The inner teardown left this run's file open.
          bind(PredefImpl.prog_core_write_bytes(outer, bytes("open")))(_ =>
            pure(outer)
          )
        }
      }

      val outer = run(prog)
      assertFileClosed("the outer run's file", outer)

      val later = bind(check(assertEquals(ProgFibers.ownedHandles, 0))) { _ =>
        // A handle of an earlier run is closed, and closing it again here
        // is not an error.
        PredefImpl.prog_core_close(outer)
      }
      assertEquals(run(later), UnitValue)
    }
  }

  processTest("an interrupt cannot keep the teardown from collecting a child") {
    var pid = Option.empty[Long]
    val prog =
      bind(spawnShell(sleeper, Value.Tuple(devNull, pipe, devNull))) { result =>
        bind(readPid(pipeEnd(spawned(result).stdout))) { p =>
          pid = Some(pidOf(p))
          bind(check(Thread.currentThread().interrupt()))(_ => pure(p))
        }
      }

    reaping(pid) {
      var pending = false
      val result =
        try pidOf(run(prog))
        // The interrupt is still pending for the caller of the run. Take
        // it back here so it cannot reach the test framework.
        finally pending = Thread.interrupted()
      assert(pending, "the run swallowed the interrupt")
      assert(!alive(result), s"child $result outlived the run")
    }
  }
}
