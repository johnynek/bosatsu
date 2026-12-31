package dev.bosatsu

import Value._
import cats.syntax.show.*
import EqCompare.given
import cats.data.NonEmptyList
import java.nio.file.{Files, Path}
import java.util.{Collections, Iterator => JIterator}

class JvmTerminalTest extends munit.FunSuite {

  private val ioErrInvalidArgument = 12
  private val ioErrBadFileDescriptor = 14
  private val ioErrUnsupported = 19

  private val readMode: Value = SumValue(0, UnitValue)
  private val pipe: Value = SumValue(1, UnitValue)
  private val discard: Value = SumValue(2, UnitValue)

  // What the JVM's console says, for a test to choose.
  private val terminal: () => Boolean = () => true
  private val redirected: () => Boolean = () => false
  private val unasked: () => Boolean =
    () => fail("the console was asked about a handle it does not describe")

  // These tests keep a handle across several steps. A run would close it
  // when the step that opened it ended, so each step is evaluated unowned.
  private def success(prog: Value): Value =
    UnownedEffect(prog) match {
      case Right(value) => value
      case Left(err)    => fail(s"expected success, got error: ${err.show}")
    }

  private def errorTag(prog: Value): Int =
    UnownedEffect(prog) match {
      case Left(err: SumValue) => err.variant
      case other => fail(s"expected an IOError, found: ${other.show}")
    }

  private def isTerminal(h: Value, console: () => Boolean): Value =
    PredefImpl.prog_core_is_terminal(h, console)

  private def pathValue(path: Path): Value =
    PredefImpl.pathValue(JvmPathBytes.fromPath(path))

  private def fn1(f: Value => Value): Value =
    FnValue { case NonEmptyList(a, _) => f(a) }

  private def bind(prog: Value)(next: Value => Value): Value =
    PredefImpl.prog_flat_map(prog, fn1(next))

  private def right(v: Value): Value = SumValue(1, ProductValue.single(v))
  private def left(tag: Int): Value =
    SumValue(0, ProductValue.single(VInt(tag)))

  // The standard handles as one run sees them, each as right(is_terminal)
  // or left(the IOError's tag), with the console saying it is a terminal.
  private val askStandardHandles: Value = {
    def attempt(h: Value): Value =
      PredefImpl.prog_recover(
        bind(isTerminal(h, terminal))(answer =>
          PredefImpl.prog_pure(right(answer))
        ),
        fn1(err => PredefImpl.prog_pure(left(err.asSum.variant)))
      )
    bind(attempt(PredefImpl.core_stdin)) { in =>
      bind(attempt(PredefImpl.core_stdout)) { out =>
        bind(attempt(PredefImpl.core_stderr)) { err =>
          PredefImpl.prog_pure(Tuple(in, out, err))
        }
      }
    }
  }

  test("a method found by name answers true only when it says true") {
    val isEmpty = JvmTerminal.booleanQuery(classOf[String], "isEmpty")
    assertEquals(isEmpty.map(_("")), Some(true))
    assertEquals(isEmpty.map(_("text")), Some(false))
    // No such method, as with Console.isTerminal before JDK 22.
    assertEquals(JvmTerminal.booleanQuery(classOf[String], "isTerminal"), None)
    // An answer that is not a boolean is not a yes.
    assertEquals(
      JvmTerminal.booleanQuery(classOf[String], "length").map(_("text")),
      Some(false)
    )
    // Neither is a method that throws.
    val next = JvmTerminal.booleanQuery(classOf[JIterator[String]], "next")
    assertEquals(next.map(_(Collections.emptyIterator[String]())), Some(false))
  }

  test(
    "the console is a terminal only when it is there, can be asked and says so"
  ) {
    val says: Option[String => Boolean] = Some(_ == "terminal")
    assert(JvmTerminal.consoleIsTerminal(Some("terminal"), says))
    assert(!JvmTerminal.consoleIsTerminal(Some("redirected"), says))
    // No console at all.
    assert(!JvmTerminal.consoleIsTerminal(None, says))
    // A JDK before 22 cannot ask.
    assert(!JvmTerminal.consoleIsTerminal(Some("terminal"), None))
    assert(!JvmTerminal.consoleIsTerminal[String](None, None))
  }

  test(
    "stdin and stdout of the process are terminals when the console is one"
  ) {
    assertEquals(
      success(isTerminal(PredefImpl.core_stdin, terminal)),
      True: Value
    )
    assertEquals(
      success(isTerminal(PredefImpl.core_stdout, terminal)),
      True: Value
    )
  }

  test(
    "a console that is not a terminal does not say which of the two was redirected"
  ) {
    assertEquals(
      errorTag(isTerminal(PredefImpl.core_stdin, redirected)),
      ioErrUnsupported
    )
    assertEquals(
      errorTag(isTerminal(PredefImpl.core_stdout, redirected)),
      ioErrUnsupported
    )
  }

  test("the console says nothing about stderr") {
    assertEquals(
      errorTag(isTerminal(PredefImpl.core_stderr, unasked)),
      ioErrUnsupported
    )
  }

  test("terminal_size has no answer for the standard handles of the process") {
    List(PredefImpl.core_stdin, PredefImpl.core_stdout, PredefImpl.core_stderr)
      .foreach { h =>
        assertEquals(
          errorTag(PredefImpl.prog_core_terminal_size(h)),
          ioErrUnsupported
        )
      }
  }

  test("a run that reads a string has no terminal on its standard handles") {
    val no = right(False)
    assertEquals(
      PredefImpl.runProg(askStandardHandles, "input").result,
      Right(Tuple(no, no, no))
    )
    val sizes = List(
      PredefImpl.core_stdin,
      PredefImpl.core_stdout,
      PredefImpl.core_stderr
    )
      .map(h =>
        PredefImpl.runProg(PredefImpl.prog_core_terminal_size(h), "").result
      )
    assertEquals(sizes, List.fill(3)(Right(VOption.none)))
  }

  test("a run on the streams of the process asks the console") {
    // A value that is not a function is the program itself.
    assertEquals(
      PredefImpl.runProgMainWithSystemStdin(askStandardHandles, Nil).result,
      Right(Tuple(right(True), right(True), left(ioErrUnsupported)))
    )
  }

  test("an open file has no answer and a closed one is a bad descriptor") {
    val path = Files.createTempFile("bosatsu-terminal-", ".txt")
    try {
      val h = success(PredefImpl.prog_core_open_file(pathValue(path), readMode))
      assertEquals(errorTag(isTerminal(h, unasked)), ioErrUnsupported)
      assertEquals(
        errorTag(PredefImpl.prog_core_terminal_size(h)),
        ioErrUnsupported
      )
      val _ = success(PredefImpl.prog_core_close(h))
      assertEquals(errorTag(isTerminal(h, unasked)), ioErrBadFileDescriptor)
      assertEquals(
        errorTag(PredefImpl.prog_core_terminal_size(h)),
        ioErrBadFileDescriptor
      )
    } finally Files.delete(path)
  }

  test("a directory is not a terminal") {
    val dir = Files.createTempDirectory("bosatsu-terminal-")
    try {
      UnownedEffect(PredefImpl.prog_core_open_dir(pathValue(dir))) match {
        case Right(h) =>
          assertEquals(success(isTerminal(h, unasked)), False: Value)
          assertEquals(
            success(PredefImpl.prog_core_terminal_size(h)),
            VOption.none
          )
          val _ = success(PredefImpl.prog_core_close(h))
          assertEquals(errorTag(isTerminal(h, unasked)), ioErrBadFileDescriptor)
          assertEquals(
            errorTag(PredefImpl.prog_core_terminal_size(h)),
            ioErrBadFileDescriptor
          )
        case Left(err) =>
          // The macOS JDK can lack SecureDirectoryStream.
          assertEquals(err.asSum.variant, ioErrUnsupported)
      }
    } finally Files.delete(dir)
  }

  test("neither end of a pipe to a child is a terminal") {
    if (Platform.detectOs() ne OsPlatformId.Windows) {
      val spawned = success(
        JvmCommands.spawnPrepared(
          Tuple(
            Str("/bin/sh"),
            VList(List(Str("-c"), Str("cat"))),
            VOption.none,
            False,
            VList(Nil)
          ),
          Tuple(pipe, pipe, discard)
        )
      ).asProduct
      val child = spawned.get(0)
      try {
        (spawned.get(1), spawned.get(2)) match {
          case (VOption(Some(input)), VOption(Some(output))) =>
            List(input, output).foreach { h =>
              assertEquals(success(isTerminal(h, unasked)), False: Value)
              assertEquals(
                success(PredefImpl.prog_core_terminal_size(h)),
                VOption.none
              )
            }
            // Closing its stdin ends cat.
            List(input, output).foreach { h =>
              val _ = success(PredefImpl.prog_core_close(h))
              assertEquals(
                errorTag(isTerminal(h, unasked)),
                ioErrBadFileDescriptor
              )
              assertEquals(
                errorTag(PredefImpl.prog_core_terminal_size(h)),
                ioErrBadFileDescriptor
              )
            }
          case other => fail(s"expected two pipes, found: ${other.show}")
        }
      } finally {
        val _ = success(PredefImpl.prog_core_kill(child))
        val _ = success(PredefImpl.prog_core_wait(child))
      }
    }
  }

  test("is_terminal rejects a value that is not a handle") {
    assertEquals(errorTag(isTerminal(UnitValue, unasked)), ioErrInvalidArgument)
    assertEquals(
      errorTag(PredefImpl.prog_core_terminal_size(UnitValue)),
      ioErrInvalidArgument
    )
  }
}
