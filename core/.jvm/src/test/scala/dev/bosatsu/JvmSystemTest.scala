package dev.bosatsu

import Value.{ExternalValue, Str, Tuple, VInt, VOption}
import EqCompare.given
import java.nio.charset.CharacterCodingException
import java.nio.file.{Files, NoSuchFileException, Path, Paths}

class JvmSystemTest extends munit.FunSuite {

  // An absolute path on any host. A leading slash alone is not absolute on
  // Windows.
  private val absoluteHome: Path = Paths.get("bosatsu-home").toAbsolutePath
  private val otherHome: Path = Paths.get("other-home").toAbsolutePath

  private def success(prog: Value): Value =
    UnownedEffect(prog) match {
      case Right(value) => value
      case Left(err)    => fail(s"expected success, got error: ${err.show}")
    }

  private def asPath(value: Value): Path =
    value match {
      case ExternalValue(b: PredefImpl.BytesValue) => JvmPathBytes.toPath(b)
      case other => fail(s"expected a Path value, found: ${other.show}")
    }

  test("home_dir takes the variable before user.home") {
    assertEquals(
      JvmSystem.homePath(Some(absoluteHome.toString), Some(otherHome.toString)),
      Some(absoluteHome)
    )
  }

  test("home_dir treats an empty or missing variable as unset") {
    assertEquals(
      JvmSystem.homePath(Some(""), Some(otherHome.toString)),
      Some(otherHome)
    )
    assertEquals(
      JvmSystem.homePath(None, Some(otherHome.toString)),
      Some(otherHome)
    )
  }

  test("home_dir is None unless the path is absolute") {
    // A relative variable does not fall back to user.home.
    assertEquals(
      JvmSystem.homePath(Some("relative/home"), Some(otherHome.toString)),
      None
    )
    // The JVM reports "?" for an account with no entry.
    assertEquals(JvmSystem.homePath(None, Some("?")), None)
    assertEquals(JvmSystem.homePath(None, Some("")), None)
    assertEquals(JvmSystem.homePath(None, None), None)
  }

  test("hostname takes a set variable without asking further") {
    assertEquals(
      JvmSystem.hostName(
        Some("from-env"),
        () => fail("unexpected read of the kernel's name"),
        () => fail("unexpected lookup")
      ),
      "from-env"
    )
  }

  test("hostname takes the kernel's name before the lookup") {
    val kernel = () => Some("from-kernel")
    val lookup = () => fail("unexpected lookup")
    assertEquals(JvmSystem.hostName(Some(""), kernel, lookup), "from-kernel")
    assertEquals(JvmSystem.hostName(None, kernel, lookup), "from-kernel")
  }

  test("hostname looks the name up when nothing else has it") {
    assertEquals(
      JvmSystem.hostName(None, () => None, () => "looked-up"),
      "looked-up"
    )
    assertEquals(
      JvmSystem.hostName(Some(""), () => Some(""), () => "looked-up"),
      "looked-up"
    )
  }

  test("the kernel's host name is the file's text without its newline") {
    val file = Files.createTempFile("bosatsu_system", ".hostname")
    try {
      val _ = Files.writeString(file, "from-kernel\n")
      assertEquals(JvmSystem.kernelHostName(file), Some("from-kernel"))
      val _ = Files.write(file, Array[Byte](104, -1, 10))
      val _ = intercept[CharacterCodingException] {
        JvmSystem.kernelHostName(file)
      }
    } finally Files.delete(file)
    // A host with no such file, as on macOS and Windows.
    assertEquals(JvmSystem.kernelHostName(file), None)
  }

  test("a host name that is not text is a CharacterCodingException") {
    assertEquals(JvmSystem.textValue("host"), Str("host"))
    val _ = intercept[CharacterCodingException] {
      JvmSystem.textValue("host\ud800")
    }
  }

  test("working_dir fails for a directory that is gone, or is a file") {
    val dir = Files.createTempDirectory("bosatsu_system")
    val file = Files.createTempFile("bosatsu_system", ".txt")
    try {
      assertEquals(JvmSystem.existingDirectory(dir), dir)
      val _ = intercept[NoSuchFileException] {
        JvmSystem.existingDirectory(file)
      }
    } finally {
      Files.delete(file)
      Files.delete(dir)
    }
    val _ = intercept[NoSuchFileException] {
      JvmSystem.existingDirectory(dir)
    }
  }

  test("working_dir is the absolute directory of the JVM") {
    val dir = asPath(success(JvmSystem.workingDir))
    assert(dir.isAbsolute, dir.toString)
    assertEquals(dir, Paths.get("").toAbsolutePath)
  }

  test("home_dir is an absolute path when there is one") {
    success(JvmSystem.homeDir) match {
      case VOption(Some(home)) => assert(asPath(home).isAbsolute)
      case VOption(None)       => ()
      case other               => fail(s"expected an Option, found: ${other.show}")
    }
  }

  test("hostname is not empty") {
    success(JvmSystem.hostname) match {
      case Str(name) => assert(name.nonEmpty)
      case other     => fail(s"expected a String, found: ${other.show}")
    }
  }

  test("process_id is the id of this JVM") {
    success(JvmSystem.processId) match {
      case VInt(pid) =>
        assertEquals(pid.longValueExact, ProcessHandle.current().pid())
      case other => fail(s"expected an Int, found: ${other.show}")
    }
  }

  test("available_parallelism is at least one") {
    success(JvmSystem.availableParallelism) match {
      case VInt(cpus) => assert(cpus.signum > 0, cpus.toString)
      case other      => fail(s"expected an Int, found: ${other.show}")
    }
  }

  test("native_platform is os.name and os.arch") {
    success(JvmSystem.nativePlatform) match {
      case Tuple(Str(os), Str(arch)) =>
        assertEquals(os, System.getProperty("os.name"))
        assertEquals(arch, System.getProperty("os.arch"))
      case other => fail(s"expected two Strings, found: ${other.show}")
    }
  }
}
