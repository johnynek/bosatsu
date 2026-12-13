package dev.bosatsu

import Value._
import java.nio.charset.CharacterCodingException
import java.nio.file.{Files, Path => JPath, Paths}
import java.util.Comparator

class PredefIoCoreTest extends munit.FunSuite {

  private val createNewOpenMode: Value = SumValue(3, UnitValue)
  private val ioErrAlreadyExists = 2
  private val ioErrInvalidArgument = 12

  private def runProg(prog: Value): Either[Value, Value] =
    PredefImpl.runProg(prog).result

  private def expectRight(result: Either[Value, Value]): Value =
    result match {
      case Right(v) => v
      case Left(err) =>
        fail(s"expected success, got error: $err")
    }

  private def expectLeft(result: Either[Value, Value]): Value =
    result match {
      case Left(err) => err
      case Right(v) =>
        fail(s"expected error, got success: $v")
    }

  private def ioErrorTagAndContext(err: Value): (Int, String) =
    err match {
      case s: SumValue =>
        if (s.value.values.nonEmpty) {
          s.value.get(0) match {
            case Str(context) => (s.variant, context)
            case other        =>
              fail(s"expected IOError context String, found: $other")
          }
        } else fail(s"expected IOError payload, found: $err")
      case other =>
        fail(s"expected IOError sum value, found: $other")
    }

  private def asPath(pathValue: Value): JPath =
    pathValue match {
      case Str(path) => Paths.get(path)
      case p: ProductValue if p.values.length == 1 =>
        p.get(0) match {
          case Str(path) => Paths.get(path)
          case other     => fail(s"expected Path string field, found: $other")
        }
      case other =>
        fail(s"expected Path value, found: $other")
    }

  private def asTuple2(value: Value): (Value, Value) =
    value match {
      case p: ProductValue if p.values.length == 2 =>
        (p.get(0), p.get(1))
      case other =>
        fail(s"expected tuple2 value, found: $other")
    }

  private def deleteTree(path: JPath): Unit =
    if (Files.exists(path)) {
      val walk = Files.walk(path)
      try {
        val it = walk.sorted(Comparator.reverseOrder()).iterator()
        while (it.hasNext) {
          val _ = Files.deleteIfExists(it.next())
          ()
        }
      } finally walk.close()
    }

  private def bytesValue(text: String): Value = {
    val bytes = Bytes.fromUTF8String(text)
    ExternalValue(PredefImpl.BytesValue(bytes, 0, bytes.length))
  }

  test("host text keeps scalar values and repairs unpaired surrogates") {
    val malformed = "a\ud800🙂\udc80b"
    assert(!PredefImpl.isUnicode(malformed))
    assertEquals(PredefImpl.hostText(malformed), "a�🙂�b")
  }

  test("Unix byte paths survive URI escaping, slices, and display collisions") {
    if (Platform.detectOs() ne OsPlatformId.Windows) {
      val raw = Bytes.unsafeFromArray(
        Array[Byte](0, 47, 120, 37, 43, -1, 0)
      )
      val p = JvmPathBytes.toPath(PredefImpl.BytesValue(raw, 1, 5))
      assertEquals(JvmPathBytes.fromPath(p).copyToArray.toList, List[Byte](47, 120, 37, 43, -1))
      val _ = intercept[CharacterCodingException](JvmPathBytes.text(p))
      val relative = JvmPathBytes.toPath(PredefImpl.BytesValue(raw, 2, 4))
      assertEquals(relative, p.getFileName)

      // ProcessBuilder only accepts a File. Reject the unrepresentable
      // directory before trying to start a process in a different one.
      val cwd = VOption.some(ExternalValue(PredefImpl.BytesValue(raw, 1, 5)))
      val command = Value.Tuple(Str("/missing"), VList.VNil, cwd, False, VList.VNil)
      val stdio = Value.Tuple(UnitValue, UnitValue, UnitValue)
      val err = expectLeft(runProg(JvmCommands.spawnPrepared(command, stdio)))
      assertEquals(ioErrorTagAndContext(err)._1, 13)
    }
  }

  test("list_dir and rename distinguish invalid bytes from a real replacement character") {
    if (Platform.detectOs() eq OsPlatformId.Linux) {
      val dir = Files.createTempDirectory("bosatsu-path-")
      try {
        val base = bytesValue(dir.toString)
        val prefix = Bytes.fromUTF8String(dir.toString + "/x").copyToArray
        val raw = PredefImpl.pathValue(Bytes.unsafeFromArray(prefix :+ (-1).toByte))
        val unicode = bytesValue(dir.toString + "/x�")
        List(raw, unicode).foreach { child =>
          val handle = expectRight(runProg(PredefImpl.prog_core_open_file(child, createNewOpenMode)))
          val _ = expectRight(runProg(PredefImpl.prog_core_close(handle)))
        }
        val found = expectRight(runProg(PredefImpl.prog_core_list_dir(base)))
        assertEquals(found, VList(List(unicode, raw)))
        val legacy = expectLeft(runProg(PredefImpl.prog_core_list_dir(Str(dir.toString))))
        assertEquals(ioErrorTagAndContext(legacy)._1, 13)
        val moved = bytesValue(dir.toString + "/moved")
        val _ = expectRight(runProg(PredefImpl.prog_core_rename(raw, moved)))
        assert(Files.exists(dir.resolve("x�")))
        assert(Files.exists(dir.resolve("moved")))
      } finally deleteTree(dir)
    }
  }

  test("byte reads and writes on captured stdio see exactly the program's bytes") {
    val readTwo = PredefImpl.runProg(
      PredefImpl.prog_core_read_bytes(PredefImpl.core_stdin, VInt(2)),
      stdin = "abc"
    )
    assertEquals(readTwo.result, Right(VOption.some(bytesValue("ab"))))

    val readAll = PredefImpl.runProg(
      PredefImpl.prog_core_read_all_bytes(PredefImpl.core_stdin, VInt(2)),
      stdin = "hello"
    )
    assertEquals(readAll.result, Right(bytesValue("hello")))

    val wroteOut = PredefImpl.runProg(
      PredefImpl.prog_core_write_bytes(PredefImpl.core_stdout, bytesValue("out ☃"))
    )
    assertEquals(wroteOut.stdout, "out ☃")

    val wroteErr = PredefImpl.runProg(
      PredefImpl.prog_core_write_bytes(PredefImpl.core_stderr, bytesValue("err"))
    )
    assertEquals(wroteErr.stderr, "err")

    // "€" is three UTF-8 bytes, so a one-character read must pull two more,
    // and the first of those still leaves an incomplete sequence.
    val euro = PredefImpl.runProg(
      PredefImpl.prog_core_read_utf8(PredefImpl.core_stdin, VInt(1)),
      stdin = "€"
    )
    assertEquals(euro.result, Right(VOption.some(Str("€"))))

    // Outside a program run there is no captured stdin to read from.
    assertEquals(PredefImpl.runtimeReadBytes(1), None)
  }

  test("read_utf8 never splits a surrogate pair across Bosatsu strings") {
    val file = Files.createTempFile("bosatsu-utf8-", ".txt")
    try {
      val _ = Files.writeString(file, "🙂z")
      val reader = expectRight(runProg(
        PredefImpl.prog_core_open_file(bytesValue(file.toString), SumValue(0, UnitValue))
      ))
      try {
        def one = runProg(PredefImpl.prog_core_read_utf8(reader, VInt(1)))
        assertEquals(one, Right(VOption.some(Str("🙂"))))
        assertEquals(one, Right(VOption.some(Str("z"))))
        assertEquals(one, Right(VOption.none))
      } finally {
        val _ = expectRight(runProg(PredefImpl.prog_core_close(reader)))
      }
    } finally Files.delete(file)
  }

  test("byte writes and reads through file handles round trip") {
    val tempDir = Files.createTempDirectory("bosatsu-file-bytes")
    try {
      val path = Str(tempDir.resolve("data.bin").toString)
      val writer = expectRight(
        runProg(PredefImpl.prog_core_open_file(path, SumValue(1, UnitValue)))
      )
      val _ = expectRight(
        runProg(PredefImpl.prog_core_write_bytes(writer, bytesValue("bytes ☃")))
      )
      val _ = expectRight(runProg(PredefImpl.prog_core_close(writer)))

      val reader = expectRight(
        runProg(PredefImpl.prog_core_open_file(path, SumValue(0, UnitValue)))
      )
      assertEquals(
        runProg(PredefImpl.prog_core_read_bytes(reader, VInt(64))),
        Right(VOption.some(bytesValue("bytes ☃")))
      )
      val _ = expectRight(runProg(PredefImpl.prog_core_close(reader)))
    } finally deleteTree(tempDir)
  }

  test("prog_core_open_file CreateNew is atomic and returns context-rich errors") {
    val tempDir = Files.createTempDirectory("bosatsu-open-file")
    try {
      val path = tempDir.resolve("lock")
      val handle = expectRight(
        runProg(
          PredefImpl.prog_core_open_file(Str(path.toString), createNewOpenMode)
        )
      )
      val _ = expectRight(runProg(PredefImpl.prog_core_close(handle)))

      val alreadyExistsErr = expectLeft(
        runProg(
          PredefImpl.prog_core_open_file(Str(path.toString), createNewOpenMode)
        )
      )
      val (alreadyExistsTag, alreadyExistsContext) =
        ioErrorTagAndContext(alreadyExistsErr)
      assertEquals(alreadyExistsTag, ioErrAlreadyExists)
      assert(
        alreadyExistsContext.contains("open_file(") &&
          alreadyExistsContext.contains("mode=CreateNew") &&
          alreadyExistsContext.contains("opening file failed"),
        alreadyExistsContext
      )

      val invalidModeErr = expectLeft(
        runProg(
          PredefImpl.prog_core_open_file(
            Str(tempDir.resolve("lock2").toString),
            SumValue(99, UnitValue)
          )
        )
      )
      val (invalidModeTag, invalidModeContext) = ioErrorTagAndContext(
        invalidModeErr
      )
      assertEquals(invalidModeTag, ioErrInvalidArgument)
      assert(
        invalidModeContext.contains("mode=<invalid OpenMode>"),
        invalidModeContext
      )

      val invalidPathErr = expectLeft(
        runProg(
          PredefImpl.prog_core_open_file(
            Str("\u0000bad-path"),
            createNewOpenMode
          )
        )
      )
      val (invalidPathTag, invalidPathContext) = ioErrorTagAndContext(
        invalidPathErr
      )
      assertEquals(invalidPathTag, ioErrInvalidArgument)
      assert(
        invalidPathContext.contains("path=<invalid Path>") &&
          invalidPathContext.contains("mode=CreateNew"),
        invalidPathContext
      )

      val invalidPathTypeErr = expectLeft(
        runProg(PredefImpl.prog_core_open_file(VInt(1), Str("not-a-mode")))
      )
      val (invalidPathTypeTag, invalidPathTypeContext) = ioErrorTagAndContext(
        invalidPathTypeErr
      )
      assertEquals(invalidPathTypeTag, ioErrInvalidArgument)
      assert(invalidPathTypeContext.nonEmpty, invalidPathTypeContext)
    } finally deleteTree(tempDir)
  }

  test("prog_core_create_temp_file supports default and explicit dirs with rich argument validation") {
    val tempDir = Files.createTempDirectory("bosatsu-temp-file")
    var explicitTemp: Option[JPath] = None
    var defaultTemp: Option[JPath] = None
    try {
      val explicitResult = expectRight(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.some(Str(tempDir.toString)),
            Str("bo"),
            Str(".tmp")
          )
        )
      )
      val (explicitPathValue, explicitHandle) = asTuple2(explicitResult)
      val explicitPath = asPath(explicitPathValue)
      explicitTemp = Some(explicitPath)
      assert(Files.exists(explicitPath), explicitPath.toString)
      assertEquals(explicitPath.getParent, tempDir)
      val _ = expectRight(runProg(PredefImpl.prog_core_close(explicitHandle)))

      val defaultResult = expectRight(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.none,
            Str(""),
            Str(".tmp")
          )
        )
      )
      val (defaultPathValue, defaultHandle) = asTuple2(defaultResult)
      val defaultPath = asPath(defaultPathValue)
      defaultTemp = Some(defaultPath)
      assert(Files.exists(defaultPath), defaultPath.toString)
      val _ = expectRight(runProg(PredefImpl.prog_core_close(defaultHandle)))

      val badDirOptionErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            Str("not-an-option"),
            Str("abc"),
            Str(".tmp")
          )
        )
      )
      val (badDirOptionTag, badDirOptionContext) = ioErrorTagAndContext(
        badDirOptionErr
      )
      assertEquals(badDirOptionTag, ioErrInvalidArgument)
      assert(
        badDirOptionContext.contains("invalid temp file dir"),
        badDirOptionContext
      )

      val badPrefixTypeErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.none,
            VInt(7),
            Str(".tmp")
          )
        )
      )
      val (badPrefixTypeTag, badPrefixTypeContext) = ioErrorTagAndContext(
        badPrefixTypeErr
      )
      assertEquals(badPrefixTypeTag, ioErrInvalidArgument)
      assert(
        badPrefixTypeContext.contains("prefix=<invalid String>"),
        badPrefixTypeContext
      )

      val badSuffixTypeErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.none,
            Str("abc"),
            VInt(9)
          )
        )
      )
      val (badSuffixTypeTag, badSuffixTypeContext) = ioErrorTagAndContext(
        badSuffixTypeErr
      )
      assertEquals(badSuffixTypeTag, ioErrInvalidArgument)
      assert(
        badSuffixTypeContext.contains("suffix=<invalid String>"),
        badSuffixTypeContext
      )

      val badPrefixErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.none,
            Str("bad/name"),
            Str(".tmp")
          )
        )
      )
      val (badPrefixTag, badPrefixContext) = ioErrorTagAndContext(badPrefixErr)
      assertEquals(badPrefixTag, ioErrInvalidArgument)
      assert(
        badPrefixContext.contains("invalid temp file prefix"),
        badPrefixContext
      )

      val badSuffixErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.none,
            Str("abc"),
            Str("bad/name")
          )
        )
      )
      val (badSuffixTag, badSuffixContext) = ioErrorTagAndContext(badSuffixErr)
      assertEquals(badSuffixTag, ioErrInvalidArgument)
      assert(
        badSuffixContext.contains("invalid temp file suffix"),
        badSuffixContext
      )

      val badDirPathErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.some(Str("\u0000bad-dir")),
            Str("abc"),
            Str(".tmp")
          )
        )
      )
      val (badDirPathTag, badDirPathContext) = ioErrorTagAndContext(
        badDirPathErr
      )
      assertEquals(badDirPathTag, ioErrInvalidArgument)
      assert(
        badDirPathContext.contains("invalid temp file dir"),
        badDirPathContext
      )
    } finally {
      explicitTemp.foreach(Files.deleteIfExists(_))
      defaultTemp.foreach(Files.deleteIfExists(_))
      deleteTree(tempDir)
    }
  }

  test("prog_core_create_temp_dir supports default and explicit dirs with rich argument validation") {
    val tempDir = Files.createTempDirectory("bosatsu-temp-dir")
    var explicitTempDir: Option[JPath] = None
    var defaultTempDir: Option[JPath] = None
    try {
      val explicitResult = expectRight(
        runProg(
          PredefImpl.prog_core_create_temp_dir(
            VOption.some(Str(tempDir.toString)),
            Str("xy")
          )
        )
      )
      val explicitCreatedDir = asPath(explicitResult)
      explicitTempDir = Some(explicitCreatedDir)
      assert(Files.isDirectory(explicitCreatedDir), explicitCreatedDir.toString)
      assertEquals(explicitCreatedDir.getParent, tempDir)

      val defaultResult = expectRight(
        runProg(
          PredefImpl.prog_core_create_temp_dir(
            VOption.none,
            Str("")
          )
        )
      )
      val defaultCreatedDir = asPath(defaultResult)
      defaultTempDir = Some(defaultCreatedDir)
      assert(Files.isDirectory(defaultCreatedDir), defaultCreatedDir.toString)

      val badDirOptionErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_dir(
            Str("not-an-option"),
            Str("abc")
          )
        )
      )
      val (badDirOptionTag, badDirOptionContext) = ioErrorTagAndContext(
        badDirOptionErr
      )
      assertEquals(badDirOptionTag, ioErrInvalidArgument)
      assert(
        badDirOptionContext.contains("invalid temp dir"),
        badDirOptionContext
      )

      val badPrefixTypeErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_dir(
            VOption.none,
            VInt(1)
          )
        )
      )
      val (badPrefixTypeTag, badPrefixTypeContext) = ioErrorTagAndContext(
        badPrefixTypeErr
      )
      assertEquals(badPrefixTypeTag, ioErrInvalidArgument)
      assert(
        badPrefixTypeContext.contains("prefix=<invalid String>"),
        badPrefixTypeContext
      )

      val badPrefixErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_dir(
            VOption.none,
            Str("bad/name")
          )
        )
      )
      val (badPrefixTag, badPrefixContext) = ioErrorTagAndContext(badPrefixErr)
      assertEquals(badPrefixTag, ioErrInvalidArgument)
      assert(
        badPrefixContext.contains("invalid temp dir prefix"),
        badPrefixContext
      )

      val badDirPathErr = expectLeft(
        runProg(
          PredefImpl.prog_core_create_temp_dir(
            VOption.some(Str("\u0000bad-dir")),
            Str("abc")
          )
        )
      )
      val (badDirPathTag, badDirPathContext) = ioErrorTagAndContext(
        badDirPathErr
      )
      assertEquals(badDirPathTag, ioErrInvalidArgument)
      assert(badDirPathContext.contains("invalid temp dir"), badDirPathContext)
    } finally {
      explicitTempDir.foreach(deleteTree)
      defaultTempDir.foreach(deleteTree)
      deleteTree(tempDir)
    }
  }
}
