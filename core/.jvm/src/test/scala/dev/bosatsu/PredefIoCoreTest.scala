package dev.bosatsu

import Value._
import EqCompare.given
import java.nio.charset.CharacterCodingException
import java.nio.file.{Files, Path => JPath}
import java.util.Comparator

class PredefIoCoreTest extends munit.FunSuite {

  private val createNewOpenMode: Value =
    SumValue(5, ProductValue.single(SumValue(0, UnitValue)))
  private val ioErrAlreadyExists = 2
  private val ioErrNotDirectory = 3
  private val ioErrCrossDeviceLink = 8
  private val ioErrInvalidArgument = 12
  private val ioErrBadFileDescriptor = 14
  private val ioErrUnsupported = 19

  private def assertIoError(prog: Value, tag: Int): Unit =
    assertEquals(ioErrorTagAndContext(expectLeft(runProg(prog)))._1, tag)

  // These tests keep a handle across several steps. A run would close it
  // when the step that opened it ended, so each step is evaluated unowned.
  private def runProg(prog: Value): Either[Value, Value] =
    UnownedEffect(prog)

  private def expectRight(result: Either[Value, Value]): Value =
    result match {
      case Right(v)  => v
      case Left(err) =>
        fail(s"expected success, got error: ${err.show}")
    }

  private def expectLeft(result: Either[Value, Value]): Value =
    result match {
      case Left(err) => err
      case Right(v)  =>
        fail(s"expected error, got success: ${v.show}")
    }

  private def ioErrorTagAndContext(err: Value): (Int, String) =
    err match {
      case s: SumValue =>
        if (s.size > 0) {
          s.get(0) match {
            case Str(context) => (s.variant, context)
            case other        =>
              fail(s"expected IOError context String, found: ${other.show}")
          }
        } else fail(s"expected IOError payload, found: ${err.show}")
      case other =>
        fail(s"expected IOError sum value, found: ${other.show}")
    }

  private def asPath(pathValue: Value): JPath =
    pathValue match {
      case ExternalValue(b: PredefImpl.BytesValue) => JvmPathBytes.toPath(b)
      case other => fail(s"expected Path value, found: ${other.show}")
    }

  private def asTuple2(value: Value): (Value, Value) =
    value match {
      case p: ProductValue if p.size == 2 =>
        (p.get(0), p.get(1))
      case other =>
        fail(s"expected tuple2 value, found: ${other.show}")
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

  private def bytesValue(text: String): Value =
    PredefImpl.pathValue(Bytes.fromUTF8String(text))

  test("an interrupted sleep leaves the run with the interrupt pending") {
    val sleep = PredefImpl.prog_core_sleep(VInt(1000000000))
    Thread.currentThread().interrupt()
    try {
      val _ = ProgFibers.run(sleep)
      fail("an interrupted sleep returned a program outcome")
    } catch {
      case _: InterruptedException =>
        assert(Thread.currentThread().isInterrupted)
    } finally {
      // Do not let the interrupt reach the test runner.
      val _ = Thread.interrupted()
    }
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
      assertEquals(
        JvmPathBytes.fromPath(p).copyToArray.toList,
        List[Byte](47, 120, 37, 43, -1)
      )
      val _ = intercept[CharacterCodingException](JvmPathBytes.text(p))
      val relative = JvmPathBytes.toPath(PredefImpl.BytesValue(raw, 2, 4))
      assertEquals(relative, p.getFileName)
      assertEquals(
        JvmPathBytes.fileNameBytes(relative).copyToArray.toList,
        List[Byte](120, 37, 43, -1)
      )

      // ProcessBuilder only accepts a File. Reject the unrepresentable
      // directory before trying to start a process in a different one.
      val cwd = VOption.some(ExternalValue(PredefImpl.BytesValue(raw, 1, 5)))
      val command =
        Value.Tuple(Str("/missing"), VList.VNil, cwd, False, VList.VNil)
      val stdio = Value.Tuple(UnitValue, UnitValue, UnitValue)
      val err = expectLeft(runProg(JvmCommands.spawnPrepared(command, stdio)))
      assertEquals(ioErrorTagAndContext(err)._1, 13)
    }
  }

  test("canonicalize requires a directory before a trailing slash") {
    if (Platform.detectOs() ne OsPlatformId.Windows) {
      val dir = Files.createTempDirectory("bosatsu-canonical-")
      try {
        val file = Files.createFile(dir.resolve("leaf"))
        def withSlash(path: JPath): Value =
          PredefImpl.prog_core_canonicalize(bytesValue(path.toString + "/"))

        assertEquals(
          asPath(expectRight(runProg(withSlash(dir)))),
          dir.toRealPath()
        )
        assertIoError(withSlash(file), ioErrNotDirectory)
      } finally deleteTree(dir)
    }
  }

  test("a hard link across filesystems reports CrossDeviceLink") {
    // Linux procfs provides a second filesystem without requiring a
    // writable second mount. Only the destination needs to be writable.
    val source = JPath.of("/proc/self/status")
    if (
      (Platform.detectOs() eq OsPlatformId.Linux) && Files.isRegularFile(source)
    ) {
      val dir = Files.createTempDirectory("bosatsu-hard-link-")
      try {
        val dest = dir.resolve("link")
        val key = ReservedPackage.IoFile.external("native_create_hard_link")
        Predef.jvmExternals.toMap(key) match {
          case FfiCall.Fn2(link) =>
            assertIoError(
              link(bytesValue(source.toString), bytesValue(dest.toString)),
              ioErrCrossDeviceLink
            )
            assert(!Files.exists(dest))
          case other =>
            fail(s"expected a two-argument hard link operation, got $other")
        }
      } finally deleteTree(dir)
    }
  }

  test(
    "list_dir and rename distinguish invalid bytes from a real replacement character"
  ) {
    if (Platform.detectOs() eq OsPlatformId.Linux) {
      val dir = Files.createTempDirectory("bosatsu-path-")
      try {
        val base = bytesValue(dir.toString)
        val prefix = Bytes.fromUTF8String(dir.toString + "/x").copyToArray
        val raw =
          PredefImpl.pathValue(Bytes.unsafeFromArray(prefix :+ (-1).toByte))
        val unicode = bytesValue(dir.toString + "/x�")
        List(raw, unicode).foreach { child =>
          val handle = expectRight(
            runProg(PredefImpl.prog_core_open_file(child, createNewOpenMode))
          )
          val _ = expectRight(runProg(PredefImpl.prog_core_close(handle)))
        }
        val found = expectRight(runProg(PredefImpl.prog_core_list_dir(base)))
        assertEquals(found, VList(List(unicode, raw)))
        assertEquals(
          asPath(expectRight(runProg(PredefImpl.prog_core_canonicalize(raw)))),
          asPath(raw).toRealPath()
        )
        val parent = expectRight(runProg(PredefImpl.prog_core_open_dir(base)))
        try {
          val names =
            expectRight(runProg(PredefImpl.prog_core_list_dir_handle(parent)))
          val name =
            PredefImpl.pathValue(Bytes.unsafeFromArray(Array[Byte](120, -1)))
          assertEquals(names, VList(List(bytesValue("x�"), name)))
          val _ =
            expectRight(runProg(PredefImpl.prog_core_stat_at(parent, name)))
        } finally {
          val _ = expectRight(runProg(PredefImpl.prog_core_close(parent)))
        }
        val moved = bytesValue(dir.toString + "/moved")
        val _ = expectRight(
          runProg(
            PredefImpl.prog_core_rename(raw, moved, SumValue(1, UnitValue))
          )
        )
        assert(Files.exists(dir.resolve("x�")))
        assert(Files.exists(dir.resolve("moved")))
      } finally deleteTree(dir)
    }
  }

  test(
    "byte reads and writes on captured stdio see exactly the program's bytes"
  ) {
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
      PredefImpl.prog_core_write_bytes(
        PredefImpl.core_stdout,
        bytesValue("out ☃")
      )
    )
    assertEquals(wroteOut.stdout, "out ☃")

    val wroteErr = PredefImpl.runProg(
      PredefImpl.prog_core_write_bytes(
        PredefImpl.core_stderr,
        bytesValue("err")
      )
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
    assertEquals(PredefImpl.runtimeStdin, None)
  }

  test("read_utf8 never splits a surrogate pair across Bosatsu strings") {
    val file = Files.createTempFile("bosatsu-utf8-", ".txt")
    try {
      val _ = Files.writeString(file, "🙂z")
      val reader = expectRight(
        runProg(
          PredefImpl.prog_core_open_file(
            bytesValue(file.toString),
            SumValue(0, UnitValue)
          )
        )
      )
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

  test(
    "open_file rejects a final symlink and open_file_follow reads through it"
  ) {
    val dir = Files.createTempDirectory("bosatsu-follow-")
    try {
      val target = Files.writeString(dir.resolve("data.txt"), "hello")
      val link =
        Files.createSymbolicLink(dir.resolve("data-link"), target.getFileName)
      val linkPath = bytesValue(link.toString)
      val read = SumValue(0, UnitValue)
      val _ =
        expectLeft(runProg(PredefImpl.prog_core_open_file(linkPath, read)))
      val reader = expectRight(
        runProg(PredefImpl.prog_core_open_file_follow(linkPath, read))
      )
      try
        assertEquals(
          runProg(PredefImpl.prog_core_read_utf8(reader, VInt(16))),
          Right(VOption.some(Str("hello")))
        )
      finally {
        val _ = expectRight(runProg(PredefImpl.prog_core_close(reader)))
      }
      assertIoError(
        PredefImpl.prog_core_open_file_follow(linkPath, createNewOpenMode),
        ioErrAlreadyExists
      )
      val made = dir.resolve("made.txt")
      val dangling =
        Files.createSymbolicLink(dir.resolve("made-link"), made.getFileName)
      val appendOrCreate =
        SumValue(4, ProductValue.single(SumValue(0, UnitValue)))
      val appender = expectRight(
        runProg(
          PredefImpl.prog_core_open_file_follow(
            bytesValue(dangling.toString),
            appendOrCreate
          )
        )
      )
      val _ = expectRight(runProg(PredefImpl.prog_core_close(appender)))
      assert(
        Files.isRegularFile(made),
        "AppendOrCreate creates a dangling link's target"
      )
    } finally deleteTree(dir)
  }

  test("byte writes and reads through file handles round trip") {
    val tempDir = Files.createTempDirectory("bosatsu-file-bytes")
    try {
      val path = bytesValue(tempDir.resolve("data.bin").toString)
      val writer = expectRight(
        runProg(PredefImpl.prog_core_open_file(path, createNewOpenMode))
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

  test(
    "file operations preserve the logical position and reject stale handles"
  ) {
    val file = Files.createTempFile("bosatsu-cursor-", ".txt")
    try {
      val _ = Files.writeString(file, "a€z")
      val path = bytesValue(file.toString)
      val h = expectRight(
        runProg(PredefImpl.prog_core_open_file(path, SumValue(2, UnitValue)))
      )
      val huge = VInt(BigInt(1) << 100)
      try {
        // The decoder has seen the first byte of € but has returned only a.
        // Writing must overwrite that byte as well as the two continuations.
        assertEquals(
          runProg(PredefImpl.prog_core_read_utf8(h, VInt(2))),
          Right(VOption.some(Str("a")))
        )
        val _ =
          expectRight(runProg(PredefImpl.prog_core_write_utf8(h, Str("123"))))
        assertEquals(Files.readString(file), "a123z")
        assertIoError(PredefImpl.prog_core_seek(h, huge), ioErrInvalidArgument)
        assertIoError(
          PredefImpl.prog_core_truncate(h, VInt(-1)),
          ioErrInvalidArgument
        )
        assertIoError(
          PredefImpl.prog_core_truncate(h, VInt(6)),
          ioErrUnsupported
        )
        val _ = expectRight(runProg(PredefImpl.prog_core_truncate(h, VInt(2))))
        // A successful truncate must leave the logical offset at four.
        val _ = expectRight(
          runProg(PredefImpl.prog_core_write_bytes(h, bytesValue("!")))
        )
        val _ = expectRight(runProg(PredefImpl.prog_core_seek(h, VInt.Zero)))
        assertEquals(
          runProg(PredefImpl.prog_core_read_bytes(h, huge)),
          Right(VOption.some(bytesValue("a1\u0000\u0000!")))
        )
        assertIoError(PredefImpl.prog_core_stat_handle(h), ioErrUnsupported)
        assertIoError(
          PredefImpl.prog_core_set_mode(h, VInt(384)),
          ioErrUnsupported
        )
        assertIoError(
          PredefImpl.prog_core_set_mtime(h, VInt.Zero),
          ioErrUnsupported
        )
        assertIoError(PredefImpl.prog_core_same_file(h, h), ioErrUnsupported)
      } finally {
        val _ = expectRight(runProg(PredefImpl.prog_core_close(h)))
      }
      val _ = expectRight(runProg(PredefImpl.prog_core_close(h)))
      List(
        PredefImpl.prog_core_read_bytes(h, VInt.One),
        PredefImpl.prog_core_write_bytes(h, bytesValue("!")),
        PredefImpl.prog_core_write_utf8(h, Str("!")),
        PredefImpl.prog_core_seek(h, VInt.Zero),
        PredefImpl.prog_core_truncate(h, VInt.Zero),
        PredefImpl.prog_core_sync(h),
        PredefImpl.prog_core_stat_handle(h),
        PredefImpl.prog_core_set_mode(h, VInt(384)),
        PredefImpl.prog_core_set_mtime(h, VInt.Zero),
        PredefImpl.prog_core_set_mtime_at(h, bytesValue("child"), VInt.Zero),
        PredefImpl.prog_core_same_file(h, h),
        PredefImpl.prog_core_list_dir_handle(h)
      ).foreach(assertIoError(_, ioErrBadFileDescriptor))
      val reader = expectRight(
        runProg(PredefImpl.prog_core_open_file(path, SumValue(0, UnitValue)))
      )
      try
        assertIoError(
          PredefImpl.prog_core_truncate(reader, VInt.Zero),
          ioErrBadFileDescriptor
        )
      finally {
        val _ = expectRight(runProg(PredefImpl.prog_core_close(reader)))
      }
      assertEquals(Files.size(file), 5L)
    } finally Files.delete(file)
  }

  test(
    "directory operations stay on the opened parent after path replacement"
  ) {
    val root = Files.createTempDirectory("bosatsu-parent-")
    try {
      val path = Files.createDirectory(root.resolve("parent"))
      val name = bytesValue("child")
      val _ = Files.createDirectory(path.resolve("child"))
      runProg(PredefImpl.prog_core_open_dir(bytesValue(path.toString))) match {
        case Left(error) =>
          assertEquals(ioErrorTagAndContext(error)._1, ioErrUnsupported)
        case Right(parent) =>
          try {
            val moved = Files.move(path, root.resolve("moved"))
            val _ = Files.createDirectory(path)
            val _ = Files.writeString(path.resolve("child"), "unrelated")
            val child = expectRight(
              runProg(PredefImpl.prog_core_open_dir_at(parent, name))
            )
            try {
              assertEquals(
                runProg(PredefImpl.prog_core_same_file(parent, child)),
                Right(False)
              )
              assertEquals(
                runProg(PredefImpl.prog_core_same_file(child, child)),
                Right(True)
              )
              val _ =
                expectRight(runProg(PredefImpl.prog_core_stat_handle(child)))
              val _ = expectRight(
                runProg(PredefImpl.prog_core_set_mode(child, VInt(448)))
              )
              val _ = expectRight(
                runProg(PredefImpl.prog_core_set_mtime(child, VInt.Zero))
              )
              val actual = moved.resolve("child")
              assertEquals(Files.getLastModifiedTime(actual).toMillis, 0L)
              val when = VInt(2000000000)
              val _ = expectRight(
                runProg(PredefImpl.prog_core_set_mtime_at(parent, name, when))
              )
              assertEquals(Files.getLastModifiedTime(actual).toMillis, 2000L)
              assertIoError(
                PredefImpl
                  .prog_core_set_mtime_at(parent, name, VInt(BigInt(1) << 120)),
                ioErrInvalidArgument
              )
              val _ = Files.createSymbolicLink(
                moved.resolve("link"),
                actual.getFileName
              )
              assertIoError(
                PredefImpl.prog_core_set_mtime_at(
                  parent,
                  bytesValue("link"),
                  VInt.Zero
                ),
                ioErrUnsupported
              )
              assertEquals(Files.getLastModifiedTime(actual).toMillis, 2000L)
              assertIoError(
                PredefImpl.prog_core_create_dir_at(
                  child,
                  bytesValue("new"),
                  SumValue(0, UnitValue)
                ),
                ioErrUnsupported
              )
              assertEquals(
                runProg(PredefImpl.prog_core_list_dir_handle(child)),
                Right(VList(Nil))
              )
              assertIoError(
                PredefImpl.prog_core_read_utf8(child, VInt.One),
                ioErrBadFileDescriptor
              )
              assertIoError(
                PredefImpl.prog_core_seek(child, VInt.Zero),
                ioErrUnsupported
              )
              assertIoError(PredefImpl.prog_core_sync(child), ioErrUnsupported)
            } finally {
              val _ = expectRight(runProg(PredefImpl.prog_core_close(child)))
            }
            assertIoError(
              PredefImpl.prog_core_same_file(child, parent),
              ioErrBadFileDescriptor
            )
            assertIoError(
              PredefImpl.prog_core_stat_handle(child),
              ioErrBadFileDescriptor
            )
            val _ = expectRight(
              runProg(PredefImpl.prog_core_remove_at(parent, name, True))
            )
            assertEquals(
              runProg(PredefImpl.prog_core_stat_at(parent, name)),
              Right(VOption.none)
            )
            assert(!Files.exists(moved.resolve("child")))
            assertEquals(Files.readString(path.resolve("child")), "unrelated")
          } finally {
            val _ = expectRight(runProg(PredefImpl.prog_core_close(parent)))
          }
          assertIoError(
            PredefImpl.prog_core_list_dir_handle(parent),
            ioErrBadFileDescriptor
          )
      }
    } finally deleteTree(root)
  }

  test(
    "prog_core_open_file CreateNew is atomic and returns context-rich errors"
  ) {
    val tempDir = Files.createTempDirectory("bosatsu-open-file")
    try {
      val path = tempDir.resolve("lock")
      val handle = expectRight(
        runProg(
          PredefImpl.prog_core_open_file(
            bytesValue(path.toString),
            createNewOpenMode
          )
        )
      )
      val _ = expectRight(runProg(PredefImpl.prog_core_close(handle)))

      val alreadyExistsErr = expectLeft(
        runProg(
          PredefImpl.prog_core_open_file(
            bytesValue(path.toString),
            createNewOpenMode
          )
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
            bytesValue(tempDir.resolve("lock2").toString),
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
            bytesValue("\u0000bad-path"),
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

  test(
    "prog_core_create_temp_file supports default and explicit dirs with rich argument validation"
  ) {
    val tempDir = Files.createTempDirectory("bosatsu-temp-file")
    var explicitTemp: Option[JPath] = None
    var defaultTemp: Option[JPath] = None
    try {
      val explicitResult = expectRight(
        runProg(
          PredefImpl.prog_core_create_temp_file(
            VOption.some(bytesValue(tempDir.toString)),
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
            VOption.some(bytesValue("\u0000bad-dir")),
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

  test(
    "prog_core_create_temp_dir supports default and explicit dirs with rich argument validation"
  ) {
    val tempDir = Files.createTempDirectory("bosatsu-temp-dir")
    var explicitTempDir: Option[JPath] = None
    var defaultTempDir: Option[JPath] = None
    try {
      val explicitResult = expectRight(
        runProg(
          PredefImpl.prog_core_create_temp_dir(
            VOption.some(bytesValue(tempDir.toString)),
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
            VOption.some(bytesValue("\u0000bad-dir")),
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
