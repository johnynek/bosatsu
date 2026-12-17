package dev.bosatsu

import Value._
import scala.scalajs.js
import scala.scalajs.js.typedarray.Uint8Array

class PredefIoCoreNodeTest extends munit.FunSuite {

  private val createNewOpenMode: Value =
    SumValue(5, ProductValue.single(SumValue(0, UnitValue)))
  private val ioErrAlreadyExists = 2
  private val ioErrNameTooLong = 11
  private val ioErrInvalidArgument = 12
  private val ioErrUnsupported = 19

  private lazy val fs: js.Dynamic = js.Dynamic.global.require("fs")
  private lazy val pathMod: js.Dynamic = js.Dynamic.global.require("path")
  private lazy val os: js.Dynamic = js.Dynamic.global.require("os")

  // These tests keep a handle across several steps. A run would close it
  // when the step that opened it ended, so each step is evaluated unowned.
  private def runProg(prog: Value): Either[Value, Value] =
    UnownedEffect(prog)

  private def expectRight(result: Either[Value, Value]): Value =
    result match {
      case Right(v) => v
      case Left(err) =>
        fail(s"expected success, got error: $err")
    }

  private def expectLeft(result: Either[Value, Value]): Value =
    result match {
      case Left(err) => err
      case Right(v)  =>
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

  private def bytesValue(text: String): Value =
    PredefImpl.pathValue(Bytes.fromUTF8String(text))

  private def asPath(pathValue: Value): String =
    pathValue match {
      case ExternalValue(b: PredefImpl.BytesValue) =>
        b.data.decodeUtf8Slice(b.offset, b.len).fold(_ => fail("invalid test path"), identity)
      case other => fail(s"expected Path value, found: $other")
    }

  private def asTuple2(value: Value): (Value, Value) =
    value match {
      case p: ProductValue if p.values.length == 2 =>
        (p.get(0), p.get(1))
      case other =>
        fail(s"expected tuple2 value, found: $other")
    }

  private def mkTempDir(prefix: String): String =
    fs.mkdtempSync(
      pathMod.join(os.tmpdir().asInstanceOf[String], prefix)
    ).asInstanceOf[String]

  private def pathJoin(left: String, right: String): String =
    pathMod.join(left, right).asInstanceOf[String]

  private def pathDirName(path: String): String =
    pathMod.dirname(path).asInstanceOf[String]

  private def pathResolve(path: String): String =
    pathMod.resolve(path).asInstanceOf[String]

  private def exists(path: String): Boolean =
    fs.existsSync(path).asInstanceOf[Boolean]

  private def isDirectory(path: String): Boolean =
    fs
      .lstatSync(path)
      .asInstanceOf[js.Dynamic]
      .applyDynamic("isDirectory")()
      .asInstanceOf[Boolean]

  private def deleteTree(path: String): Unit = {
    if (exists(path)) {
      val _ = fs.rmSync(
        path,
        js.Dynamic.literal(recursive = true, force = true)
      )
      ()
    }
  }

  private def deleteFile(path: String): Unit = {
    if (exists(path)) {
      val _ = fs.rmSync(path)
      ()
    }
  }

  test("native paths are passed to Node as buffers, including invalid UTF-8") {
    if (js.Dynamic.global.process.platform.toString == "linux") {
      val dir = mkTempDir("bosatsu-path-")
      try {
        val prefix = Bytes.fromUTF8String(dir + "/x").copyToArray
        val raw =
          PredefImpl.pathValue(Bytes.unsafeFromArray(prefix :+ (-1).toByte))
        val unicode = PredefImpl.pathValue(Bytes.fromUTF8String(dir + "/x�"))
        List(raw, unicode).foreach { child =>
          val h = expectRight(
            runProg(
              PredefIoCorePlatform.prog_core_open_file(child, createNewOpenMode)
            )
          )
          val _ = expectRight(runProg(PredefIoCorePlatform.prog_core_close(h)))
        }
        val base = PredefImpl.pathValue(Bytes.fromUTF8String(dir))
        val found =
          expectRight(runProg(PredefIoCorePlatform.prog_core_list_dir(base)))
        assertEquals(found, VList(List(unicode, raw)))
        val _ = expectRight(
          runProg(PredefIoCorePlatform.prog_core_remove(raw, False))
        )
        assert(exists(dir + "/x�"))
        assertEquals(
          expectRight(runProg(PredefIoCorePlatform.prog_core_list_dir(base))),
          VList(List(unicode))
        )
      } finally deleteTree(dir)
    }
  }

  test(
    "prog_core_open_file CreateNew is atomic and returns context-rich errors"
  ) {
    val tempDir = mkTempDir("bosatsu-open-file-")
    try {
      val path = pathJoin(tempDir, "lock")
      val handle = expectRight(
        runProg(
          PredefIoCorePlatform.prog_core_open_file(
            bytesValue(path),
            createNewOpenMode
          )
        )
      )
      val _ = expectRight(runProg(PredefIoCorePlatform.prog_core_close(handle)))

      val alreadyExistsErr = expectLeft(
        runProg(
          PredefIoCorePlatform.prog_core_open_file(bytesValue(path), createNewOpenMode)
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
          PredefIoCorePlatform.prog_core_open_file(
            bytesValue(pathJoin(tempDir, "lock2")),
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
          PredefIoCorePlatform.prog_core_open_file(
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
        invalidPathContext.contains("open_file(") &&
          invalidPathContext.contains("mode=CreateNew"),
        invalidPathContext
      )

      val invalidPathTypeErr = expectLeft(
        runProg(PredefIoCorePlatform.prog_core_open_file(VInt(1), Str("not-a-mode")))
      )
      val (invalidPathTypeTag, invalidPathTypeContext) = ioErrorTagAndContext(
        invalidPathTypeErr
      )
      assertEquals(invalidPathTypeTag, ioErrInvalidArgument)
      assert(invalidPathTypeContext.nonEmpty, invalidPathTypeContext)
    } finally deleteTree(tempDir)
  }

  test("prog_core_create_temp_file supports default and explicit dirs with rich argument validation") {
    val tempDir = mkTempDir("bosatsu-temp-file-")
    var explicitTemp: Option[String] = None
    var defaultTemp: Option[String] = None

    try {
      val explicitResult = expectRight(
        runProg(
          PredefIoCorePlatform.prog_core_create_temp_file(
            VOption.some(bytesValue(tempDir)),
            Str("bo"),
            Str(".tmp")
          )
        )
      )
      val (explicitPathValue, explicitHandle) = asTuple2(explicitResult)
      val explicitPath = asPath(explicitPathValue)
      explicitTemp = Some(explicitPath)
      assert(exists(explicitPath), explicitPath)
      assertEquals(pathResolve(pathDirName(explicitPath)), pathResolve(tempDir))
      val _ = expectRight(runProg(PredefIoCorePlatform.prog_core_close(explicitHandle)))

      val defaultResult = expectRight(
        runProg(
          PredefIoCorePlatform.prog_core_create_temp_file(
            VOption.none,
            Str(""),
            Str(".tmp")
          )
        )
      )
      val (defaultPathValue, defaultHandle) = asTuple2(defaultResult)
      val defaultPath = asPath(defaultPathValue)
      defaultTemp = Some(defaultPath)
      assert(exists(defaultPath), defaultPath)
      val _ = expectRight(runProg(PredefIoCorePlatform.prog_core_close(defaultHandle)))

      val badDirOptionErr = expectLeft(
        runProg(
          PredefIoCorePlatform.prog_core_create_temp_file(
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
          PredefIoCorePlatform.prog_core_create_temp_file(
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
          PredefIoCorePlatform.prog_core_create_temp_file(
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
          PredefIoCorePlatform.prog_core_create_temp_file(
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
          PredefIoCorePlatform.prog_core_create_temp_file(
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
          PredefIoCorePlatform.prog_core_create_temp_file(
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
        badDirPathContext.contains("Files.createTempFile failed"),
        badDirPathContext
      )
    } finally {
      explicitTemp.foreach(deleteFile)
      defaultTemp.foreach(deleteFile)
      deleteTree(tempDir)
    }
  }

  test("prog_core_create_temp_dir supports default and explicit dirs with rich argument validation") {
    val tempDir = mkTempDir("bosatsu-temp-dir-")
    var explicitTempDir: Option[String] = None
    var defaultTempDir: Option[String] = None

    try {
      val explicitResult = expectRight(
        runProg(
          PredefIoCorePlatform.prog_core_create_temp_dir(
            VOption.some(bytesValue(tempDir)),
            Str("xy")
          )
        )
      )
      val explicitCreatedDir = asPath(explicitResult)
      explicitTempDir = Some(explicitCreatedDir)
      assert(isDirectory(explicitCreatedDir), explicitCreatedDir)
      assertEquals(pathResolve(pathDirName(explicitCreatedDir)), pathResolve(tempDir))

      val defaultResult = expectRight(
        runProg(
          PredefIoCorePlatform.prog_core_create_temp_dir(
            VOption.none,
            Str("")
          )
        )
      )
      val defaultCreatedDir = asPath(defaultResult)
      defaultTempDir = Some(defaultCreatedDir)
      assert(isDirectory(defaultCreatedDir), defaultCreatedDir)

      val badDirOptionErr = expectLeft(
        runProg(
          PredefIoCorePlatform.prog_core_create_temp_dir(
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
          PredefIoCorePlatform.prog_core_create_temp_dir(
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
          PredefIoCorePlatform.prog_core_create_temp_dir(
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
          PredefIoCorePlatform.prog_core_create_temp_dir(
            VOption.some(bytesValue("\u0000bad-dir")),
            Str("abc")
          )
        )
      )
      val (badDirPathTag, badDirPathContext) = ioErrorTagAndContext(
        badDirPathErr
      )
      assertEquals(badDirPathTag, ioErrInvalidArgument)
      assert(
        badDirPathContext.contains("Files.createTempDirectory failed"),
        badDirPathContext
      )
    } finally {
      explicitTempDir.foreach(deleteTree)
      defaultTempDir.foreach(deleteTree)
      deleteTree(tempDir)
    }
  }

  test("open_file rejects a final symlink and open_file_follow reads through it") {
    if (js.Dynamic.global.process.platform.toString != "win32") {
      val dir = mkTempDir("bosatsu-follow-")
      try {
        val _ = fs.writeFileSync(pathJoin(dir, "data.txt"), "hello")
        val _ = fs.symlinkSync("data.txt", pathJoin(dir, "data-link"))
        val link = bytesValue(pathJoin(dir, "data-link"))
        val read = SumValue(0, UnitValue)
        val _ = expectLeft(
          runProg(PredefIoCorePlatform.prog_core_open_file(link, read))
        )
        val reader = expectRight(
          runProg(PredefIoCorePlatform.prog_core_open_file_follow(link, read))
        )
        try
          assertEquals(
            runProg(PredefIoCorePlatform.prog_core_read_utf8(reader, VInt(16))),
            Right(VOption.some(Str("hello")))
          )
        finally {
          val _ = expectRight(
            runProg(PredefIoCorePlatform.prog_core_close(reader))
          )
        }
        val createNewErr = expectLeft(
          runProg(
            PredefIoCorePlatform.prog_core_open_file_follow(link, createNewOpenMode)
          )
        )
        assertEquals(ioErrorTagAndContext(createNewErr)._1, ioErrAlreadyExists)
        val _ = fs.symlinkSync("made.txt", pathJoin(dir, "made-link"))
        val appendOrCreate =
          SumValue(4, ProductValue.single(SumValue(0, UnitValue)))
        val appender = expectRight(
          runProg(
            PredefIoCorePlatform.prog_core_open_file_follow(
              bytesValue(pathJoin(dir, "made-link")),
              appendOrCreate
            )
          )
        )
        val _ = expectRight(
          runProg(PredefIoCorePlatform.prog_core_close(appender))
        )
        assert(
          exists(pathJoin(dir, "made.txt")),
          "AppendOrCreate creates a dangling link's target"
        )
      } finally deleteTree(dir)
    }
  }

  test("read_link refuses incomplete targets and hosts whose lookup follows links") {
    val original = fs.readlinkSync
    var calls = 0
    val read: js.Function2[Uint8Array, js.Object, Uint8Array] = (_, _) => {
      calls += 1
      new Uint8Array(4096)
    }
    val process = js.Dynamic.global.process
    val originalPlatform =
      js.Dynamic.global.Object.getOwnPropertyDescriptor(process, "platform")

    def readOn(platform: String): Int = {
      val _ = js.Dynamic.global.Object.defineProperty(
        process,
        "platform",
        js.Dynamic.literal(value = platform, configurable = true)
      )
      val result =
        runProg(PredefIoCorePlatform.prog_core_read_link(bytesValue("link")))
      ioErrorTagAndContext(expectLeft(result))._1
    }

    try {
      fs.updateDynamic("readlinkSync")(read)
      assertEquals(readOn("darwin"), ioErrUnsupported)
      assertEquals(calls, 0)
      assertEquals(readOn("linux"), ioErrNameTooLong)
      assertEquals(calls, 1)
    } finally {
      fs.updateDynamic("readlinkSync")(original)
      val _ =
        js.Dynamic.global.Object.defineProperty(process, "platform", originalPlatform)
    }
  }

  test("random_bytes reports Unsupported without Node crypto") {
    val draw = PredefImpl.prog_random_bytes(VInt(1))
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      assertEquals(ioErrorTagAndContext(expectLeft(runProg(draw)))._1, ioErrUnsupported)
      val zero = expectRight(runProg(PredefImpl.prog_random_bytes(VInt.Zero)))
      assertEquals(PredefImpl.size_Bytes(zero), VInt.Zero)
    }
  }

  test("browser runtime returns IOError.Unsupported instead of missing externals") {
    val result =
      PredefIoCorePlatform.withNodeRuntimeForTest(false) {
        runProg(
          PredefIoCorePlatform.prog_core_open_file(
            bytesValue("foo"),
            createNewOpenMode
          )
        )
      }

    val err = expectLeft(result)
    val (tag, context) = ioErrorTagAndContext(err)
    assertEquals(tag, ioErrUnsupported)
    assert(context.contains("requires Node.js runtime host"), context)
  }
}
