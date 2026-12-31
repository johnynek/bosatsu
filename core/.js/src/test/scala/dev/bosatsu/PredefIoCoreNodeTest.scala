package dev.bosatsu

import Value._
import EqCompare.given
import scala.scalajs.js
import scala.scalajs.js.JavaScriptException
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

  private def bytesValue(text: String): Value =
    PredefImpl.pathValue(Bytes.fromUTF8String(text))

  private def asPath(pathValue: Value): String =
    pathValue match {
      case ExternalValue(b: PredefImpl.BytesValue) =>
        b.data
          .decodeUtf8Slice(b.offset, b.len)
          .fold(_ => fail("invalid test path"), identity)
      case other => fail(s"expected Path value, found: ${other.show}")
    }

  private def asTuple2(value: Value): (Value, Value) =
    value match {
      case p: ProductValue if p.size == 2 =>
        (p.get(0), p.get(1))
      case other =>
        fail(s"expected tuple2 value, found: ${other.show}")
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

  private def deleteTree(path: String): Unit =
    if (exists(path)) {
      val _ = fs.rmSync(
        path,
        js.Dynamic.literal(recursive = true, force = true)
      )
      ()
    }

  private def deleteFile(path: String): Unit =
    if (exists(path)) {
      val _ = fs.rmSync(path)
      ()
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
        val realPrefix =
          Bytes.fromUTF8String(fs.realpathSync(dir).toString + "/x")
        assertEquals(
          expectRight(
            runProg(PredefIoCorePlatform.prog_core_canonicalize(raw))
          ),
          PredefImpl.pathValue(
            Bytes.unsafeFromArray(realPrefix.copyToArray :+ (-1).toByte)
          )
        )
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
    "set_mtime uses the open descriptor and preserves a pre-epoch access time"
  ) {
    val dir = mkTempDir("bosatsu-times-")
    try {
      val path = pathJoin(dir, "original")
      val moved = pathJoin(dir, "moved")
      val h = expectRight(
        runProg(
          PredefIoCorePlatform.prog_core_open_file(
            bytesValue(path),
            createNewOpenMode
          )
        )
      )
      try {
        val _ = fs.utimesSync(path, "-10", "10")
        val _ = fs.renameSync(path, moved)
        val set = PredefIoCorePlatform.prog_core_set_mtime(h, VInt(-1250000000))
        val _ = expectRight(runProg(set))
        val info =
          expectRight(runProg(PredefIoCorePlatform.prog_core_stat_handle(h)))
        assertEquals(info.asProduct.get(2), VInt(-1250000000): Value)
        val attrs = fs.statSync(moved, js.Dynamic.literal(bigint = true))
        assertEquals(attrs.atimeNs.toString, "-10000000000")
        val huge = VInt(BigInt(1) << 120)
        val err =
          expectLeft(runProg(PredefIoCorePlatform.prog_core_set_mtime(h, huge)))
        assertEquals(ioErrorTagAndContext(err)._1, ioErrInvalidArgument)
      } finally {
        val _ = expectRight(runProg(PredefIoCorePlatform.prog_core_close(h)))
      }
    } finally deleteTree(dir)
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
          PredefIoCorePlatform.prog_core_open_file(
            bytesValue(path),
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
        runProg(
          PredefIoCorePlatform.prog_core_open_file(VInt(1), Str("not-a-mode"))
        )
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
      val _ = expectRight(
        runProg(PredefIoCorePlatform.prog_core_close(explicitHandle))
      )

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
      val _ = expectRight(
        runProg(PredefIoCorePlatform.prog_core_close(defaultHandle))
      )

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

  test(
    "prog_core_create_temp_dir supports default and explicit dirs with rich argument validation"
  ) {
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
      assertEquals(
        pathResolve(pathDirName(explicitCreatedDir)),
        pathResolve(tempDir)
      )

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

  test(
    "open_file rejects a final symlink and open_file_follow reads through it"
  ) {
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
            PredefIoCorePlatform.prog_core_open_file_follow(
              link,
              createNewOpenMode
            )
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

  test(
    "read_link refuses incomplete targets and hosts whose lookup follows links"
  ) {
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
        js.Dynamic.global.Object
          .defineProperty(process, "platform", originalPlatform)
    }
  }

  test("random_bytes reports Unsupported without Node crypto") {
    val draw = PredefImpl.prog_random_bytes(VInt(1))
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      assertEquals(
        ioErrorTagAndContext(expectLeft(runProg(draw)))._1,
        ioErrUnsupported
      )
      val zero = expectRight(runProg(PredefImpl.prog_random_bytes(VInt.Zero)))
      assertEquals(
        PredefImpl.int64_to_Int(PredefImpl.length_Bytes(zero)),
        VInt.Zero
      )
    }
  }

  test("sleep also works when the browser cannot block with Atomics.wait") {
    val result = PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      ProgFibers.run(PredefImpl.prog_core_sleep(VInt(1000000)))
    }
    assertEquals(result, Right(UnitValue))
  }

  private lazy val process: js.Dynamic = js.Dynamic.global.process
  private val ioErrNotFound = 0

  private def homeDir(): Option[String] =
    expectRight(runProg(PredefIoCorePlatform.prog_core_home_dir)) match {
      case VOption(found) => found.map(asPath)
      case other          => fail(s"expected an Option, found: ${other.show}")
    }

  // Run with $HOME set to the value, or removed for None, then restore it.
  private def withHome[A](home: Option[String])(run: => A): A = {
    val env = process.env
    val saved = env.HOME
    try {
      home match {
        case Some(value) => env.updateDynamic("HOME")(value)
        case None        => val _ = js.special.delete(env, "HOME")
      }
      run
    } finally {
      if (js.isUndefined(saved)) { val _ = js.special.delete(env, "HOME") }
      else env.updateDynamic("HOME")(saved)
    }
  }

  test("working_dir is the directory of the process and follows chdir") {
    val start = process.cwd().asInstanceOf[String]
    assertEquals(
      asPath(expectRight(runProg(PredefIoCorePlatform.prog_core_working_dir))),
      start
    )

    val moved = mkTempDir("bosatsu_system_")
    // The temporary directory can be a symlink. The host names the target.
    val physical = fs.realpathSync(moved).asInstanceOf[String]
    try {
      val _ = process.chdir(moved)
      assertEquals(
        asPath(
          expectRight(runProg(PredefIoCorePlatform.prog_core_working_dir))
        ),
        physical
      )
      val _ = fs.rmdirSync(physical)
      assertEquals(
        ioErrorTagAndContext(
          expectLeft(runProg(PredefIoCorePlatform.prog_core_working_dir))
        )._1,
        ioErrNotFound
      )
    } finally {
      val _ = process.chdir(start)
    }
  }

  test("working_dir keeps the bytes of a name that is not UTF-8") {
    // Node cannot enter such a directory, so stand in for the host.
    val realpath = fs.realpathSync
    val original = realpath.native
    val raw = js.Array[Short](47, 120, 255, 47, 121)
    val native: js.Function2[js.Any, js.Any, Uint8Array] =
      (_, _) => new Uint8Array(raw)
    try {
      realpath.updateDynamic("native")(native)
      expectRight(runProg(PredefIoCorePlatform.prog_core_working_dir)) match {
        case ExternalValue(b: PredefImpl.BytesValue) =>
          assertEquals(
            (0 until b.len).map(i => b.data(b.offset + i) & 255).toList,
            List(47, 120, 255, 47, 121)
          )
        case other => fail(s"expected a Path value, found: ${other.show}")
      }
    } finally {
      realpath.updateDynamic("native")(original)
    }
  }

  test("home_dir is an absolute $HOME, or the account's directory") {
    if (process.platform.asInstanceOf[String] != "win32") {
      assertEquals(
        withHome(Some("/bosatsu/home"))(homeDir()),
        Some("/bosatsu/home")
      )
      assertEquals(withHome(Some("bosatsu/home"))(homeDir()), None)

      // An empty $HOME counts as unset.
      val account =
        try
          Some(os.userInfo().homedir.asInstanceOf[String])
            .filter(_.startsWith("/"))
        catch { case _: JavaScriptException => None }
      assertEquals(withHome(Some(""))(homeDir()), account)
      assertEquals(withHome(None)(homeDir()), account)
    }
  }

  test(
    "hostname, process_id, available_parallelism and native_platform ask Node"
  ) {
    assertEquals(
      expectRight(runProg(PredefIoCorePlatform.prog_core_hostname)),
      Str(os.hostname().asInstanceOf[String])
    )
    assertEquals(
      expectRight(runProg(PredefIoCorePlatform.prog_core_process_id)),
      VInt(process.pid.asInstanceOf[Int])
    )
    expectRight(
      runProg(PredefIoCorePlatform.prog_core_available_parallelism)
    ) match {
      case VInt(cpus) => assert(cpus.signum > 0, cpus.toString)
      case other      => fail(s"expected an Int, found: ${other.show}")
    }
    assertEquals(
      expectRight(runProg(PredefIoCorePlatform.prog_core_native_platform)),
      Tuple(
        Str(process.platform.asInstanceOf[String]),
        Str(process.arch.asInstanceOf[String])
      ): Value
    )
  }

  test(
    "available_parallelism counts CPUs on a Node without availableParallelism"
  ) {
    val original = os.availableParallelism
    try {
      os.updateDynamic("availableParallelism")(js.undefined)
      assertEquals(
        expectRight(
          runProg(PredefIoCorePlatform.prog_core_available_parallelism)
        ),
        VInt(os.cpus().length.asInstanceOf[Int].max(1))
      )
    } finally {
      os.updateDynamic("availableParallelism")(original)
    }
  }

  test("the infallible system effects have an answer outside Node") {
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      assertEquals(
        expectRight(runProg(PredefIoCorePlatform.prog_core_process_id)),
        VInt(0)
      )
      assertEquals(
        expectRight(
          runProg(PredefIoCorePlatform.prog_core_available_parallelism)
        ),
        VInt(1)
      )
      assertEquals(
        expectRight(runProg(PredefIoCorePlatform.prog_core_native_platform)),
        Tuple(Str("unknown"), Str("unknown")): Value
      )
    }
  }

  private lazy val tty: js.Dynamic = js.Dynamic.global.require("tty")
  private val ioErrBadFileDescriptor = 14

  // Run with tty.isatty answering from the function, then restore it.
  private def withIsatty[A](answer: Int => Boolean)(run: => A): A = {
    val original = tty.isatty
    val stub: js.Function1[Int, Boolean] = fd => answer(fd)
    try {
      tty.updateDynamic("isatty")(stub)
      run
    } finally tty.updateDynamic("isatty")(original)
  }

  // Run with the columns and rows Node keeps on a stream set to the
  // values, or removed for None, then restore them.
  private def withWindow[A](
      stream: js.Dynamic,
      columns: Option[Int],
      rows: Option[Int]
  )(run: => A): A = {
    val saved =
      List("columns", "rows").map(key => key -> stream.selectDynamic(key))
    def put(key: String, value: js.Any): Unit =
      if (js.isUndefined(value)) { val _ = js.special.delete(stream, key) }
      else stream.updateDynamic(key)(value)
    try {
      put("columns", columns.fold[js.Any](js.undefined)(n => n))
      put("rows", rows.fold[js.Any](js.undefined)(n => n))
      run
    } finally saved.foreach { case (key, value) => put(key, value) }
  }

  private def isTerminal(h: Value): Either[Value, Value] =
    runProg(PredefIoCorePlatform.prog_core_is_terminal(h))

  private def terminalSize(h: Value): Either[Value, Value] =
    runProg(PredefIoCorePlatform.prog_core_terminal_size(h))

  private def sizeValue(columns: Int, rows: Int): Value =
    VOption.some(Tuple(VInt(columns), VInt(rows)))

  private def errorTag(result: Either[Value, Value]): Int =
    ioErrorTagAndContext(expectLeft(result))._1

  private val standardHandles: List[(Value, Int)] = List(
    PredefIoCorePlatform.core_stdin -> 0,
    PredefIoCorePlatform.core_stdout -> 1,
    PredefIoCorePlatform.core_stderr -> 2
  )

  test("is_terminal asks Node about the descriptor of each standard handle") {
    standardHandles.foreach { case (h, fd) =>
      val expected: Value =
        if (tty.isatty(fd).asInstanceOf[Boolean]) True else False
      assertEquals(expectRight(isTerminal(h)), expected)
      // Only the handle's own descriptor is asked.
      withIsatty(_ == fd)(assertEquals(expectRight(isTerminal(h)), True: Value))
      withIsatty(_ != fd)(
        assertEquals(expectRight(isTerminal(h)), False: Value)
      )
    }
  }

  test(
    "terminal_size is the columns and rows Node keeps for stdout and stderr"
  ) {
    List(
      PredefIoCorePlatform.core_stdout -> process.stdout,
      PredefIoCorePlatform.core_stderr -> process.stderr
    ).foreach { case (h, stream) =>
      withIsatty(_ => true) {
        withWindow(stream, Some(132), Some(43)) {
          assertEquals(expectRight(terminalSize(h)), sizeValue(132, 43))
        }
        // A terminal that reports zero for either, or nothing, has no size.
        withWindow(stream, Some(0), Some(43)) {
          assertEquals(expectRight(terminalSize(h)), VOption.none)
        }
        withWindow(stream, Some(132), Some(0)) {
          assertEquals(expectRight(terminalSize(h)), VOption.none)
        }
        withWindow(stream, None, Some(43)) {
          assertEquals(expectRight(terminalSize(h)), VOption.none)
        }
        withWindow(stream, Some(132), None) {
          assertEquals(expectRight(terminalSize(h)), VOption.none)
        }
      }
      // What is not a terminal has no size, whatever the stream says.
      withIsatty(_ => false) {
        withWindow(stream, Some(132), Some(43)) {
          assertEquals(expectRight(terminalSize(h)), VOption.none)
        }
      }
    }
  }

  test("terminal_size cannot read the size of a terminal on stdin or a file") {
    withIsatty(_ => true) {
      assertEquals(
        errorTag(terminalSize(PredefIoCorePlatform.core_stdin)),
        ioErrUnsupported
      )
    }
    withIsatty(_ => false) {
      assertEquals(
        expectRight(terminalSize(PredefIoCorePlatform.core_stdin)),
        VOption.none
      )
    }

    val dir = mkTempDir("bosatsu_terminal_")
    try {
      val path = bytesValue(pathJoin(dir, "file.txt"))
      val h = expectRight(
        runProg(
          PredefIoCorePlatform.prog_core_open_file(path, createNewOpenMode)
        )
      )
      // A regular file is not a terminal.
      assertEquals(expectRight(isTerminal(h)), False: Value)
      assertEquals(expectRight(terminalSize(h)), VOption.none)
      // A file opened on a terminal device is one, with a size Node cannot
      // be asked for.
      withIsatty(_ => true) {
        assertEquals(expectRight(isTerminal(h)), True: Value)
        assertEquals(errorTag(terminalSize(h)), ioErrUnsupported)
      }

      val _ = expectRight(runProg(PredefIoCorePlatform.prog_core_close(h)))
      withIsatty(_ => fail("a closed handle has no descriptor to ask about")) {
        assertEquals(errorTag(isTerminal(h)), ioErrBadFileDescriptor)
        assertEquals(errorTag(terminalSize(h)), ioErrBadFileDescriptor)
      }
    } finally {
      val _ = fs.rmSync(dir, js.Dynamic.literal(recursive = true, force = true))
    }
  }

  test("a run that reads a string has no terminal on its standard handles") {
    withIsatty(_ => true) {
      withWindow(process.stdout, Some(132), Some(43)) {
        standardHandles.foreach { case (h, _) =>
          assertEquals(
            PredefImpl
              .runProg(PredefIoCorePlatform.prog_core_is_terminal(h), "")
              .result,
            Right(False)
          )
          assertEquals(
            PredefImpl
              .runProg(PredefIoCorePlatform.prog_core_terminal_size(h), "")
              .result,
            Right(VOption.none)
          )
        }
      }
      // A run on the streams of the process asks about them.
      assertEquals(
        PredefImpl
          .runProgMainWithSystemStdin(
            PredefIoCorePlatform.prog_core_is_terminal(
              PredefIoCorePlatform.core_stdout
            ),
            Nil
          )
          .result,
        Right(True)
      )
    }
  }

  test("is_terminal and terminal_size are Unsupported outside Node") {
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      assertEquals(
        errorTag(isTerminal(PredefIoCorePlatform.core_stdout)),
        ioErrUnsupported
      )
      assertEquals(
        errorTag(terminalSize(PredefIoCorePlatform.core_stdout)),
        ioErrUnsupported
      )
    }
  }

  test("is_terminal rejects a value that is not a handle") {
    assertEquals(errorTag(isTerminal(UnitValue)), ioErrInvalidArgument)
    assertEquals(errorTag(terminalSize(UnitValue)), ioErrInvalidArgument)
  }

  test("browser text handles validate direction and read size even at EOF") {
    PredefIoCorePlatform.withNodeRuntimeForTest(false) {
      val io = PredefIoCorePlatform
      def read(handle: Value, count: Int): Either[Value, Value] =
        runProg(io.prog_core_read_utf8(handle, VInt(count)))

      assertEquals(expectRight(read(io.core_stdin, 1)), VOption.none)
      assertEquals(errorTag(read(io.core_stdin, 0)), ioErrInvalidArgument)
      assertEquals(errorTag(read(io.core_stdout, 1)), ioErrBadFileDescriptor)
      assertEquals(errorTag(read(io.core_stderr, 1)), ioErrBadFileDescriptor)
      assertEquals(
        errorTag(runProg(io.prog_core_write_utf8(io.core_stdin, Str("x")))),
        ioErrBadFileDescriptor
      )
      // There is no host stream to fall back to outside a captured run.
      assertEquals(
        errorTag(runProg(io.prog_core_write_utf8(io.core_stdout, Str("x")))),
        ioErrUnsupported
      )
    }
  }

  test(
    "browser runtime returns IOError.Unsupported instead of missing externals"
  ) {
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
