package dev.bosatsu

import dev.bosatsu.ReservedPackage.{
  IoPath,
  IoHandle,
  IoTime,
  IoProcess,
  IoSystem,
  IoFile,
  IoTerminal
}
import java.math.BigInteger
import scala.annotation.unused
import scala.scalajs.js
import scala.scalajs.js.JavaScriptException
import scala.scalajs.js.annotation.{JSGlobal, JSName}
import scala.scalajs.js.typedarray.{ArrayBuffer, Uint8Array}
import scala.util.Try

private[bosatsu] object PredefIoCorePlatform {
  import Value._

  private val ProgTagEffect = 5

  private val IOErrorTagNotFound = 0
  private val IOErrorTagPermissionDenied = 1
  private val IOErrorTagAlreadyExists = 2
  private val IOErrorTagNotDirectory = 3
  private val IOErrorTagIsDirectory = 4
  private val IOErrorTagNotEmpty = 5
  private val IOErrorTagTooManyOpenFiles = 6
  private val IOErrorTagReadOnlyFileSystem = 7
  private val IOErrorTagCrossDeviceLink = 8
  private val IOErrorTagNoSpace = 9
  private val IOErrorTagQuotaExceeded = 10
  private val IOErrorTagNameTooLong = 11
  private val IOErrorTagInvalidArgument = 12
  private val IOErrorTagInvalidUtf8 = 13
  private val IOErrorTagBadFileDescriptor = 14
  private val IOErrorTagInterrupted = 15
  private val IOErrorTagWouldBlock = 16
  private val IOErrorTagTimedOut = 17
  private val IOErrorTagBrokenPipe = 18
  private val IOErrorTagUnsupported = 19
  private val IOErrorTagOther = 20

  private val PosixModeMask = 4095

  private var nodeRuntimeOverride: Option[Boolean] = None

  sealed private trait NodeHandle derives CanEqual
  private case object HandleStdin extends NodeHandle
  private case object HandleStdout extends NodeHandle
  private case object HandleStderr extends NodeHandle
  final private case class NodeFileHandle(
      fd: Int,
      readable: Boolean,
      writable: Boolean,
      append: Boolean
  ) extends NodeHandle {
    var closed: Boolean = false
    // Its entry in the registry of the run that opened it.
    var owner: ProgFibers.Ownership = ProgFibers.unowned
    // Use positioned IO after an explicit seek. Ordinary sequential IO
    // keeps the host cursor, including on non-seekable files.
    var position: js.UndefOr[Double] = js.undefined
    def advance(n: Int): Unit = position.foreach(p => position = p + n)
  }

  // This module also runs in browsers. Keep require lazy, behind
  // isNodeRuntime, and describe each Node boundary with its concrete types.
  @js.native
  private trait OpenFlags extends js.Object {
    val O_RDONLY: Int = js.native
    val O_WRONLY: Int = js.native
    val O_RDWR: Int = js.native
    val O_CREAT: Int = js.native
    val O_EXCL: Int = js.native
    val O_APPEND: Int = js.native
    val O_DIRECTORY: js.UndefOr[Int] = js.native
    val O_NOFOLLOW: js.UndefOr[Int] = js.native
  }

  @js.native
  private trait FileStats extends js.Object {
    def isSymbolicLink(): Boolean = js.native
    def isFile(): Boolean = js.native
    def isDirectory(): Boolean = js.native
    val dev: js.BigInt = js.native
    val ino: js.BigInt = js.native
    val mode: js.BigInt = js.native
    val atimeNs: js.BigInt = js.native
    val mtimeNs: js.BigInt = js.native
    val size: js.BigInt = js.native
  }

  @js.native
  private trait RealPath extends js.Object {
    // realpath(3), without the cache of process.cwd().
    def native(path: Uint8Array, options: js.Object): Uint8Array = js.native
  }

  @js.native
  private trait FileSystem extends js.Object {
    val constants: OpenFlags = js.native
    val realpathSync: RealPath = js.native
    def openSync(path: Uint8Array, flags: Int, bits: Int): Int = js.native
    def openSync(path: Uint8Array, flags: String, bits: Int): Int = js.native
    def openSync(path: Uint8Array, flags: Int): Int = js.native
    def closeSync(fd: Int): Unit = js.native
    def readSync(
        fd: Int,
        buffer: Uint8Array,
        start: Int,
        length: Int,
        pos: js.UndefOr[Double]
    ): Int = js.native
    def writeSync(
        fd: Int,
        buffer: Uint8Array,
        start: Int,
        length: Int,
        pos: js.UndefOr[Double]
    ): Int = js.native
    def readdirSync(dir: Uint8Array, options: js.Object): js.Array[Uint8Array] =
      js.native
    def mkdtempSync(prefix: Uint8Array, options: js.Object): Uint8Array =
      js.native
    def lstatSync(path: Uint8Array, options: js.Object): FileStats = js.native
    def statSync(path: Uint8Array, options: js.Object): FileStats = js.native
    def symlinkSync(target: Uint8Array, link: Uint8Array): Unit = js.native
    def linkSync(existing: Uint8Array, link: Uint8Array): Unit = js.native
    def readlinkSync(link: Uint8Array, options: js.Object): Uint8Array =
      js.native
    def fstatSync(fd: Int, options: js.Object): FileStats = js.native
    def fchmodSync(fd: Int, mode: Int): Unit = js.native
    def futimesSync(fd: Int, atime: String, mtime: String): Unit = js.native
    def ftruncateSync(fd: Int, size: Double): Unit = js.native
    def fsyncSync(fd: Int): Unit = js.native
    def mkdirSync(path: Uint8Array, mode: Int): Unit = js.native
    def rmdirSync(path: Uint8Array): Unit = js.native
    def unlinkSync(path: Uint8Array): Unit = js.native
    def renameSync(from: Uint8Array, to: Uint8Array): Unit = js.native
  }

  @js.native
  @JSGlobal("Buffer")
  private object NodeBuffer extends js.Object {
    def from(text: String): Uint8Array = js.native
    def from(buffer: ArrayBuffer, offset: Int, length: Int): Uint8Array =
      js.native
    def concat(chunks: js.Array[Uint8Array]): Uint8Array = js.native
    def alloc(length: Int): Uint8Array = js.native
  }

  @js.native
  private trait UserInfo extends js.Object {
    val homedir: String = js.native
  }

  @js.native
  private trait NodeOs extends js.Object {
    def tmpdir(): String = js.native
    def homedir(): String = js.native
    def userInfo(): UserInfo = js.native
    def hostname(): String = js.native
    def cpus(): js.Array[js.Object] = js.native
    // Added in Node 18.14.
    val availableParallelism: js.UndefOr[js.Function0[Int]] = js.native
  }

  @js.native
  private trait NodeTty extends js.Object {
    // False for a descriptor that is not open, and for one that is not a
    // number: it does not throw.
    def isatty(fd: Int): Boolean = js.native
  }

  @js.native
  private trait NodePath extends js.Object {
    def isAbsolute(path: String): Boolean = js.native
  }

  @js.native
  private trait BufferConstants extends js.Object {
    val MAX_STRING_LENGTH: Int = js.native
  }

  @js.native
  private trait BufferModule extends js.Object {
    val constants: BufferConstants = js.native
  }

  @js.native
  private trait RandomBytes extends js.Object {
    @JSName("toString") def hex(encoding: "hex"): String = js.native
  }

  @js.native
  private trait Crypto extends js.Object {
    def randomBytes(count: Int): Uint8Array & RandomBytes = js.native
  }

  @js.native @JSGlobal("require")
  private def requireFs(module: "fs"): FileSystem = js.native
  @js.native @JSGlobal("require")
  private def requireOs(module: "os"): NodeOs = js.native
  @js.native @JSGlobal("require")
  private def requireCrypto(module: "crypto"): Crypto = js.native
  @js.native @JSGlobal("require")
  private def requirePath(module: "path"): NodePath = js.native
  @js.native @JSGlobal("require")
  private def requireTty(module: "tty"): NodeTty = js.native
  @js.native @JSGlobal("require")
  private def requireBuffer(module: "buffer"): BufferModule = js.native
  @js.native @JSGlobal("Reflect.get")
  private def fieldOf(value: Any, key: String): Any = js.native

  private lazy val nodeFs = requireFs("fs")
  private lazy val nodeOs = requireOs("os")
  private lazy val nodeCrypto = requireCrypto("crypto")
  private lazy val nodePath = requirePath("path")
  private lazy val nodeTty = requireTty("tty")
  private lazy val nodeStringLimit =
    requireBuffer("buffer").constants.MAX_STRING_LENGTH
  private lazy val nodeProcess: js.Dynamic = js.Dynamic.global.process
  private val exactStats = js.Dynamic.literal(bigint = true)

  def maxStringLength: Int =
    if (isNodeRuntime) nodeStringLimit else Int.MaxValue

  def randomBytes(count: Int): Option[Bytes] =
    if (!isNodeRuntime) None
    else {
      // Node can be built without crypto. Only the host call is fallible.
      val result =
        try Some(nodeCrypto.randomBytes(count))
        catch { case JavaScriptException(_) => None }
      result.map(JsBytes.fromUint8Array)
    }

  private def isNodeRuntime: Boolean =
    nodeRuntimeOverride.getOrElse {
      js.typeOf(js.Dynamic.global.process) != "undefined" &&
      js.typeOf(js.Dynamic.global.process.versions) != "undefined" &&
      js.typeOf(js.Dynamic.global.process.versions.node) != "undefined"
    }

  private def browserUnsupportedContext(op: String): String =
    s"$op requires Node.js runtime host (filesystem/process APIs are unavailable in this Scala.js runtime)"

  private def optionValue(v: Option[Value]): Value =
    v match {
      case Some(value) => VOption.some(value)
      case None        => VOption.none
    }

  private def runtimeAppendStdout(text: String): Boolean =
    PredefImpl.runtimeAppendStdout(text)

  private def runtimeAppendStderr(text: String): Boolean =
    PredefImpl.runtimeAppendStderr(text)

  private def ioerror_known(tag: Int, context: String): Value =
    SumValue(tag, ProductValue.single(Str(PredefImpl.hostText(context))))

  private def ioerror_invalid_argument(context: String): Value =
    ioerror_known(IOErrorTagInvalidArgument, context)

  private def ioerror_invalid_utf8(context: String): Value =
    ioerror_known(IOErrorTagInvalidUtf8, context)

  private def ioerror_other(
      context: String,
      code: Int,
      message: String
  ): Value =
    SumValue(
      IOErrorTagOther,
      ProductValue.fromList(
        Str(PredefImpl.hostText(context)) :: VInt(code) :: Str(
          PredefImpl.hostText(message)
        ) :: Nil
      )
    )

  private def jsField(value: Any, field: String): Option[Any] =
    if (js.typeOf(value) != "object" || Option(value).isEmpty) None
    else {
      val raw = fieldOf(value, field)
      if (js.isUndefined(raw)) None else Option(raw)
    }

  private def intFromAny(value: Any): Option[Int] =
    value match {
      case i: Int                                 => Some(i)
      case d: Double if !d.isNaN && !d.isInfinity =>
        if (d.isValidInt) Some(d.toInt)
        else None
      case s: String => Try(s.toInt).toOption
      case _         => None
    }

  private def ioerror_from_js(context: String, err: Any): Value = {
    val code = jsField(err, "code").map(_.toString)
    val errno = jsField(err, "errno").flatMap(intFromAny).getOrElse(0)
    val message =
      jsField(err, "message").map(_.toString).getOrElse(String.valueOf(err))

    code match {
      case Some("ENOENT") => ioerror_known(IOErrorTagNotFound, context)
      case Some("EACCES") | Some("EPERM") =>
        ioerror_known(IOErrorTagPermissionDenied, context)
      case Some("EEXIST")    => ioerror_known(IOErrorTagAlreadyExists, context)
      case Some("ENOTDIR")   => ioerror_known(IOErrorTagNotDirectory, context)
      case Some("EISDIR")    => ioerror_known(IOErrorTagIsDirectory, context)
      case Some("ENOTEMPTY") => ioerror_known(IOErrorTagNotEmpty, context)
      case Some("EMFILE") | Some("ENFILE") =>
        ioerror_known(IOErrorTagTooManyOpenFiles, context)
      case Some("EROFS") => ioerror_known(IOErrorTagReadOnlyFileSystem, context)
      case Some("EXDEV") => ioerror_known(IOErrorTagCrossDeviceLink, context)
      case Some("ENOSPC") => ioerror_known(IOErrorTagNoSpace, context)
      case Some("EDQUOT") => ioerror_known(IOErrorTagQuotaExceeded, context)
      case Some("ENAMETOOLONG") => ioerror_known(IOErrorTagNameTooLong, context)
      case Some("EINVAL")       => ioerror_invalid_argument(context)
      case Some("EBADF") => ioerror_known(IOErrorTagBadFileDescriptor, context)
      case Some("EINTR") => ioerror_known(IOErrorTagInterrupted, context)
      case Some("EAGAIN") | Some("EWOULDBLOCK") =>
        ioerror_known(IOErrorTagWouldBlock, context)
      case Some("ETIMEDOUT") => ioerror_known(IOErrorTagTimedOut, context)
      case Some("EPIPE")     => ioerror_known(IOErrorTagBrokenPipe, context)
      case Some("ENOSYS") | Some("ENOTSUP") | Some("EOPNOTSUPP") =>
        ioerror_known(IOErrorTagUnsupported, context)
      case Some("ERR_INVALID_ARG_TYPE") | Some("ERR_INVALID_ARG_VALUE") |
          Some("ERR_OUT_OF_RANGE") =>
        ioerror_invalid_argument(context)
      case Some(codeStr) =>
        ioerror_other(context, errno, s"$codeStr: $message")
      case None =>
        ioerror_other(context, errno, message)
    }
  }

  private def ioerror_from_throwable(context: String, t: Throwable): Value =
    t match {
      case JavaScriptException(value) =>
        ioerror_from_js(context, value)
      case _: IllegalArgumentException =>
        ioerror_invalid_argument(context)
      case other =>
        ioerror_other(
          context,
          0,
          Option(other.getMessage).getOrElse(other.getClass.getSimpleName)
        )
    }

  private def prog_effect(arg: Value, fn: Value => Value): Value =
    SumValue(
      ProgTagEffect,
      ProductValue.fromList(
        arg :: FnValue.fn1(fn) :: Nil
      )
    )

  private def prog_effect2(
      a: Value,
      b: Value,
      fn: (Value, Value) => Value
  ): Value =
    prog_effect(
      Value.Tuple(a, b),
      {
        case p: ProductValue if p.size == 2 =>
          fn(p.get(0), p.get(1))
        case other =>
          sys.error(s"invalid effect2 payload: ${other.show}")
      }
    )

  private def prog_effect3(
      a: Value,
      b: Value,
      c: Value,
      fn: (Value, Value, Value) => Value
  ): Value =
    prog_effect(
      Value.Tuple(a, b, c),
      {
        case p: ProductValue if p.size == 3 =>
          fn(p.get(0), p.get(1), p.get(2))
        case other =>
          sys.error(s"invalid effect3 payload: ${other.show}")
      }
    )

  private def unsupportedProg(op: String): Value =
    PredefImpl.prog_raise_error(
      ioerror_known(IOErrorTagUnsupported, browserUnsupportedContext(op))
    )

  // Never pass the diagnostic rendering to fs. path.join accepts strings
  // only and also normalizes "..", which may cross a symlink.
  final private class PathBuffer(val raw: Uint8Array) {
    override def toString: String = raw.toString
    def length: Int = raw.length
    def bytes: Bytes = bytesFromBuffer(raw, length).data
    // Trailing slashes otherwise cause a final symlink to be followed.
    def entry: Uint8Array = {
      var end = length
      while (end > 0 && raw(end - 1).toInt == 47)
        end -= 1
      if (end == 0 || end == length) raw else raw.subarray(0, end)
    }

    def child(name: Uint8Array): PathBuffer = {
      val sep =
        if (length > 0 && raw(length - 1).toInt == 47) ""
        else "/"
      new PathBuffer(
        NodeBuffer.concat(js.Array(raw, NodeBuffer.from(sep), name))
      )
    }
  }

  private def defaultTempDir: PathBuffer = {
    val dir = nodeOs.tmpdir()
    val normalized = if (isNodeWindows) dir.replace('\\', '/') else dir
    new PathBuffer(NodeBuffer.from(normalized))
  }

  private def asPathBuffer(path: Value): Either[Value, PathBuffer] =
    path match {
      case ExternalValue(b: PredefImpl.BytesValue) if b.len > 0 =>
        Right(new PathBuffer(bufferFromBytes(b)))
      case _ => Left(ioerror_invalid_argument("invalid Path value"))
    }

  private def asOptionPathBuffer(
      value: Value,
      context: String
  ): Either[Value, Option[PathBuffer]] =
    value match {
      case VOption(None)            => Right(None)
      case VOption(Some(pathValue)) =>
        asPathBuffer(pathValue)
          .map(Some(_))
          .left
          .map(_ => ioerror_invalid_argument(context))
      case _ => Left(ioerror_invalid_argument(context))
    }

  private def asString(value: Value, context: String): Either[Value, String] =
    value match {
      case Str(s) => Right(s)
      case _      => Left(ioerror_invalid_argument(context))
    }

  private def asOpenModeTag(v: Value, context: String): Either[Value, Int] =
    v match {
      case s: SumValue if s.variant >= 0 && s.variant <= 5 => Right(s.variant)
      case _ => Left(ioerror_invalid_argument(context))
    }

  private def asHandleValue(v: Value): Either[Value, NodeHandle] =
    v match {
      case ExternalValue(h: NodeHandle) => Right(h)
      case _ => Left(ioerror_invalid_argument("expected Handle"))
    }

  private def asBool(v: Value): Either[Value, Boolean] =
    v match {
      case VBool(b) => Right(b)
      case _        =>
        Left(ioerror_invalid_argument("expected Bool"))
    }

  private def asInt(value: Value, context: String): Either[Value, BigInteger] =
    value match {
      case VInt(i) => Right(i)
      case _       => Left(ioerror_invalid_argument(context))
    }

  private def asPosixModeBits(
      value: Value,
      context: String
  ): Either[Value, Int] =
    asInt(value, context).flatMap { bi =>
      if (
        bi.signum < 0 || bi.compareTo(
          BigInteger.valueOf(PosixModeMask.toLong)
        ) > 0
      )
        Left(ioerror_invalid_argument(context))
      else Right(bi.intValue)
    }

  private def asPositiveIntBounded(
      value: Value,
      context: String
  ): Either[Value, Int] =
    asInt(value, context).flatMap { bi =>
      if (bi.signum <= 0) Left(ioerror_invalid_argument(context))
      else Right(bi.min(PredefImpl.maxReadChunk).intValue)
    }

  private def asOptionInt(
      value: Value,
      context: String
  ): Either[Value, Option[BigInteger]] =
    value match {
      case VOption(None)          => Right(None)
      case VOption(Some(VInt(i))) => Right(Some(i))
      case _                      => Left(ioerror_invalid_argument(context))
    }

  private def isNodeWindows: Boolean =
    isNodeRuntime && (nodeProcess.platform.toString == "win32")

  private def bytesValue(bytes: PredefImpl.BytesValue): Value =
    if (bytes.len == 0) PredefImpl.emptyBytes
    else ExternalValue(bytes)

  // Buffer.from(arrayBuffer, byteOffset, length) shares the fresh copy's
  // memory, so the only copy is the one JsBytes makes.
  private def bufferFromBytes(bytes: PredefImpl.BytesValue): Uint8Array = {
    val view = JsBytes.toUint8Array(bytes.data, bytes.offset, bytes.len)
    NodeBuffer.from(view.buffer, view.byteOffset, view.length)
  }

  private def bytesFromBuffer(
      buffer: Uint8Array,
      length: Int
  ): PredefImpl.BytesValue = {
    val bytes = JsBytes.fromUint8Array(
      buffer.subarray(0, length)
    )
    PredefImpl.BytesValue(bytes, 0, bytes.length)
  }

  private def openModeName(modeTag: Int): String =
    modeTag match {
      case 0 => "Read"
      case 1 => "WriteExisting"
      case 2 => "ReadWriteExisting"
      case 3 => "AppendExisting"
      case 4 => "AppendOrCreate"
      case 5 => "CreateNew"
      case _ => s"Unknown($modeTag)"
    }

  private def openModePreview(modeValue: Value): String =
    modeValue match {
      case s: SumValue if s.variant >= 0 && s.variant <= 5 =>
        openModeName(s.variant)
      case s: SumValue =>
        s"Unknown(${s.variant})"
      case _ =>
        "<invalid OpenMode>"
    }

  private def stringPreview(value: Value): String =
    value match {
      case Str(s) => s
      case _      => "<invalid String>"
    }

  private def optionalPathPreview(value: Value): String =
    value match {
      case VOption(None) =>
        "<default-temp-dir>"
      case VOption(Some(pathValue)) =>
        asPathBuffer(pathValue).toOption
          .map(_.toString)
          .getOrElse("<invalid Path>")
      case _ =>
        "<invalid Path option>"
    }

  private def resolvedTempDirPreview(dirOpt: Option[PathBuffer]): String =
    dirOpt.getOrElse(defaultTempDir).toString

  private def normalizeTempPrefix(prefix: String): String = {
    val base = if (prefix.isEmpty) "tmp" else prefix
    if (base.length >= 3) base
    else base + ("_" * (3 - base.length))
  }

  private def isValidTempNamePart(part: String): Boolean =
    !part.exists(ch => ch == '/' || ch == '\\' || Character.isISOControl(ch))

  private def fileKindValue(kindTag: Int): Value =
    SumValue(kindTag, UnitValue)

  private def instantValueFromNanos(nanos: BigInteger): Value =
    // Struct-1 values are represented as identity in the evaluator.
    VInt(nanos)

  private def durationValueFromNanos(nanos: BigInteger): Value =
    // Struct-1 values are represented as identity in the evaluator.
    VInt(nanos)

  private def readNodeBytes(
      handle: NodeHandle,
      maxBytes: Int
  ): Either[Value, Option[PredefImpl.BytesValue]] =
    handle match {
      case HandleStdin =>
        try {
          // Scala.js has no System.in by default. Honor an injected stream
          // when present, otherwise read the Node process's descriptor.
          PredefImpl.runtimeStdin match {
            case Some(stream) =>
              val buffer = new Array[Byte](maxBytes)
              val count = stream.read(buffer, 0, maxBytes)
              if (count <= 0) Right(None)
              else
                Right(
                  Some(
                    PredefImpl
                      .BytesValue(Bytes.unsafeFromArray(buffer), 0, count)
                  )
                )
            case None =>
              val buffer = NodeBuffer.alloc(maxBytes)
              val count = nodeFs.readSync(0, buffer, 0, maxBytes, js.undefined)
              if (count <= 0) Right(None)
              else Right(Some(bytesFromBuffer(buffer, count)))
          }
        } catch {
          case t: Throwable =>
            Left(ioerror_from_throwable("reading bytes from stdin", t))
        }
      case HandleStdout | HandleStderr =>
        Left(
          ioerror_known(
            IOErrorTagBadFileDescriptor,
            "reading from write-only handle"
          )
        )
      case fileHandle: NodeFileHandle =>
        if (fileHandle.closed)
          Left(
            ioerror_known(IOErrorTagBadFileDescriptor, "reading closed handle")
          )
        else if (!fileHandle.readable)
          Left(
            ioerror_known(
              IOErrorTagBadFileDescriptor,
              "reading from write-only handle"
            )
          )
        else {
          try {
            val buffer = NodeBuffer.alloc(maxBytes)
            val count =
              nodeFs
                .readSync(
                  fileHandle.fd,
                  buffer,
                  0,
                  maxBytes,
                  fileHandle.position
                )
            fileHandle.advance(count)
            if (count <= 0) Right(None)
            else Right(Some(bytesFromBuffer(buffer, count)))
          } catch {
            case t: Throwable =>
              Left(ioerror_from_throwable("reading bytes from handle", t))
          }
        }
    }

  private def writeNodeBuffer(
      handle: NodeHandle,
      buffer: Uint8Array,
      context: String
  ): Either[Value, Unit] =
    handle match {
      case HandleStdout =>
        val asText = buffer.toString
        if (runtimeAppendStdout(asText)) Right(())
        else {
          try {
            val _ = nodeProcess.stdout.write(buffer)
            Right(())
          } catch {
            case t: Throwable =>
              Left(ioerror_from_throwable("writing to stdout", t))
          }
        }
      case HandleStderr =>
        val asText = buffer.toString
        if (runtimeAppendStderr(asText)) Right(())
        else {
          try {
            val _ = nodeProcess.stderr.write(buffer)
            Right(())
          } catch {
            case t: Throwable =>
              Left(ioerror_from_throwable("writing to stderr", t))
          }
        }
      case HandleStdin =>
        Left(
          ioerror_known(
            IOErrorTagBadFileDescriptor,
            "writing to read-only handle"
          )
        )
      case fileHandle: NodeFileHandle =>
        if (fileHandle.closed)
          Left(
            ioerror_known(IOErrorTagBadFileDescriptor, "writing closed handle")
          )
        else if (!fileHandle.writable)
          Left(
            ioerror_known(
              IOErrorTagBadFileDescriptor,
              "writing to read-only handle"
            )
          )
        else {
          val total = buffer.length
          try {
            var written = 0
            while (written < total) {
              val count =
                nodeFs
                  .writeSync(
                    fileHandle.fd,
                    buffer,
                    written,
                    total - written,
                    fileHandle.position
                  )
              if (count <= 0) {
                return Left(ioerror_known(IOErrorTagBrokenPipe, context))
              }
              fileHandle.advance(count)
              written = written + count
            }
            Right(())
          } catch {
            case t: Throwable =>
              Left(ioerror_from_throwable(context, t))
          }
        }
    }

  private def core_read_bytes_impl(
      handleValue: Value,
      maxBytesValue: Value
  ): Either[Value, Option[PredefImpl.BytesValue]] =
    for {
      handle <- asHandleValue(handleValue)
      maxBytes <- asPositiveIntBounded(
        maxBytesValue,
        "read_bytes max_bytes must be > 0"
      )
      result <- readNodeBytes(handle, maxBytes)
    } yield result

  private def core_write_bytes_impl(
      handleValue: Value,
      bytesValue0: Value
  ): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      bytes <- bytesValue0 match {
        case ExternalValue(data: PredefImpl.BytesValue) => Right(data)
        case _                                          =>
          Left(ioerror_invalid_argument("expected Bytes for write_bytes"))
      }
      _ <- writeNodeBuffer(
        handle,
        bufferFromBytes(bytes),
        "writing bytes to handle"
      )
    } yield ()

  // Start with at most one byte per requested scalar. If the chunk ends
  // inside a scalar, consume just the remaining continuation bytes. No
  // read-ahead state can go stale across seek, byte reads or a write.
  private def readNodeUtf8(
      handle: NodeHandle,
      limit: Int
  ): Either[Value, Option[String]] =
    readNodeBytes(handle, limit.min(8192)).flatMap {
      case None        => Right(None)
      case Some(chunk) =>
        val invalid = ioerror_invalid_utf8("reading utf8 from handle")
        val bytes = chunk.data.unsafeReadOnlyView
        val end = chunk.offset + chunk.len
        var last = end - 1
        while (
          last > chunk.offset && end - last < 4 && (bytes(last) & 0xc0) == 0x80
        )
          last -= 1
        val width = (bytes(last) & 0xff) match {
          case lead if lead >= 0xf0 && lead <= 0xf4 => 4
          case lead if lead >= 0xe0 && lead <= 0xef => 3
          case lead if lead >= 0xc2 && lead <= 0xdf => 2
          case _                                    => 1
        }
        val missing = width - (end - last)
        if (missing <= 0)
          chunk.data
            .decodeUtf8Slice(chunk.offset, chunk.len)
            .left
            .map(_ => invalid)
            .map(Some(_))
        else {
          val full = new Array[Byte](chunk.len + missing)
          System.arraycopy(bytes, chunk.offset, full, 0, chunk.len)
          @scala.annotation.tailrec
          def finish(offset: Int): Either[Value, Option[String]] =
            if (offset == full.length)
              Bytes
                .unsafeFromArray(full)
                .decodeUtf8
                .left
                .map(_ => invalid)
                .map(Some(_))
            else
              readNodeBytes(handle, 1) match {
                case Left(err)         => Left(err)
                case Right(None)       => Left(invalid)
                case Right(Some(next)) =>
                  val b = next.data.unsafeReadOnlyView(next.offset)
                  if ((b & 0xc0) != 0x80) Left(invalid)
                  else {
                    full(offset) = b
                    finish(offset + 1)
                  }
              }
          finish(chunk.len)
        }
    }

  private def core_read_utf8_impl(
      handleValue: Value,
      maxCharsValue: Value
  ): Either[Value, Option[String]] =
    for {
      handle <- asHandleValue(handleValue)
      limit <- asPositiveIntBounded(
        maxCharsValue,
        "read_utf8 max_chars must be > 0"
      )
      out <-
        if (isNodeRuntime) readNodeUtf8(handle, limit)
        else
          handle match {
            case HandleStdin                 => Right(None)
            case HandleStdout | HandleStderr =>
              Left(
                ioerror_known(
                  IOErrorTagBadFileDescriptor,
                  "reading from write-only handle"
                )
              )
            case _: NodeFileHandle => unsupported("read_utf8")
          }
    } yield out

  private def core_write_utf8_impl(
      handleValue: Value,
      textValue: Value
  ): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      text <- asString(textValue, "expected String for write_utf8")
      // A browser has no Node Buffer. Append the string when the effect
      // runs, while the evaluator has the program's output buffers installed.
      _ <-
        if (isNodeRuntime)
          writeNodeBuffer(
            handle,
            NodeBuffer.from(text),
            "writing utf8 to handle"
          )
        else
          handle match {
            case HandleStdout if runtimeAppendStdout(text) => Right(())
            case HandleStderr if runtimeAppendStderr(text) => Right(())
            case HandleStdin                               =>
              Left(
                ioerror_known(
                  IOErrorTagBadFileDescriptor,
                  "writing to read-only handle"
                )
              )
            case _ => unsupported("write_utf8")
          }
    } yield ()

  private def core_read_all_bytes_impl(
      handleValue: Value,
      chunkSizeValue: Value
  ): Either[Value, PredefImpl.BytesValue] =
    for {
      handle <- asHandleValue(handleValue)
      chunkSize <- asPositiveIntBounded(
        chunkSizeValue,
        "read_all_bytes chunk_size must be > 0"
      )
      result <- {
        val builder = scala.collection.mutable.ArrayBuilder.make[Byte]
        var done = false
        var err: Option[Value] = None

        while (!done && err.isEmpty) {
          readNodeBytes(handle, chunkSize) match {
            case Left(e)            => err = Some(e)
            case Right(None)        => done = true
            case Right(Some(chunk)) =>
              builder.addAll(
                chunk.data.unsafeReadOnlyView,
                chunk.offset,
                chunk.len
              )
          }
        }

        err match {
          case Some(e) => Left(e)
          case None    =>
            val data = builder.result()
            if (data.isEmpty) Right(PredefImpl.BytesValue(Bytes.empty, 0, 0))
            else
              Right(
                PredefImpl
                  .BytesValue(Bytes.unsafeFromArray(data), 0, data.length)
              )
        }
      }
    } yield result

  private def core_copy_bytes_impl(
      srcValue: Value,
      dstValue: Value,
      chunkSizeValue: Value,
      maxTotalValue: Value
  ): Either[Value, BigInteger] =
    for {
      src <- asHandleValue(srcValue)
      dst <- asHandleValue(dstValue)
      chunkSize <- asPositiveIntBounded(
        chunkSizeValue,
        "copy_bytes chunk_size must be > 0"
      )
      maxTotal <- asOptionInt(
        maxTotalValue,
        "copy_bytes max_total must be Option[Int]"
      )
      _ <- maxTotal match {
        case Some(i) if i.signum < 0 =>
          Left(ioerror_invalid_argument("copy_bytes max_total must be >= 0"))
        case _ => Right(())
      }
      copied <- {
        maxTotal match {
          case Some(i) if i.signum == 0 =>
            Right(BigInteger.ZERO)
          case _ =>
            var done = false
            var total = BigInteger.ZERO
            var err: Option[Value] = None

            while (!done && err.isEmpty) {
              val toRead =
                maxTotal match {
                  case Some(limit) =>
                    val remaining = limit.subtract(total)
                    if (remaining.signum <= 0) {
                      done = true
                      0
                    } else {
                      val maxChunk = BigInteger.valueOf(chunkSize.toLong)
                      if (remaining.compareTo(maxChunk) >= 0) chunkSize
                      else remaining.intValue
                    }
                  case None => chunkSize
                }

              if (!done && toRead > 0) {
                readNodeBytes(src, toRead) match {
                  case Left(e)            => err = Some(e)
                  case Right(None)        => done = true
                  case Right(Some(chunk)) =>
                    writeNodeBuffer(
                      dst,
                      bufferFromBytes(chunk),
                      "copying bytes"
                    ) match {
                      case Left(e)  => err = Some(e)
                      case Right(_) =>
                        total = total.add(BigInteger.valueOf(chunk.len.toLong))
                    }
                }
              }
            }

            err match {
              case Some(e) => Left(e)
              case None    => Right(total)
            }
        }
      }
    } yield copied

  private def core_flush_impl(handleValue: Value): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      _ <- handle match {
        case HandleStdin | HandleStdout | HandleStderr =>
          Right(())
        case fileHandle: NodeFileHandle =>
          if (fileHandle.closed)
            Left(
              ioerror_known(
                IOErrorTagBadFileDescriptor,
                "flushing closed handle"
              )
            )
          else Right(())
      }
    } yield ()

  private def core_close_impl(handleValue: Value): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      _ <- handle match {
        case HandleStdin | HandleStdout | HandleStderr =>
          Right(())
        case fileHandle: NodeFileHandle =>
          fileHandle.owner.end()
          try {
            closeFile(fileHandle)
            Right(())
          } catch {
            case t: Throwable =>
              Left(ioerror_from_throwable("closing handle", t))
          }
      }
    } yield ()

  private def closeFile(fileHandle: NodeFileHandle): Unit =
    if (!fileHandle.closed) {
      fileHandle.closed = true
      val _ = nodeFs.closeSync(fileHandle.fd)
    }

  // Every descriptor a program opens comes from here, and the run that
  // opened it owns its handle until a close.
  private def fileHandle(
      fd: Int,
      readable: Boolean,
      writable: Boolean,
      append: Boolean
  ): Value = {
    val handle = NodeFileHandle(fd, readable, writable, append)
    handle.owner = ProgFibers.ownHandle(() => closeFile(handle))
    ExternalValue(handle)
  }

  private def creationBits(value: Value, isDir: Boolean): Either[Value, Int] =
    value.asSum.variant match {
      case 1                  => Right(if (isDir) 511 else 438)
      case _ if isNodeWindows =>
        Left(ioerror_known(IOErrorTagUnsupported, "private creation"))
      case 0 => Right(if (isDir) 448 else 384)
      case _ =>
        asPosixModeBits(value.asSum.get(0), "creation mode").flatMap { bits =>
          if (bits <= 511) Right(bits)
          else Left(ioerror_known(IOErrorTagUnsupported, "special mode bits"))
        }
    }

  // follow resolves a final symlink by ordinary lookup, for trusted paths,
  // and so needs no O_NOFOLLOW.
  private def core_open_file_impl(
      path: Value,
      mode: Value,
      follow: Boolean
  ): Either[Value, Value] = {
    val op = openFileOp(follow)
    for {
      p <- asPathBuffer(path).left.map(_ =>
        ioerror_invalid_argument(
          s"$op(path=<invalid Path>, mode=${openModePreview(mode)}): invalid path"
        )
      )
      tag <- asOpenModeTag(
        mode,
        s"$op(path=$p, mode=<invalid OpenMode>): invalid OpenMode value"
      )
      bits <-
        if (tag >= 4) creationBits(mode.asSum.get(0), false) else Right(0)
      h <-
        if (
          !follow && (isNodeWindows || js.isUndefined(
            nodeFs.constants.O_NOFOLLOW
          ))
        )
          Left(ioerror_known(IOErrorTagUnsupported, "no-follow open"))
        else
          try {
            val c = nodeFs.constants
            val write = c.O_WRONLY
            val append = c.O_APPEND
            val create = c.O_CREAT
            val flags = tag match {
              case 0 => c.O_RDONLY
              case 1 => write
              case 2 => c.O_RDWR
              case 3 => write | append
              case 4 => write | append | create
              case _ => write | create | c.O_EXCL
            }
            val noFollow = if (follow) 0 else c.O_NOFOLLOW.get
            val fd = nodeFs.openSync(p.raw, flags | noFollow, bits)
            Right(
              fileHandle(
                fd,
                tag == 0 || tag == 2,
                tag != 0,
                append = tag == 3 || tag == 4
              )
            )
          } catch {
            case t: Throwable =>
              Left(
                ioerror_from_throwable(
                  s"$op(path=$p, mode=${openModeName(tag)}): opening file failed",
                  t
                )
              )
          }
    } yield h
  }

  private def randomTempChunk(): String =
    nodeCrypto.randomBytes(16).hex("hex")

  private def createTempFileNode(
      dirOpt: Option[PathBuffer],
      rawPrefix: String,
      rawSuffix: String,
      callContext: String
  ): Either[Value, Value] = {
    val baseDir = dirOpt.getOrElse(defaultTempDir)
    val prefix = normalizeTempPrefix(rawPrefix)
    var attempts = 0

    while (attempts < 128) {
      try {
        val candidateName = s"${prefix}${randomTempChunk()}$rawSuffix"
        val candidatePath =
          baseDir.child(NodeBuffer.from(candidateName))
        if (isNodeWindows) return unsupported("private temporary file")
        val fd =
          nodeFs.openSync(candidatePath.raw, "wx+", 384)
        val pathOut = PredefImpl.pathValue(candidatePath.bytes)
        val handleOut =
          fileHandle(fd, readable = true, writable = true, append = false)
        return Right(Value.Tuple(pathOut, handleOut))
      } catch {
        case t: Throwable =>
          val err =
            ioerror_from_throwable(
              s"$callContext: Files.createTempFile failed",
              t
            )
          err match {
            case s: SumValue if s.variant == IOErrorTagAlreadyExists =>
              attempts = attempts + 1
            case _ =>
              return Left(err)
          }
      }
    }

    Left(
      ioerror_other(
        s"$callContext: Files.createTempFile failed",
        0,
        "unable to create unique temp file"
      )
    )
  }

  private def core_create_temp_file_impl(
      dir: Value,
      prefix: Value,
      suffix: Value
  ): Either[Value, Value] = {
    val prefixPreview = stringPreview(prefix)
    val suffixPreview = stringPreview(suffix)
    val dirPreview = optionalPathPreview(dir)

    for {
      dirOpt <- asOptionPathBuffer(
        dir,
        s"create_temp_file(dir=<invalid Path option>, prefix=$prefixPreview, suffix=$suffixPreview): invalid temp file dir"
      )
      rawPrefix <- asString(
        prefix,
        s"create_temp_file(dir=$dirPreview, prefix=<invalid String>, suffix=$suffixPreview): invalid temp file prefix"
      )
      rawSuffix <- asString(
        suffix,
        s"create_temp_file(dir=$dirPreview, prefix=$rawPrefix, suffix=<invalid String>): invalid temp file suffix"
      )
      callContext =
        s"create_temp_file(dir=${resolvedTempDirPreview(dirOpt)}, prefix=$rawPrefix, suffix=$rawSuffix)"
      _ <-
        if (isValidTempNamePart(rawPrefix)) Right(())
        else
          Left(
            ioerror_invalid_argument(s"$callContext: invalid temp file prefix")
          )
      _ <-
        if (isValidTempNamePart(rawSuffix)) Right(())
        else
          Left(
            ioerror_invalid_argument(s"$callContext: invalid temp file suffix")
          )
      tempFile <- createTempFileNode(dirOpt, rawPrefix, rawSuffix, callContext)
    } yield tempFile
  }

  private def core_create_temp_dir_impl(
      dir: Value,
      prefix: Value
  ): Either[Value, Value] = {
    val prefixPreview = stringPreview(prefix)
    val dirPreview = optionalPathPreview(dir)

    if (isNodeWindows) unsupported("private temporary directory")
    else
      for {
        dirOpt <- asOptionPathBuffer(
          dir,
          s"create_temp_dir(dir=<invalid Path option>, prefix=$prefixPreview): invalid temp dir"
        )
        rawPrefix <- asString(
          prefix,
          s"create_temp_dir(dir=$dirPreview, prefix=<invalid String>): invalid temp dir prefix"
        )
        callContext =
          s"create_temp_dir(dir=${resolvedTempDirPreview(dirOpt)}, prefix=$rawPrefix)"
        _ <-
          if (isValidTempNamePart(rawPrefix)) Right(())
          else
            Left(
              ioerror_invalid_argument(s"$callContext: invalid temp dir prefix")
            )
        out <- {
          val base = dirOpt.getOrElse(defaultTempDir)
          val seed = base.child(NodeBuffer.from(normalizeTempPrefix(rawPrefix)))
          try {
            val created = nodeFs.mkdtempSync(
              seed.raw,
              js.Dynamic.literal(encoding = "buffer")
            )
            Right(PredefImpl.pathValue(new PathBuffer(created).bytes))
          } catch {
            case t: Throwable =>
              Left(
                ioerror_from_throwable(
                  s"$callContext: Files.createTempDirectory failed",
                  t
                )
              )
          }
        }
      } yield out
  }

  private def core_list_dir_impl(path: Value): Either[Value, Value] =
    for {
      pathBuffer <- asPathBuffer(path).left.map(_ =>
        ioerror_invalid_argument("invalid path for list_dir")
      )
      entries <- {
        try {
          val arr = nodeFs
            .readdirSync(
              pathBuffer.raw,
              js.Dynamic.literal(encoding = "buffer")
            )
          val paths = arr.iterator
            .map(name => pathBuffer.child(name).bytes)
            .toList
            .sortWith(Bytes.bytesInstances.lt)
          if (isNodeWindows && paths.exists(_.decodeUtf8.isLeft))
            Left(ioerror_invalid_utf8("listing directory"))
          else Right(Value.VList(paths.map(PredefImpl.pathValue)))
        } catch {
          case t: Throwable =>
            Left(ioerror_from_throwable("list_dir", t))
        }
      }
    } yield entries

  private def nodeStatValue(attrs: FileStats): Value = {
    val kindTag =
      if (attrs.isSymbolicLink()) 2
      else if (attrs.isFile()) 0
      else if (attrs.isDirectory()) 1
      else 3
    // Preserve nanoseconds and large sizes. Number would round both.
    val posixMode = Option.unless(isNodeWindows)(
      VInt(
        BigInteger.valueOf(attrs.mode.toString.toLong & PosixModeMask.toLong)
      )
    )
    ProductValue.fromList(
      fileKindValue(kindTag) ::
        VInt(new BigInteger(attrs.size.toString)) ::
        instantValueFromNanos(new BigInteger(attrs.mtimeNs.toString)) ::
        optionValue(posixMode) :: Nil
    )
  }

  private def core_stat_impl(path: Value): Either[Value, Value] =
    for {
      pathBuffer <- asPathBuffer(path).left.map(_ =>
        ioerror_invalid_argument("invalid path for stat")
      )
      stat <- {
        try {
          val attrs = nodeFs.lstatSync(pathBuffer.entry, exactStats)
          val statValue = nodeStatValue(attrs)
          Right(optionValue(Some(statValue)))
        } catch {
          case t: Throwable =>
            val err = ioerror_from_throwable("stat", t)
            err match {
              case s: SumValue if s.variant == IOErrorTagNotFound =>
                Right(optionValue(None))
              case _ =>
                Left(err)
            }
        }
      }
    } yield stat

  private def core_get_env_impl(name: Value): Either[Value, Option[String]] =
    for {
      envName <- asString(name, "get_env expects String")
      value = {
        val raw = nodeProcess.env.selectDynamic(envName)
        if (js.isUndefined(raw) || raw == null) None
        else Some(raw.toString)
      }
      _ <-
        if (value.forall(PredefImpl.isUnicode)) Right(())
        else Left(ioerror_invalid_utf8("reading environment"))
    } yield value

  private def nowWallEpochNanos(): BigInteger =
    BigInteger.valueOf(js.Math.floor(js.Date.now() * 1000000d).toLong)

  private def nowMonoNanos(): BigInteger =
    if (isNodeRuntime) {
      val hrtime = nodeProcess.selectDynamic("hrtime")
      val bigIntFn = hrtime.selectDynamic("bigint")
      if (!js.isUndefined(bigIntFn))
        new BigInteger(bigIntFn.apply().toString)
      else BigInteger.valueOf(js.Math.floor(js.Date.now() * 1000000d).toLong)
    } else {
      BigInteger.valueOf(js.Math.floor(js.Date.now() * 1000000d).toLong)
    }

  @js.native @JSGlobal("SharedArrayBuffer")
  private class WaitBuffer(@unused bytes: Int) extends js.Object
  @js.native @JSGlobal("Int32Array")
  private class WaitCell(@unused buffer: WaitBuffer) extends js.Object
  @js.native @JSGlobal("Atomics.wait")
  private def waitForTimer(
      cell: WaitCell,
      index: Int,
      expected: Int,
      millis: Double
  ): String = js.native

  // Nobody writes to this word. Node can block until the timeout without
  // spinning. A browser main thread cannot use Atomics.wait, so keep the
  // synchronous evaluator's spin wait there.
  private lazy val waitCell = new WaitCell(new WaitBuffer(4))

  def blockingSleep(nanos: Long): Unit =
    if (isNodeRuntime) {
      val _ = waitForTimer(waitCell, 0, 0, nanos.toDouble / 1000000d)
    } else {
      val start = System.nanoTime()
      while (System.nanoTime() - start < nanos) {
        ()
      }
    }

  val core_path_sep: Value =
    if (isNodeWindows) Str("\\")
    else Str("/")

  val core_stdin: Value = ExternalValue(HandleStdin)
  val core_stdout: Value = ExternalValue(HandleStdout)
  val core_stderr: Value = ExternalValue(HandleStderr)

  def prog_core_read_utf8(handle: Value, maxChars: Value): Value =
    prog_effect2(
      handle,
      maxChars,
      (h, n) =>
        core_read_utf8_impl(h, n) match {
          case Right(result) =>
            PredefImpl.prog_pure(optionValue(result.map(Str(_))))
          case Left(err) =>
            PredefImpl.prog_raise_error(err)
        }
    )

  def prog_core_write_utf8(handle: Value, text: Value): Value =
    prog_effect2(
      handle,
      text,
      (h, t) =>
        core_write_utf8_impl(h, t) match {
          case Right(_)  => PredefImpl.prog_pure(UnitValue)
          case Left(err) => PredefImpl.prog_raise_error(err)
        }
    )

  def prog_core_read_bytes(handle: Value, maxBytes: Value): Value =
    if (!isNodeRuntime) unsupportedProg("read_bytes")
    else
      prog_effect2(
        handle,
        maxBytes,
        (h, n) =>
          core_read_bytes_impl(h, n) match {
            case Right(result) =>
              PredefImpl.prog_pure(optionValue(result.map(bytesValue)))
            case Left(err) =>
              PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_write_bytes(handle: Value, bytes: Value): Value =
    if (!isNodeRuntime) unsupportedProg("write_bytes")
    else
      prog_effect2(
        handle,
        bytes,
        (h, b) =>
          core_write_bytes_impl(h, b) match {
            case Right(_)  => PredefImpl.prog_pure(UnitValue)
            case Left(err) => PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_read_all_bytes(handle: Value, chunkSize: Value): Value =
    if (!isNodeRuntime) unsupportedProg("read_all_bytes")
    else
      prog_effect2(
        handle,
        chunkSize,
        (h, c) =>
          core_read_all_bytes_impl(h, c) match {
            case Right(result) =>
              PredefImpl.prog_pure(bytesValue(result))
            case Left(err) =>
              PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_copy_bytes(
      src: Value,
      dst: Value,
      chunkSize: Value,
      maxTotal: Value
  ): Value =
    if (!isNodeRuntime) unsupportedProg("copy_bytes")
    else
      prog_effect(
        Value.Tuple(src, dst, chunkSize, maxTotal),
        {
          case p: ProductValue if p.size == 4 =>
            core_copy_bytes_impl(p.get(0), p.get(1), p.get(2), p.get(3)) match {
              case Right(count) => PredefImpl.prog_pure(VInt(count))
              case Left(err)    => PredefImpl.prog_raise_error(err)
            }
          case other =>
            sys.error(s"invalid effect payload for copy_bytes: ${other.show}")
        }
      )

  def prog_core_flush(handle: Value): Value =
    prog_effect(
      handle,
      h =>
        core_flush_impl(h) match {
          case Right(_)  => PredefImpl.prog_pure(UnitValue)
          case Left(err) => PredefImpl.prog_raise_error(err)
        }
    )

  def prog_core_close(handle: Value): Value =
    if (!isNodeRuntime) unsupportedProg("close")
    else
      prog_effect(
        handle,
        h =>
          core_close_impl(h) match {
            case Right(_)  => PredefImpl.prog_pure(UnitValue)
            case Left(err) => PredefImpl.prog_raise_error(err)
          }
      )

  private def openFileOp(follow: Boolean): String =
    if (follow) "open_file_follow" else "open_file"

  private def openFileProg(path: Value, mode: Value, follow: Boolean): Value =
    if (!isNodeRuntime) unsupportedProg(openFileOp(follow))
    else
      prog_effect2(
        path,
        mode,
        (p, m) =>
          core_open_file_impl(p, m, follow) match {
            case Right(handleOut) => PredefImpl.prog_pure(handleOut)
            case Left(err)        => PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_open_file(path: Value, mode: Value): Value =
    openFileProg(path, mode, follow = false)

  def prog_core_open_file_follow(path: Value, mode: Value): Value =
    openFileProg(path, mode, follow = true)

  def prog_core_create_temp_file(
      dir: Value,
      prefix: Value,
      suffix: Value
  ): Value =
    if (!isNodeRuntime) unsupportedProg("create_temp_file")
    else
      prog_effect3(
        dir,
        prefix,
        suffix,
        (d, p, s) =>
          core_create_temp_file_impl(d, p, s) match {
            case Right(tempFile) => PredefImpl.prog_pure(tempFile)
            case Left(err)       => PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_create_temp_dir(dir: Value, prefix: Value): Value =
    if (!isNodeRuntime) unsupportedProg("create_temp_dir")
    else
      prog_effect2(
        dir,
        prefix,
        (d, p) =>
          core_create_temp_dir_impl(d, p) match {
            case Right(pathOut) => PredefImpl.prog_pure(pathOut)
            case Left(err)      => PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_list_dir(path: Value): Value =
    if (!isNodeRuntime) unsupportedProg("list_dir")
    else
      prog_effect(
        path,
        p =>
          core_list_dir_impl(p) match {
            case Right(paths) => PredefImpl.prog_pure(paths)
            case Left(err)    => PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_stat(path: Value): Value =
    if (!isNodeRuntime) unsupportedProg("stat")
    else
      prog_effect(
        path,
        p =>
          core_stat_impl(p) match {
            case Right(statValue) => PredefImpl.prog_pure(statValue)
            case Left(err)        => PredefImpl.prog_raise_error(err)
          }
      )

  private def fileEffect(op: String)(run: => Either[Value, Value]): Value =
    if (!isNodeRuntime) unsupportedProg(op)
    else
      prog_effect(
        UnitValue,
        _ =>
          try run.fold(PredefImpl.prog_raise_error, PredefImpl.prog_pure)
          catch {
            case t: Throwable =>
              PredefImpl.prog_raise_error(ioerror_from_throwable(op, t))
          }
      )

  private def file(h: Value): Either[Value, NodeFileHandle] =
    asHandleValue(h).flatMap {
      case f: NodeFileHandle if !f.closed => Right(f)
      case _                              =>
        Left(ioerror_known(IOErrorTagBadFileDescriptor, "expected open file"))
    }

  private def unsupported(op: String): Either[Value, Nothing] =
    Left(ioerror_known(IOErrorTagUnsupported, op))

  def prog_core_open_dir(path: Value): Value = fileEffect("open_dir") {
    asPathBuffer(path).flatMap { p =>
      val c = nodeFs.constants
      if (
        isNodeWindows || js
          .isUndefined(c.O_DIRECTORY) || js.isUndefined(c.O_NOFOLLOW)
      ) unsupported("open_dir")
      else {
        val fd = nodeFs
          .openSync(
            p.entry,
            c.O_DIRECTORY.get | c.O_NOFOLLOW.get
          )
        Right(fileHandle(fd, false, false, append = false))
      }
    }
  }

  // Node has no directory-relative filesystem calls. A saved path cannot
  // stand in for a directory descriptor, even after a realpath check.
  private def directory(dir: Value, op: String): Either[Value, Unit] =
    file(dir).flatMap { f =>
      if (f.readable || f.writable)
        Left(ioerror_known(IOErrorTagNotDirectory, op))
      else Right(())
    }

  private def relative(dir: Value, op: String): Value = fileEffect(op) {
    directory(dir, op).flatMap(_ => unsupported(op))
  }

  private def relativeToBoth(srcDir: Value, dstDir: Value, op: String): Value =
    fileEffect(op) {
      directory(srcDir, op)
        .flatMap(_ => directory(dstDir, op))
        .flatMap(_ => unsupported(op))
    }

  private def createHardLink(existing: Value, link: Value): Value =
    fileEffect("create_hard_link") {
      // linkSync calls link(2), which follows a source symlink on macOS.
      // There is no linkat flag in Node and a preliminary lstat would race.
      if (nodeProcess.platform.toString != "linux")
        unsupported("create_hard_link")
      else
        for {
          src <- asPathBuffer(existing)
          dst <- asPathBuffer(link)
        } yield {
          nodeFs.linkSync(src.raw, dst.raw)
          UnitValue
        }
    }

  private def createSymlink(target: Value, link: Value): Value =
    fileEffect("create_symlink") {
      if (isNodeWindows) unsupported("create_symlink")
      else
        for {
          targetPath <- asPathBuffer(target)
          linkPath <- asPathBuffer(link)
        } yield {
          nodeFs.symlinkSync(targetPath.raw, linkPath.raw)
          UnitValue
        }
    }

  def prog_core_read_link(link: Value): Value = fileEffect("read_link") {
    // libuv calls pathconf(_PC_PATH_MAX) on the link before reading it.
    // Linux libc returns the constant PATH_MAX. On macOS that query
    // follows the link, so this binding cannot safely inspect it there.
    if (nodeProcess.platform.toString != "linux") unsupported("read_link")
    else
      asPathBuffer(link).flatMap { path =>
        val target = nodeFs.readlinkSync(
          path.raw,
          js.Dynamic.literal(encoding = "buffer")
        )
        // libuv can return a full Linux PATH_MAX buffer after truncation.
        if (target.length >= 4096)
          Left(ioerror_known(IOErrorTagNameTooLong, "read_link"))
        else
          Right(
            PredefImpl.pathValue(bytesFromBuffer(target, target.length).data)
          )
      }
  }

  def prog_core_open_at(
      dir: Value,
      @scala.annotation.unused name: Value,
      @scala.annotation.unused mode: Value
  ): Value = relative(dir, "open_file_at")
  def prog_core_stat_at(
      dir: Value,
      @scala.annotation.unused name: Value
  ): Value = relative(dir, "stat_at")
  def prog_core_open_dir_at(
      dir: Value,
      @scala.annotation.unused name: Value
  ): Value = relative(dir, "open_dir_at")
  def prog_core_list_dir_handle(dir: Value): Value =
    relative(dir, "list_dir_handle")
  def prog_core_create_dir_at(
      dir: Value,
      @scala.annotation.unused name: Value,
      @scala.annotation.unused mode: Value
  ): Value = relative(dir, "create_dir_at")
  def prog_core_remove_at(
      dir: Value,
      @scala.annotation.unused name: Value,
      @scala.annotation.unused flag: Value
  ): Value = relative(dir, "remove_at")

  def prog_core_stat_handle(h: Value): Value =
    fileEffect("stat_handle")(
      file(h).map(f => nodeStatValue(nodeFs.fstatSync(f.fd, exactStats)))
    )

  def prog_core_same_file(left: Value, right: Value): Value =
    fileEffect("same_file") {
      for { a <- file(left); b <- file(right) } yield {
        def key(f: NodeFileHandle): (String, String) = {
          val st = nodeFs.fstatSync(f.fd, exactStats)
          (st.dev.toString, st.ino.toString)
        }
        if (key(a) == key(b)) True else False
      }
    }

  def prog_core_set_mode(h: Value, mode: Value): Value = fileEffect("set_mode") {
    for {
      f <- file(h)
      bits <- asPosixModeBits(mode, "set_mode")
      _ <-
        if (isNodeWindows) unsupported("set_mode")
        else Right(nodeFs.fchmodSync(f.fd, bits))
    } yield UnitValue
  }

  def prog_core_set_mtime(h: Value, mtime: Value): Value =
    fileEffect("set_mtime") {
      // Node interprets negative numbers as "now". Numeric strings pass
      // negative seconds through to libuv, including a pre-epoch atime.
      def seconds(ns: BigInteger): Either[Value, String] = {
        val sec = ns.doubleValue / 1e9
        if (sec < Long.MinValue.toDouble || sec >= -Long.MinValue.toDouble)
          Left(ioerror_invalid_argument("set_mtime"))
        else Right(sec.toString)
      }
      for {
        f <- file(h)
        ns <- asInt(mtime, "set_mtime")
        modified <- seconds(ns)
        attrs = nodeFs.fstatSync(f.fd, exactStats)
        accessed <- seconds(new BigInteger(attrs.atimeNs.toString))
      } yield {
        nodeFs.futimesSync(f.fd, accessed, modified)
        UnitValue
      }
    }

  private def position(h: Value, n: Value, truncate: Boolean): Value =
    fileEffect("file position") {
      for {
        f <- file(h)
        offset <- asInt(n, "file position")
        _ <-
          if (offset.signum < 0 || offset.bitLength > 53)
            Left(ioerror_invalid_argument("file position"))
          else if (!f.readable && !f.writable) unsupported("directory position")
          else Right(())
      } yield {
        if (truncate) { val _ = nodeFs.ftruncateSync(f.fd, offset.doubleValue) }
        // Append handles are write-only. Keep kernel append semantics
        // even on systems where pwrite ignores O_APPEND.
        else if (!f.append) f.position = offset.doubleValue
        UnitValue
      }
    }

  def prog_core_seek(h: Value, n: Value): Value = position(h, n, false)
  def prog_core_truncate(h: Value, n: Value): Value = position(h, n, true)
  def prog_core_sync(h: Value): Value = fileEffect("sync") {
    file(h).map { f =>
      val _ = nodeFs.fsyncSync(f.fd)
      UnitValue
    }
  }

  def prog_core_create_dir(path: Value, mode: Value): Value =
    fileEffect("create_dir") {
      for { p <- asPathBuffer(path); bits <- creationBits(mode, true) } yield {
        val _ = nodeFs.mkdirSync(p.raw, bits)
        UnitValue
      }
    }

  def prog_core_remove(path: Value, directory: Value): Value =
    fileEffect("remove") {
      for { p <- asPathBuffer(path); flag <- asBool(directory) } yield {
        val _ = if (flag) nodeFs.rmdirSync(p.raw) else nodeFs.unlinkSync(p.raw)
        UnitValue
      }
    }

  def prog_core_rename(from: Value, to: Value, mode: Value): Value =
    fileEffect("rename") {
      if (mode.asSum.variant == 0) unsupported("exclusive rename")
      else
        for { a <- asPathBuffer(from); b <- asPathBuffer(to) } yield {
          val _ = nodeFs.renameSync(a.raw, b.raw)
          UnitValue
        }
    }

  def prog_core_get_env(name: Value): Value =
    if (!isNodeRuntime) unsupportedProg("get_env")
    else
      prog_effect(
        name,
        n =>
          core_get_env_impl(n) match {
            case Right(result) =>
              PredefImpl.prog_pure(optionValue(result.map(Str(_))))
            case Left(err) => PredefImpl.prog_raise_error(err)
          }
      )

  def prog_core_wait(process: Value): Value = {
    val _ = process
    // The Scala.js evaluator cannot block waiting for a child.
    PredefImpl.prog_raise_error(
      ioerror_known(
        IOErrorTagUnsupported,
        "wait is unsupported in the Scala.js evaluator runtime"
      )
    )
  }

  def prog_core_terminate(process: Value): Value = {
    val _ = process
    PredefImpl.prog_raise_error(
      ioerror_known(
        IOErrorTagUnsupported,
        "terminate is unsupported in the Scala.js evaluator runtime"
      )
    )
  }

  def prog_core_kill(process: Value): Value = {
    val _ = process
    PredefImpl.prog_raise_error(
      ioerror_known(
        IOErrorTagUnsupported,
        "kill is unsupported in the Scala.js evaluator runtime"
      )
    )
  }

  def prog_core_poll(process: Value): Value = {
    val _ = process
    PredefImpl.prog_raise_error(
      ioerror_known(
        IOErrorTagUnsupported,
        "poll is unsupported in the Scala.js evaluator runtime"
      )
    )
  }

  def prog_core_wait_timeout(process: Value, duration: Value): Value = {
    val _ = (process, duration)
    PredefImpl.prog_raise_error(
      ioerror_known(
        IOErrorTagUnsupported,
        "wait_timeout is unsupported in the Scala.js evaluator runtime"
      )
    )
  }

  val prog_core_now_wall: Value =
    prog_effect(
      UnitValue,
      _ => PredefImpl.prog_pure(instantValueFromNanos(nowWallEpochNanos()))
    )

  val prog_core_now_mono: Value =
    prog_effect(
      UnitValue,
      _ => PredefImpl.prog_pure(durationValueFromNanos(nowMonoNanos()))
    )

  // A host path as a Bosatsu Path, which separates with "/" on Windows too.
  private def hostPathValue(path: String): Value =
    PredefImpl.pathValue(
      Bytes.fromUTF8String(
        if (isNodeWindows) path.replace('\\', '/') else path
      )
    )

  private def realPath(path: Uint8Array): Bytes = {
    val resolved = nodeFs.realpathSync.native(
      path,
      js.Dynamic.literal(encoding = "buffer")
    )
    bytesFromBuffer(resolved, resolved.length).data
  }

  def prog_core_canonicalize(path: Value): Value =
    fileEffect("canonicalize") {
      asPathBuffer(path).flatMap { p =>
        // Darwin realpath can discard a non-directory before "..".
        // Check the original spelling, keeping trailing slashes.
        if (nodeProcess.platform.toString == "darwin") {
          val _ = nodeFs.statSync(p.raw, exactStats)
        }
        val resolved = realPath(p.raw)
        if (isNodeWindows)
          resolved.decodeUtf8.left
            .map(_ => ioerror_invalid_utf8("canonicalize"))
            .map(hostPathValue)
        else Right(PredefImpl.pathValue(resolved))
      }
    }

  // process.cwd() answers from a cache that only process.chdir refreshes,
  // so it still names a directory that was removed, and it decodes the
  // name as UTF-8 with U+FFFD for the bytes that are not. The physical path
  // of "." is what getcwd returns, read from the host each time and as
  // bytes. Windows holds the directory open and its names are text.
  val prog_core_working_dir: Value =
    fileEffect("working_dir") {
      if (isNodeWindows) {
        val dir = nodeProcess.cwd().toString
        if (PredefImpl.isUnicode(dir)) Right(hostPathValue(dir))
        else Left(ioerror_invalid_utf8("working_dir"))
      } else Right(PredefImpl.pathValue(realPath(NodeBuffer.from("."))))
    }

  // os.homedir returns an empty $HOME as it is. The rule for every backend
  // is that an empty $HOME counts as unset, so read the variable here and
  // ask the account database otherwise. An account with no entry throws.
  private def posixHome: Option[String] = {
    val fromEnv = nodeProcess.env.selectDynamic("HOME")
    if (js.typeOf(fromEnv) == "string" && fromEnv.toString.nonEmpty)
      Some(fromEnv.toString)
    else
      try Some(nodeOs.userInfo().homedir)
      catch { case _: JavaScriptException => None }
  }

  val prog_core_home_dir: Value =
    fileEffect("home_dir") {
      val home = if (isNodeWindows) Some(nodeOs.homedir()) else posixHome
      home.filter(nodePath.isAbsolute(_)) match {
        case Some(dir) if !PredefImpl.isUnicode(dir) =>
          Left(ioerror_invalid_utf8("home_dir"))
        case found => Right(optionValue(found.map(hostPathValue)))
      }
    }

  val prog_core_hostname: Value =
    fileEffect("hostname") {
      val name = nodeOs.hostname()
      if (PredefImpl.isUnicode(name)) Right(Str(name))
      else Left(ioerror_invalid_utf8("hostname"))
    }

  // The three effects below cannot fail by their types, so outside Node
  // they answer as a host with no process, one CPU and no platform name.
  private def infallible(node: => Value, otherwise: Value): Value =
    prog_effect(
      UnitValue,
      _ => PredefImpl.prog_pure(if (isNodeRuntime) node else otherwise)
    )

  val prog_core_process_id: Value =
    infallible(
      VInt(intFromAny(nodeProcess.pid).getOrElse(0)),
      VInt(0)
    )

  val prog_core_available_parallelism: Value =
    infallible(
      VInt(
        nodeOs.availableParallelism
          .fold(nodeOs.cpus().length)(count => count())
          .max(1)
      ),
      VInt(1)
    )

  val prog_core_native_platform: Value =
    infallible(
      Value.Tuple(
        Str(PredefImpl.hostText(nodeProcess.platform.toString)),
        Str(PredefImpl.hostText(nodeProcess.arch.toString))
      ),
      Value.Tuple(Str("unknown"), Str("unknown"))
    )

  // Bosatsu/IO/Terminal.

  // The descriptor to ask about. None is a standard handle of a run that
  // reads a string and hands its output back as strings: that handle is
  // not a terminal, whatever the descriptors of this process are.
  private def terminalDescriptor(
      handle: NodeHandle,
      op: String
  ): Either[Value, Option[Int]] =
    handle match {
      case f: NodeFileHandle =>
        if (f.closed) Left(ioerror_known(IOErrorTagBadFileDescriptor, op))
        else Right(Some(f.fd))
      case _ if !PredefImpl.runtimeHostStdio => Right(None)
      case HandleStdin                       => Right(Some(0))
      case HandleStdout                      => Right(Some(1))
      case HandleStderr                      => Right(Some(2))
    }

  private def isTerminal(
      handle: NodeHandle,
      op: String
  ): Either[Value, Boolean] =
    terminalDescriptor(handle, op).map(_.exists(nodeTty.isatty(_)))

  def prog_core_is_terminal(h: Value): Value =
    fileEffect("is_terminal") {
      asHandleValue(h)
        .flatMap(isTerminal(_, "is_terminal"))
        .map(if (_) Value.True else Value.False)
    }

  // The columns and rows of a tty.WriteStream as a TerminalSize. A terminal
  // can report zero for either, which is no size.
  private def windowSize(stream: js.Dynamic): Option[Value] =
    for {
      columns <- jsField(stream, "columns").flatMap(intFromAny).filter(_ >= 1)
      rows <- jsField(stream, "rows").flatMap(intFromAny).filter(_ >= 1)
    } yield ProductValue.fromList(VInt(columns) :: VInt(rows) :: Nil)

  // Node keeps a size only on the streams it makes for stdout and stderr,
  // and has no call that asks about a descriptor. A terminal behind any
  // other handle has a size that cannot be read here.
  def prog_core_terminal_size(h: Value): Value =
    fileEffect("terminal_size") {
      for {
        handle <- asHandleValue(h)
        terminal <- isTerminal(handle, "terminal_size")
        size <-
          if (!terminal) Right(None)
          else
            handle match {
              case HandleStdout => Right(windowSize(nodeProcess.stdout))
              case HandleStderr => Right(windowSize(nodeProcess.stderr))
              case HandleStdin | NodeFileHandle(_, _, _, _) =>
                unsupported("terminal_size")
            }
      } yield optionValue(size)
    }

  def addIoCoreExternals(externals: Externals): Externals =
    externals
      .add(
        IoPath.external("path_sep"),
        FfiCall.Const(core_path_sep)
      )
      .add(
        IoHandle.external("stdin"),
        FfiCall.Const(core_stdin)
      )
      .add(
        IoHandle.external("stdout"),
        FfiCall.Const(core_stdout)
      )
      .add(
        IoHandle.external("stderr"),
        FfiCall.Const(core_stderr)
      )
      .add(
        IoHandle.external("read_utf8"),
        FfiCall.Fn2(prog_core_read_utf8(_, _))
      )
      .add(
        IoHandle.external("write_utf8"),
        FfiCall.Fn2(prog_core_write_utf8(_, _))
      )
      .add(
        IoHandle.external("read_bytes"),
        FfiCall.Fn2(prog_core_read_bytes(_, _))
      )
      .add(
        IoHandle.external("write_bytes"),
        FfiCall.Fn2(prog_core_write_bytes(_, _))
      )
      .add(
        IoHandle.external("read_all_bytes"),
        FfiCall.Fn2(prog_core_read_all_bytes(_, _))
      )
      .add(
        IoHandle.external("copy_bytes"),
        FfiCall.Fn4(prog_core_copy_bytes(_, _, _, _))
      )
      .add(
        IoHandle.external("flush"),
        FfiCall.Fn1(prog_core_flush(_))
      )
      .add(
        IoHandle.external("close"),
        FfiCall.Fn1(prog_core_close(_))
      )
      .add(
        IoFile.external("native_open_file"),
        FfiCall.Fn2(prog_core_open_file(_, _))
      )
      .add(
        IoFile.external("native_open_file_follow"),
        FfiCall.Fn2(prog_core_open_file_follow(_, _))
      )
      .add(
        IoFile.external("native_open_at"),
        FfiCall.Fn3(prog_core_open_at(_, _, _))
      )
      .add(
        IoFile.external("native_stat"),
        FfiCall.Fn1(prog_core_stat(_))
      )
      .add(
        IoFile.external("native_stat_at"),
        FfiCall.Fn2(prog_core_stat_at(_, _))
      )
      .add(
        IoFile.external("canonicalize"),
        FfiCall.Fn1(prog_core_canonicalize(_))
      )
      .add(
        IoFile.external("set_mtime"),
        FfiCall.Fn2(prog_core_set_mtime(_, _))
      )
      .add(
        IoFile.external("native_set_mtime_at"),
        FfiCall.Fn3((dir, _, _) => relative(dir, "set_mtime_at"))
      )
      .add(
        IoFile.external("native_create_hard_link"),
        FfiCall.Fn2(createHardLink(_, _))
      )
      .add(
        IoFile.external("native_create_hard_link_at"),
        FfiCall.Fn4((srcDir, _, dstDir, _) =>
          relativeToBoth(srcDir, dstDir, "create_hard_link_at")
        )
      )
      .add(
        IoFile.external("native_create_symlink"),
        FfiCall.Fn2(createSymlink(_, _))
      )
      .add(
        IoFile.external("native_create_symlink_at"),
        FfiCall.Fn3((dir, _, _) => relative(dir, "create_symlink_at"))
      )
      .add(
        IoFile.external("native_read_link"),
        FfiCall.Fn1(prog_core_read_link(_))
      )
      .add(
        IoFile.external("native_read_link_at"),
        FfiCall.Fn2((dir, _) => relative(dir, "read_link_at"))
      )
      .add(
        IoFile.external("stat_handle"),
        FfiCall.Fn1(prog_core_stat_handle(_))
      )
      .add(
        IoFile.external("same_file"),
        FfiCall.Fn2(prog_core_same_file(_, _))
      )
      .add(
        IoFile.external("set_mode"),
        FfiCall.Fn2(prog_core_set_mode(_, _))
      )
      .add(
        IoFile.external("seek"),
        FfiCall.Fn2(prog_core_seek(_, _))
      )
      .add(
        IoFile.external("truncate"),
        FfiCall.Fn2(prog_core_truncate(_, _))
      )
      .add(
        IoFile.external("sync"),
        FfiCall.Fn1(prog_core_sync(_))
      )
      .add(
        IoFile.external("native_open_dir"),
        FfiCall.Fn1(prog_core_open_dir(_))
      )
      .add(
        IoFile.external("native_open_dir_at"),
        FfiCall.Fn2(prog_core_open_dir_at(_, _))
      )
      .add(
        IoFile.external("list_dir"),
        FfiCall.Fn1(prog_core_list_dir(_))
      )
      .add(
        IoFile.external("list_dir_handle"),
        FfiCall.Fn1(prog_core_list_dir_handle(_))
      )
      .add(
        IoFile.external("native_create_dir"),
        FfiCall.Fn2(prog_core_create_dir(_, _))
      )
      .add(
        IoFile.external("native_create_dir_at"),
        FfiCall.Fn3(prog_core_create_dir_at(_, _, _))
      )
      .add(
        IoFile.external("native_remove"),
        FfiCall.Fn2(prog_core_remove(_, _))
      )
      .add(
        IoFile.external("native_remove_at"),
        FfiCall.Fn3(prog_core_remove_at(_, _, _))
      )
      .add(
        IoFile.external("native_rename"),
        FfiCall.Fn3(prog_core_rename(_, _, _))
      )
      .add(
        IoFile.external("native_rename_at"),
        FfiCall.Fn5((srcDir, _, dstDir, _, _) =>
          relativeToBoth(srcDir, dstDir, "rename_at")
        )
      )
      .add(
        IoFile.external("create_temp_file"),
        FfiCall.Fn3(prog_core_create_temp_file(_, _, _))
      )
      .add(
        IoFile.external("create_temp_dir"),
        FfiCall.Fn2(prog_core_create_temp_dir(_, _))
      )
      .add(
        IoSystem.external("get_env"),
        FfiCall.Fn1(prog_core_get_env(_))
      )
      .add(
        IoSystem.external("env_names"),
        FfiCall.Const(unsupportedProg("env_names"))
      )
      .add(
        IoProcess.external("native_spawn_prepared"),
        FfiCall.Fn2((_, _) => unsupportedProg("spawn_command"))
      )
      .add(
        IoProcess.external("native_capture_prepared"),
        FfiCall.Fn3((_, _, _) =>
          PredefImpl.prog_raise_error(
            SumValue(
              0,
              ProductValue.single(
                ioerror_known(IOErrorTagUnsupported, "run_capture")
              )
            )
          )
        )
      )
      .add(
        IoProcess.external("wait"),
        FfiCall.Fn1(prog_core_wait(_))
      )
      .add(
        IoProcess.external("terminate"),
        FfiCall.Fn1(prog_core_terminate(_))
      )
      .add(
        IoProcess.external("kill"),
        FfiCall.Fn1(prog_core_kill(_))
      )
      .add(
        IoProcess.external("poll"),
        FfiCall.Fn1(prog_core_poll(_))
      )
      .add(
        IoProcess.external("wait_timeout"),
        FfiCall.Fn2(prog_core_wait_timeout(_, _))
      )
      .add(
        IoTime.external("now_wall"),
        FfiCall.Const(prog_core_now_wall)
      )
      .add(
        IoTime.external("now_mono"),
        FfiCall.Const(prog_core_now_mono)
      )
      .add(
        IoTime.external("sleep"),
        FfiCall.Fn1(PredefImpl.prog_core_sleep(_))
      )
      .add(
        IoSystem.external("working_dir"),
        FfiCall.Const(prog_core_working_dir)
      )
      .add(
        IoSystem.external("home_dir"),
        FfiCall.Const(prog_core_home_dir)
      )
      .add(
        IoSystem.external("hostname"),
        FfiCall.Const(prog_core_hostname)
      )
      .add(
        IoSystem.external("process_id"),
        FfiCall.Const(prog_core_process_id)
      )
      .add(
        IoSystem.external("available_parallelism"),
        FfiCall.Const(prog_core_available_parallelism)
      )
      .add(
        IoSystem.external("native_platform"),
        FfiCall.Const(prog_core_native_platform)
      )
      .add(
        IoTerminal.external("is_terminal"),
        FfiCall.Fn1(prog_core_is_terminal(_))
      )
      .add(
        IoTerminal.external("terminal_size"),
        FfiCall.Fn1(prog_core_terminal_size(_))
      )

  private[bosatsu] def withNodeRuntimeForTest[A](isNode: Boolean)(
      fn: => A
  ): A = {
    val old = nodeRuntimeOverride
    nodeRuntimeOverride = Some(isNode)
    try fn
    finally nodeRuntimeOverride = old
  }
}
