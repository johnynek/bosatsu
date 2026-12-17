package dev.bosatsu

import java.io.{ByteArrayOutputStream, File, IOException, OutputStream}
import java.lang.Process as JProcess
import java.math.BigInteger
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.{Files, NoSuchFileException, Path}
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

private[bosatsu] object JvmCommands {
  import PredefImpl.*
  import Value.*

  private def result(v: Either[Value, Value]): Value =
    v.fold(prog_raise_error, prog_pure)

  val envNames: Value =
    prog_effect(
      UnitValue,
      _ =>
        try {
          val names = System.getenv().keySet().asScala.toList
          if (!names.forall(isUnicode))
            throw new java.nio.charset.CharacterCodingException
          prog_pure(VList(names.sorted.map(Str(_))))
        } catch {
          case NonFatal(t) =>
            prog_raise_error(ioerror_from_throwable("env_names", t))
        }
    )

  private def command(
      program: Value,
      args: Value
  ): Either[Value, ProcessBuilder] =
    (program, asStringList(args)) match {
      case (Str(name), Right(rest)) if name.nonEmpty =>
        val argv = name :: rest
        if (argv.exists(_.contains('\u0000')))
          Left(ioerror_invalid_argument("NUL in argv"))
        else Right(new ProcessBuilder(argv.asJava))
      case _ => Left(ioerror_invalid_argument("invalid program or arguments"))
    }

  private def prepared(cmd: Value): Either[Value, ProcessBuilder] =
    cmd match {
      case Value.Tuple(List(program, args, cwd, replace, VList(edits))) =>
        for {
          builder <- command(program, args)
          dir <- asOptionJavaPath(cwd, "command cwd")
          clear <- asBool(replace)
        } yield {
          dir.foreach { d =>
            // ProcessBuilder accepts a File and may replace undecodable
            // bytes. Refuse to launch in a different working directory.
            val file = d.toFile
            if (!file.toPath.equals(d) || !isUnicode(file.getPath))
              throw new java.nio.charset.CharacterCodingException
            val _ = builder.directory(file)
          }
          if (clear || edits.nonEmpty) {
            val env = builder.environment()
            if (clear) env.clear()
            edits.foreach {
              case Value.Tuple(List(Str(key), VOption(Some(Str(value))))) =>
                val _ = env.put(key, value)
              case Value.Tuple(List(Str(key), VOption(None))) =>
                val _ = env.remove(key)
              case _ =>
                throw new IllegalArgumentException("invalid environment edit")
            }
          }
          builder
        }
      case _ => Left(ioerror_invalid_argument("invalid command"))
    }

  private def launch[A](fn: => Either[Value, A]): Either[Value, A] =
    try fn
    catch { case NonFatal(t) => Left(ioerror_from_throwable("spawn", t)) }

  // ProcessBuilder wraps even ENOENT in a plain IOException. Only refine
  // that failure when the filesystem confirms absence. Never preflight a
  // successful exec, parse a localized message or change executable lookup.
  private def missingTarget(builder: ProcessBuilder): Boolean = {
    val cwd = Option(builder.directory()).fold(Path.of(""))(_.toPath)
    val program = builder.command().get(0)
    def absent(path: Path): Boolean = Files.notExists(path)
    if (absent(cwd)) true
    else if (program.contains(File.separator)) absent(cwd.resolve(program))
    else
      Option(System.getenv("PATH")).exists { path =>
        path.split(File.pathSeparator, -1).forall { dir =>
          absent(cwd.resolve(dir).resolve(program))
        }
      }
  }

  def startChild(builder: ProcessBuilder): JProcess =
    try builder.start()
    catch {
      case e: IOException if missingTarget(builder) =>
        throw new NoSuchFileException(builder.command().get(0)).initCause(e)
    }

  private def start(
      builder: ProcessBuilder,
      borrow: Boolean
  ): (JProcess, OutputStream) =
    if (borrow) CommandPipes.withBorrowedInput(builder)
    else {
      val child = startChild(builder)
      (child, child.getOutputStream)
    }

  def spawn(program: Value, args: Value, stdio: Value): Value =
    prog_effect3(
      program,
      args,
      stdio,
      (p, a, s) =>
        result(launch(command(p, a).flatMap(startProcess(_, s, start))))
    )

  def spawnPrepared(cmd: Value, stdio: Value): Value =
    prog_effect2(
      cmd,
      stdio,
      (c, s) => result(launch(prepared(c).flatMap(startProcess(_, s, start))))
    )

  private def nanos(v: BigInteger): Long =
    v.min(BigInteger.valueOf(Long.MaxValue)).longValue

  private def timeout(v: Value): Option[Long] = v match {
    case VOption(None)          => None
    case VOption(Some(VInt(n))) => Some(nanos(n))
    case _ => throw new IllegalArgumentException("invalid timeout")
  }

  def capturePrepared(cmd: Value, input: Value, limits: Value): Value =
    prog_effect3(
      cmd,
      input,
      limits,
      (c, in, config) => {
        val started = System.nanoTime()
        launch {
          (in, config) match {
            case (
                  VOption(data),
                  Value.Tuple(List(total, idle, VInt(grace), VInt(cap)))
                ) =>
              prepared(c).map { builder =>
                val capture = new Capture(
                  started,
                  timeout(total),
                  timeout(idle),
                  nanos(grace),
                  cap.intValue
                )
                val bytes = data.map {
                  case ExternalValue(b: BytesValue) => b
                  case _ => throw new IllegalArgumentException("invalid input")
                }
                val (child, pipes) = CommandPipes.capture(builder)
                (capture, bytes, child, pipes)
              }
            case _ => Left(ioerror_invalid_argument("invalid capture"))
          }
        } match {
          case Left(err) =>
            prog_raise_error(SumValue(0, ProductValue.single(err)))
          case Right((capture, bytes, child, pipes)) =>
            capture.run(child, bytes, pipes)
        }
      }
    )

  private enum Failure derives CanEqual {
    case Deadline, Idle, Overflow
    case Communication(cause: Throwable)

    def value: Value = this match {
      case Deadline         => SumValue(0, UnitValue)
      case Idle             => SumValue(1, UnitValue)
      case Overflow         => SumValue(2, UnitValue)
      case Communication(t) =>
        SumValue(
          3,
          ProductValue.single(
            ioerror_from_throwable("communicating with child", t)
          )
        )
    }
  }

  final private class Capture(
      started: Long,
      total: Option[Long],
      idle: Option[Long],
      grace: Long,
      cap: Int
  ) {
    private val out = new ByteArrayOutputStream()
    private val err = new ByteArrayOutputStream()
    private var workers = List.empty[Thread]
    private var finished = 0
    private var progress = started
    private var failure = Option.empty[Failure]

    private def fail(reason: Failure): Unit = synchronized {
      if (failure.isEmpty) failure = Some(reason)
      notifyAll()
    }

    // No blocking pipe operation takes this lock. Output and failure snapshots
    // share it so both readers charge one combined memory budget.
    private def append(
        dest: ByteArrayOutputStream,
        buf: Array[Byte],
        size: Int
    ): Boolean =
      synchronized {
        progress = System.nanoTime()
        val keep = size.min(cap - out.size() - err.size())
        dest.write(buf, 0, keep)
        if (keep < size) fail(Failure.Overflow)
        failure.isEmpty
      }

    private def pump(body: => Unit): Unit = {
      val worker = new Thread(
        () => {
          try body
          catch { case NonFatal(t) => fail(Failure.Communication(t)) }
          finally {
            synchronized {
              finished += 1
              notifyAll()
            }
          }
        },
        "bosatsu-capture"
      )
      worker.setDaemon(true)
      workers = worker :: workers
      worker.start()
    }

    private def drain(stream: FileChannel, dest: ByteArrayOutputStream): Unit =
      pump {
        try {
          val buf = new Array[Byte](16384)
          val buffer = ByteBuffer.wrap(buf)
          var count = stream.read(buffer)
          while (count >= 0 && append(dest, buf, count))
            count = stream.read(buffer.clear())
        } finally stream.close()
      }

    private def supervise(child: JProcess): Boolean = synchronized {
      val _ = child.onExit().thenRun(() => synchronized(notifyAll()))
      var done = false
      while (failure.isEmpty && !done) {
        val now = System.nanoTime()
        val wallLeft = total.fold(Long.MaxValue)(_ - (now - started))
        val idleLeft = idle.fold(Long.MaxValue)(_ - (now - progress))
        if (wallLeft <= 0) fail(Failure.Deadline)
        else if (idleLeft <= 0) fail(Failure.Idle)
        else if (!child.isAlive && finished == workers.size) done = true
        else TimeUnit.NANOSECONDS.timedWait(this, wallLeft.min(idleLeft))
      }
      failure.isEmpty
    }

    private def bytes(dest: ByteArrayOutputStream): Value =
      ExternalValue(
        BytesValue(Bytes.unsafeFromArray(dest.toByteArray), 0, dest.size())
      )

    def run(
        child: JProcess,
        input: Option[BytesValue],
        pipes: CommandPipes.CapturePipes
    ): Value = {
      var interrupted = false
      try {
        drain(pipes.output, out)
        drain(pipes.error, err)
        pump {
          try
            input.foreach { b =>
              val buf =
                ByteBuffer.wrap(b.data.unsafeReadOnlyView, b.offset, b.len)
              // Bound NIO's temporary direct buffer even for large inputs.
              val end = buf.limit()
              while (buf.position() < end) {
                val _ =
                  buf.limit(buf.position() + (end - buf.position()).min(16384))
                val _ = pipes.input.write(buf)
              }
            }
          finally pipes.input.close()
        }
        if (!supervise(child)) {
          pipes.close()
          if (child.isAlive) {
            child.destroy()
            val _ = child.waitFor(grace, TimeUnit.NANOSECONDS)
          }
        }
      } catch {
        case e: InterruptedException =>
          interrupted = true
          fail(Failure.Communication(e))
        case NonFatal(t) => fail(Failure.Communication(t))
      } finally {
        // Closing channels interrupts pending reads and writes even if a
        // descendant still has a descriptor. Join before exposing a result.
        try pipes.close()
        catch { case NonFatal(t) => fail(Failure.Communication(t)) }
        if (child.isAlive) { val _ = child.destroyForcibly() }
        var joined = false
        while (!joined) {
          try {
            val _ = child.waitFor()
            workers.foreach(_.join())
            joined = true
          } catch {
            case e: InterruptedException =>
              interrupted = true
              fail(Failure.Communication(e))
          }
        }
        if (interrupted) Thread.currentThread().interrupt()
      }
      synchronized {
        failure match {
          case None =>
            prog_pure(
              Value.Tuple(VInt(child.exitValue()), bytes(out), bytes(err))
            )
          case Some(reason) =>
            val code =
              if (child.isAlive) VOption.none
              else VOption.some(VInt(child.exitValue()))
            val partial = Value.Tuple(code, bytes(out), bytes(err))
            prog_raise_error(SumValue(1, Value.Tuple(reason.value, partial)))
        }
      }
    }
  }
}
