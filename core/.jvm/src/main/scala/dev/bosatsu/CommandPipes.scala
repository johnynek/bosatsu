package dev.bosatsu

import java.io.{IOException, OutputStream}
import java.lang.Process as JProcess
import java.nio.channels.{Channels, FileChannel}
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.util.control.NonFatal

/** Closing a Process stream can block behind the operation we need to
  * cancel. Use interruptible FileChannels for runtime-owned transfers.
  * These are kernel pipes. Only their names exist in the private directory,
  * and those are removed as soon as both ends have been opened.
  */
private[bosatsu] object CommandPipes {
  import StandardOpenOption.{READ, WRITE}

  private def makePipes(paths: List[Path]): Unit = {
    // Never search a caller's or a child's PATH for a runtime helper.
    val utility = List("/usr/bin/mkfifo", "/bin/mkfifo")
      .find(p => Files.isExecutable(Path.of(p)))
      .getOrElse(throw new UnsupportedOperationException("mkfifo unavailable"))
    val args = utility :: "-m" :: "600" :: paths.map(_.toString)
    val builder = new ProcessBuilder(args*)
    builder.environment().clear()
    val helper = builder.start()
    try {
      if (helper.waitFor() != 0)
        throw new IOException("unable to create command pipes")
    } catch {
      case e: InterruptedException =>
        val _ = helper.destroyForcibly()
        val _ = helper.waitFor()
        Thread.currentThread().interrupt()
        throw new IOException("creating command pipes interrupted", e)
    }
  }

  private final class Setup(dir: Path) {
    private var opened = List.empty[FileChannel]

    def open(name: String, mode: StandardOpenOption): FileChannel = {
      val channel = FileChannel.open(dir.resolve(name), mode)
      opened = channel :: opened
      channel
    }

    def closeAll(): Unit =
      opened.foreach { channel =>
        try channel.close()
        catch { case _: IOException => () }
      }
  }

  private def start[A](builder: ProcessBuilder, capture: Boolean)(
      prepare: Setup => A
  ): (JProcess, A) = {
    val dir = Files.createTempDirectory("bosatsu-pipes-")
    val names = if (capture) List("in", "out", "err") else List("in")
    val paths = names.map(dir.resolve(_))
    val ends = new Setup(dir)
    val anchors = List.newBuilder[FileChannel]
    var launched = false
    try {
      makePipes(paths)
      // Hold each FIFO open in both directions during setup. Neither
      // ProcessBuilder nor the parent's channel open can wait for its peer.
      paths.foreach { path =>
        anchors += FileChannel.open(path, READ, WRITE)
      }
      val _ = builder.redirectInput(dir.resolve("in").toFile)
      if (capture) {
        val _ = builder.redirectOutput(dir.resolve("out").toFile)
        val _ = builder.redirectError(dir.resolve("err").toFile)
      }
      val parent = prepare(ends)
      val child = JvmCommands.startChild(builder)
      launched = true
      (child, parent)
    } finally {
      if (!launched) ends.closeAll()
      anchors.result().foreach { channel =>
        try channel.close()
        catch { case _: IOException => () }
      }
      // Cleanup must never reclassify a launched command as StartFailed.
      (paths :+ dir).foreach { path =>
        try { val _ = Files.deleteIfExists(path) }
        catch { case NonFatal(_) => () }
      }
    }
  }

  final case class CapturePipes(
      input: FileChannel,
      output: FileChannel,
      error: FileChannel
  ) {
    def close(): Unit =
      try input.close()
      finally {
        try output.close()
        finally error.close()
      }
  }

  def capture(builder: ProcessBuilder): (JProcess, CapturePipes) =
    start(builder, capture = true) { ends =>
      CapturePipes(
        ends.open("in", WRITE),
        ends.open("out", READ),
        ends.open("err", READ)
      )
    }

  def withBorrowedInput(builder: ProcessBuilder): (JProcess, OutputStream) = {
    val (child, channel) = start(builder, capture = false)(_.open("in", WRITE))
    // Descendants do not extend the lifetime of a borrowed file.
    val _ = child.onExit().thenRun(() => channel.close())
    (child, Channels.newOutputStream(channel))
  }
}
