package dev.bosatsu

import java.util.concurrent.{FutureTask, TimeUnit}

// Runs a test body on a thread with a 1 MiB stack, so that code recursing
// once per element of a long input fails.
object SmallStack {
  def run(threadName: String)(body: => Unit): Unit = {
    val task = new FutureTask[Unit](() => body)
    val thread = new Thread(null, task, threadName, 1024L * 1024L)
    thread.setDaemon(true)
    thread.start()
    task.get(110, TimeUnit.SECONDS)
  }
}
