package dev.bosatsu.jsui

import cats.data.NonEmptyList
import dev.bosatsu.MemoryMain

/** What the page asks of the world. [[Update]] only names these; the store
  * carries them out.
  */
enum Effect derives CanEqual {

  /** One change to what is saved, as [[Storage.commit]] makes it: a write that
    * fails stops the ones after it, and is answered with
    * [[Action.StorageFailed]].
    */
  case Save(writes: NonEmptyList[Storage.Write])

  /** Put the keyboard in an element the page has drawn. */
  case Focus(element: ElementId)

  /** Answered with [[Action.CmdCompleted]]. */
  case RunCommand(cmd: Cmd, project: Project, fileSystem: MemoryMain.State)
}
