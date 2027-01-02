package dev.bosatsu.jsui

import dev.bosatsu.{MemoryMain, PackageName}
import scala.concurrent.duration.FiniteDuration

/** Everything that can happen to the page. */
enum Action derives CanEqual {

  /** The text of the package in front changed. */
  case CodeEntered(text: String)
  case SelectPackage(name: PackageName)

  /** File the package in front under the name its `package` line gives. */
  case RenameToDeclared
  case SwitchBranch(name: BranchName)
  case OpenPrompt(prompt: State.Prompt)

  /** The page has drawn the open prompt's text box. */
  case PromptShown
  case PromptEdited(text: String)
  case PromptSubmitted
  case PromptCancelled
  case Run(cmd: Cmd)
  case CmdCompleted(
      cmd: Cmd,
      result: Compiler.Result,
      duration: FiniteDuration,
      fileSystem: MemoryMain.State
  )

  /** A save did not happen; `detail` is what the browser said. */
  case StorageFailed(detail: String)

  /** Another page wrote to the playground's storage. */
  case StorageChangedElsewhere

  /** Write every branch again. */
  case SaveAll
  case NoticeDismissed
}
