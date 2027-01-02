package dev.bosatsu.jsui

/** The elements the page asks the browser for by id. */
enum ElementId(val id: String) derives CanEqual {
  case BranchSelect extends ElementId("branch-select")
  case PromptInput extends ElementId("prompt-input")
}
