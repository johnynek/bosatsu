package dev.bosatsu.jsui

/** What the compiler can be asked to do with a project. */
enum Cmd derives CanEqual {
  case Eval
  case Json
  case Yaml
  case Test
  case Inspect(what: Inspection)
}
