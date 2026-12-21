package dev.bosatsu.matchless

enum LocalPass(val cliName: String) derives CanEqual {
  case HoistInvariantLoopLets extends LocalPass("hoist-invariant-loop-lets")
  case ReuseConstructors extends LocalPass("reuse-constructors")
}
object LocalPass {
  val ordered: List[LocalPass] = values.toList
  val defaultSet: Set[LocalPass] = ordered.toSet

  def fromCliName(name: String): Option[LocalPass] =
    ordered.find(_.cliName == name)
}
