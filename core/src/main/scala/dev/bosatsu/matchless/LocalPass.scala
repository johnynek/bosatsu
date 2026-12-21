package dev.bosatsu.matchless

private[bosatsu] enum LocalPass(val cliName: String) derives CanEqual {
  case HoistInvariantLoopLets extends LocalPass("hoist-invariant-loop-lets")
  case ReuseConstructors extends LocalPass("reuse-constructors")
}
private[bosatsu] object LocalPass {
  val ordered: List[LocalPass] = values.toList
  val defaultSet: Set[LocalPass] = ordered.toSet

  def fromCliName(name: String): Option[LocalPass] =
    ordered.find(_.cliName == name)
}
