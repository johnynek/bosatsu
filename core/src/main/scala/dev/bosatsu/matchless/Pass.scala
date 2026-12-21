package dev.bosatsu.matchless

private[bosatsu] enum Pass(val cliName: String) derives CanEqual {
  case HoistInvariantLoopLets extends Pass("hoist-invariant-loop-lets")
  case ReuseConstructors extends Pass("reuse-constructors")
  case GlobalInlining extends Pass("global-inlining")
}
private[bosatsu] object Pass {
  val ordered: List[Pass] = values.toList
  val defaultSet: Set[Pass] = ordered.toSet

  def fromCliName(name: String): Option[Pass] =
    ordered.find(_.cliName == name)
}
