package dev.bosatsu.matchless

private[bosatsu] final case class PassOptions(enabled: Set[Pass]) {
  def enables(pass: Pass): Boolean =
    enabled(pass)

  def enabledPasses: List[Pass] =
    Pass.ordered.filter(enabled)

  def localPassOptions: LocalPassOptions =
    LocalPassOptions(
      enabled.collect {
        case Pass.HoistInvariantLoopLets =>
          LocalPass.HoistInvariantLoopLets
        case Pass.ReuseConstructors      =>
          LocalPass.ReuseConstructors
      }
    )

  def enableGlobalInlining: Boolean =
    enables(Pass.GlobalInlining)
}
private[bosatsu] object PassOptions {
  val Default: PassOptions =
    PassOptions(Pass.defaultSet)
}
