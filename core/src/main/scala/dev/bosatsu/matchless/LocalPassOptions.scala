package dev.bosatsu.matchless

private[bosatsu] final case class LocalPassOptions(enabled: Set[LocalPass]) {
  def enables(pass: LocalPass): Boolean =
    enabled(pass)

  def enabledPasses: List[LocalPass] =
    LocalPass.ordered.filter(enabled)
}
private[bosatsu] object LocalPassOptions {
  val Default: LocalPassOptions =
    LocalPassOptions(LocalPass.defaultSet)
  val None: LocalPassOptions =
    LocalPassOptions(Set.empty)
}
