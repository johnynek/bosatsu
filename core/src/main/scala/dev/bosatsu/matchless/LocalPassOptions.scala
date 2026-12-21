package dev.bosatsu.matchless

final case class LocalPassOptions(enabled: Set[LocalPass]) {
  def enables(pass: LocalPass): Boolean =
    enabled(pass)

  def enabledPasses: List[LocalPass] =
    LocalPass.ordered.filter(enabled)
}
object LocalPassOptions {
  val Default: LocalPassOptions =
    LocalPassOptions(LocalPass.defaultSet)
  val None: LocalPassOptions =
    LocalPassOptions(Set.empty)
}
