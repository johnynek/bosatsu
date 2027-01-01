package dev.bosatsu

final case class CompileOptions(
    typedPasses: Set[CompileOptions.TypedPass],
    mode: CompileOptions.Mode,
    retainedEntries: List[EntryPoints]
) {
  // A CLI override changes what we emit. A library's declared entry points
  // are still uses for lint and dead code elimination, even with --no-tests.
  def retaining(entries: EntryPoints): CompileOptions =
    if (entries.mainTypes.isEmpty && entries.configuredTestTypes.forall(_.isEmpty)) this
    else if (retainedEntries.contains(entries)) this
    else copy(retainedEntries = entries :: retainedEntries)

  // An entry may name an alias outside the import graph of a candidate
  // package. In that case CompilerApi runs unused-let lint and pruning
  // after all root types are available, including on a cache hit.
  def deferUnused: Boolean = retainedEntries.nonEmpty

  def optimize: Boolean =
    typedPasses.nonEmpty

  def enables(pass: CompileOptions.TypedPass): Boolean =
    typedPasses(pass)

  def enabledTypedPasses: List[CompileOptions.TypedPass] =
    CompileOptions.TypedPass.ordered.filter(typedPasses)
}

object CompileOptions {
  enum Mode derives CanEqual {
    case Emit, TypeCheckOnly
  }

  enum TypedPass(val cliName: String) derives CanEqual {
    case LoopRecurLowering extends TypedPass("loop-recur-lowering")
    case Normalize extends TypedPass("normalize")
    case DiscardUnused extends TypedPass("discard-unused")
  }
  object TypedPass {
    val ordered: List[TypedPass] = values.toList
    val defaultSet: Set[TypedPass] = ordered.toSet

    def fromCliName(name: String): Option[TypedPass] =
      ordered.find(_.cliName == name)
  }

  def fromDisabledTypedPasses(
      disabled: Set[TypedPass],
      mode: Mode
  ): CompileOptions =
    CompileOptions(TypedPass.defaultSet -- disabled, mode, Nil)

  val Default: CompileOptions =
    CompileOptions(TypedPass.defaultSet, Mode.Emit, Nil)
  val NoOptimize: CompileOptions =
    CompileOptions(Set.empty, Mode.Emit, Nil)
  val TypeCheckOnly: CompileOptions =
    CompileOptions(Set.empty, Mode.TypeCheckOnly, Nil)
}
