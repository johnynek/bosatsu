package dev.bosatsu

private[bosatsu] object PrecompiledPredef {
  def load(mode: CompileOptions.Mode): Package.Compiled =
    Package.toCompiled(PackageMap.predefInferredForMode(mode))
}
