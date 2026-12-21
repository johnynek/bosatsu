package dev.bosatsu.matchless

import dev.bosatsu.Identifier.Constructor
import dev.bosatsu.rankn.DataRepr
import dev.bosatsu.PackageName

// A constructor a pattern names, with its data representation. Lowering a
// match resolves each pattern constructor once, so the pattern compilers
// read the representation instead of looking it up again.
private[bosatsu] final case class ResolvedCons(
    pack: PackageName,
    cons: Constructor,
    repr: DataRepr.Struct | DataRepr.Enum | DataRepr.Nat
) derives CanEqual
