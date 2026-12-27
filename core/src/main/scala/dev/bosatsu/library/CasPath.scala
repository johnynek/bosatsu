package dev.bosatsu.library

import dev.bosatsu.PlatformIO
import dev.bosatsu.hashing.{Algo, HashValue}

/** Where a content-addressed store keeps the object with a given hash. */
private[bosatsu] object CasPath {

  /** `<algorithm>/<first two hex digits>/<the rest>` under `casDir`. */
  def of[F[_], P](
      platform: PlatformIO[F, P],
      casDir: P,
      hash: Algo.WithAlgo[HashValue]
  ): P =
    platform.resolve(
      casDir,
      hash.algo.name :: hash.value.hex.take(2) :: hash.value.hex.drop(2) :: Nil
    )
}
