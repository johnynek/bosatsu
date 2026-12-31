package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.data.NonEmptyList
import cats.syntax.all._
import dev.bosatsu.Bytes
import dev.bosatsu.hashing.{Algo, HashValue, Hashed}

/** Why the digests of a library could not be taken, or why an artifact is not
  * the one its declared hashes pin. `path` names the artifact in the message.
  */
private[bosatsu] enum LibraryDigestError derives CanEqual {

  /** Encoding the library again does not give the hash it was read with, so the
    * bytes of its artifact are not known.
    */
  case NotArtifactBytes(
      readWith: Algo.WithAlgo[HashValue],
      encoded: Algo.WithAlgo[HashValue]
  )

  /** No hash is declared for the artifact. */
  case NoPins(path: String)

  /** Hashes are declared, but none of a kind that is checked. */
  case NoSupportedPins(path: String)

  /** A declared hash names a kind that is checked and is not a hash of it. */
  case MalformedPin(path: String, kind: LibraryDigests.PinKind, raw: String)

  /** The artifact's digest of `kind` is not the declared one. */
  case PinMismatch(
      path: String,
      kind: LibraryDigests.PinKind,
      expectedHex: String,
      actualHex: String
  )

  /** A pin of `kind` cannot be compared, because the artifact's digest of that
    * kind is not known.
    */
  case UncheckedPin(
      path: String,
      kind: LibraryDigests.PinKind,
      why: LibraryDigestError
  )

  def message: String =
    this match {
      case NotArtifactBytes(readWith, encoded) =>
        s"encoding the library again gives ${encoded.toIdent}, not its ${readWith.toIdent}"
      case NoPins(path) =>
        s"no expected hashes were supplied for $path"
      case NoSupportedPins(path) =>
        s"no supported expected hashes were supplied for $path"
      case MalformedPin(path, kind, raw) =>
        s"malformed ${kind.name} hash '$raw' for $path"
      case PinMismatch(path, kind, expectedHex, actualHex) =>
        s"${kind.name} pin mismatch for $path: expected $expectedHex, actual $actualHex"
      case UncheckedPin(path, kind, why) =>
        s"cannot check the ${kind.name} pin for $path: ${why.message}"
    }
}

/** Both digests of one library artifact, taken over the same bytes.
  *
  * A descriptor may pin an artifact by BLAKE3, by SHA-256 or by both. A link
  * written while the artifact is at hand records both.
  */
final private[bosatsu] case class LibraryDigests(
    blake3: HashValue[Algo.Blake3],
    sha256: HashValue[Algo.Sha256]
) {

  /** Both digests as pins: BLAKE3, then SHA-256. */
  def hashes: NonEmptyList[Algo.WithAlgo[HashValue]] =
    NonEmptyList.of[Algo.WithAlgo[HashValue]](
      Algo.WithAlgo(Algo.blake3Algo, blake3),
      Algo.WithAlgo(Algo.sha256Algo, sha256)
    )

  def idents: List[String] = hashes.toList.map(_.toIdent)

  private def hex(kind: LibraryDigests.PinKind): String =
    kind match {
      case LibraryDigests.PinKind.Blake3 => blake3.hex
      case LibraryDigests.PinKind.Sha256 => sha256.hex
    }
}

private[bosatsu] object LibraryDigests {

  /** The kinds of pin that are checked. */
  enum PinKind(val name: String) derives CanEqual {
    case Blake3 extends PinKind(Algo.blake3Algo.name)
    case Sha256 extends PinKind(Algo.sha256Algo.name)
  }

  def ofBytes(bytes: Bytes): LibraryDigests =
    LibraryDigests(
      Algo.hash[Algo.Blake3](bytes),
      Algo.hash[Algo.Sha256](bytes)
    )

  /** The bytes of the artifact `lib` was read from.
    *
    * A library's hash is taken over its file, and the file is the encoding of
    * the message, so encoding the message again gives the file's bytes back.
    * `lib.hash` proves that it did. When it does not match, those are not the
    * artifact's bytes and they are not returned.
    */
  def artifactBytes[A](
      lib: Hashed[A, proto.Library]
  )(using algo: Algo[A]): Either[LibraryDigestError, Bytes] = {
    val bytes = Bytes.fromMessage(lib.arg)
    val encoded = algo.hash(bytes)
    if (encoded.hex == lib.hash.hex) Right(bytes)
    else
      Left(
        LibraryDigestError.NotArtifactBytes(
          readWith = Algo.WithAlgo(algo, lib.hash),
          encoded = Algo.WithAlgo(algo, encoded)
        )
      )
  }

  /** The digests of the artifact `lib` was read from, when its bytes can be
    * recovered.
    */
  def ofLibrary[A: Algo](
      lib: Hashed[A, proto.Library]
  ): Either[LibraryDigestError, LibraryDigests] =
    artifactBytes(lib).map(ofBytes)

  /** The hashes to record in a new link to `lib`: both digests when they can be
    * taken, otherwise only the hash it was read with.
    */
  def idents[A: Algo](lib: Hashed[A, proto.Library]): List[String] =
    idents(lib, ofLibrary(lib))

  /** As [[idents]], for a caller that has already asked [[ofLibrary]]. */
  def idents[A: Algo](
      lib: Hashed[A, proto.Library],
      digests: Either[LibraryDigestError, LibraryDigests]
  ): List[String] =
    digests.fold(_ => lib.hash.toIdent :: Nil, _.idents)

  /** The kind and hex of a pin, or None for a pin of a kind that is not
    * checked. A pin that names a checked kind must be well formed.
    */
  private def supportedPin(
      path: String,
      raw: String
  ): Either[LibraryDigestError, Option[(PinKind, String)]] =
    PinKind.values
      .find(kind => raw.startsWith(s"${kind.name}:") || raw == kind.name)
      .traverse { kind =>
        Algo.parseIdent.parseAll(raw) match {
          case Right(parsed) => Right(kind -> parsed.value.hex)
          case Left(_)       =>
            Left(LibraryDigestError.MalformedPin(path, kind, raw))
        }
      }

  /** Every BLAKE3 or SHA-256 pin must match and there must be at least one.
    * Pins of other kinds are skipped. `actual` gives the artifact's digest of a
    * kind, or says why it is not known.
    */
  private def checkPinsWith(
      path: String,
      expectedHashes: List[String]
  )(
      actual: PinKind => Either[LibraryDigestError, String]
  ): Either[LibraryDigestError, Unit] =
    expectedHashes.traverse(supportedPin(path, _)).flatMap { all =>
      val supported = all.flatten
      if (expectedHashes.isEmpty) Left(LibraryDigestError.NoPins(path))
      else if (supported.isEmpty)
        Left(LibraryDigestError.NoSupportedPins(path))
      else {
        supported.traverse_ { case (kind, expected) =>
          actual(kind)
            .leftMap(LibraryDigestError.UncheckedPin(path, kind, _))
            .flatMap { found =>
              Either.cond(
                expected == found,
                (),
                LibraryDigestError.PinMismatch(path, kind, expected, found)
              )
            }
        }
      }
    }

  def checkPins(
      path: String,
      expectedHashes: List[String],
      blake3: HashValue[Algo.Blake3],
      sha256: HashValue[Algo.Sha256]
  ): Either[LibraryDigestError, Unit] = {
    val digests = LibraryDigests(blake3, sha256)
    checkPinsWith(path, expectedHashes)(kind => Right(digests.hex(kind)))
  }

  /** Check a loaded library against the hashes a descriptor declares for it. A
    * pin of the algorithm the library was read with is compared with that hash.
    * A pin of the other algorithm needs the artifact's bytes, which
    * [[ofLibrary]] recovers.
    */
  def checkPins[A: Algo](
      path: String,
      expectedHashes: List[String],
      lib: Hashed[A, proto.Library]
  ): Either[LibraryDigestError, Unit] = {
    // Taking the digests encodes and hashes the whole library, so it waits
    // for a pin that needs them.
    lazy val digests = ofLibrary(lib)
    checkLibraryPins(path, expectedHashes, lib, digests)
  }

  /** As [[checkPins]], for a caller that has already asked [[ofLibrary]]. */
  def checkPins[A: Algo](
      path: String,
      expectedHashes: List[String],
      lib: Hashed[A, proto.Library],
      digests: Either[LibraryDigestError, LibraryDigests]
  ): Either[LibraryDigestError, Unit] =
    checkLibraryPins(path, expectedHashes, lib, digests)

  private def checkLibraryPins[A](
      path: String,
      expectedHashes: List[String],
      lib: Hashed[A, proto.Library],
      digests: => Either[LibraryDigestError, LibraryDigests]
  )(using algo: Algo[A]): Either[LibraryDigestError, Unit] =
    checkPinsWith(path, expectedHashes) { kind =>
      if (kind.name == algo.name) Right(lib.hash.hex)
      else digests.map(_.hex(kind))
    }
}
