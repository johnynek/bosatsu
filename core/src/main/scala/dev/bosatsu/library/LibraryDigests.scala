package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import cats.syntax.all._
import dev.bosatsu.Bytes
import dev.bosatsu.hashing.{Algo, HashValue, Hashed}

/** Both digests of one library artifact, taken over the same bytes.
  *
  * A descriptor may pin an artifact by BLAKE3, by SHA-256 or by both. A link
  * written while the artifact is at hand records both.
  */
final private[bosatsu] case class LibraryDigests(
    blake3: HashValue[Algo.Blake3],
    sha256: HashValue[Algo.Sha256]
) {
  def idents: List[String] = List(blake3.toIdent, sha256.toIdent)
}

private[bosatsu] object LibraryDigests {
  def ofBytes(bytes: Bytes): LibraryDigests =
    LibraryDigests(
      Algo.hash[Algo.Blake3](bytes),
      Algo.hash[Algo.Sha256](bytes)
    )

  /** The digests of the artifact `lib` was read from.
    *
    * A library's hash is taken over its file, and the file is the encoding of
    * the message, so encoding the message again gives the file's bytes back.
    * `lib.hash` proves that it did. When it does not match, those are not the
    * artifact's bytes and no digest is taken from them.
    */
  def ofLibrary[A](
      lib: Hashed[A, proto.Library]
  )(using algo: Algo[A]): Either[String, LibraryDigests] = {
    val bytes = Bytes.fromMessage(lib.arg)
    val again = algo.hash(bytes)
    if (again.hex == lib.hash.hex) Right(ofBytes(bytes))
    else
      Left(
        s"encoding the library again gives ${again.toIdent}, not its ${lib.hash.toIdent}"
      )
  }

  /** The hashes to record in a new link to `lib`: both digests when they can be
    * taken, otherwise only the hash it was read with.
    */
  def idents[A: Algo](lib: Hashed[A, proto.Library]): List[String] =
    ofLibrary(lib).fold(_ => lib.hash.toIdent :: Nil, _.idents)

  private def supportedPin(
      raw: String
  ): Either[String, Option[(String, String)]] = {
    val algorithm =
      if (raw.startsWith("blake3:") || raw == "blake3") then Some("blake3")
      else if (raw.startsWith("sha256:") || raw == "sha256") then Some("sha256")
      else None

    algorithm match {
      case None       => Right(None)
      case Some(name) =>
        Algo.parseIdent.parseAll(raw) match {
          case Right(parsed) => Right(Some(name -> parsed.value.hex))
          case Left(_)       => Left(s"malformed $name hash '$raw'")
        }
    }
  }

  /** Every BLAKE3 or SHA-256 pin must match and there must be at least one.
    * Pins of other kinds are skipped. `actual` gives the artifact's digest for
    * an algorithm name, or says why it is not known.
    */
  private def checkPinsWith(
      path: String,
      expectedHashes: List[String]
  )(actual: String => Either[String, String]): Either[String, Unit] = {
    val parsed = expectedHashes
      .traverse(supportedPin)
      .leftMap(error => s"$error for $path")
    parsed.flatMap { all =>
      val supported = all.flatten
      if (expectedHashes.isEmpty)
        Left(s"no expected hashes were supplied for $path")
      else if (supported.isEmpty)
        Left(s"no supported expected hashes were supplied for $path")
      else {
        supported.traverse_ { case (name, expected) =>
          actual(name)
            .leftMap(why => s"cannot check the $name pin for $path: $why")
            .flatMap { found =>
              Either.cond(
                expected == found,
                (),
                s"$name pin mismatch for $path: expected $expected, actual $found"
              )
            }
        }
      }
    }
  }

  def checkPins(
      path: String,
      expectedHashes: List[String],
      blake3: HashValue[Algo.Blake3],
      sha256: HashValue[Algo.Sha256]
  ): Either[String, Unit] =
    checkPinsWith(path, expectedHashes) { name =>
      Right(if (name == "blake3") blake3.hex else sha256.hex)
    }

  /** Check a loaded library against the hashes a descriptor declares for it. A
    * pin of the algorithm the library was read with is compared with that hash.
    * A pin of the other algorithm needs the artifact's bytes, which
    * [[ofLibrary]] recovers.
    */
  def checkPins[A](
      path: String,
      expectedHashes: List[String],
      lib: Hashed[A, proto.Library]
  )(using algo: Algo[A]): Either[String, Unit] = {
    lazy val digests = ofLibrary(lib)
    checkPinsWith(path, expectedHashes) { name =>
      if (name == algo.name) Right(lib.hash.hex)
      else
        digests.map(d => if (name == "blake3") d.blake3.hex else d.sha256.hex)
    }
  }
}
