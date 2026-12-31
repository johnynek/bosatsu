package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import dev.bosatsu.Bytes
import dev.bosatsu.hashing.{Algo, HashValue, Hashed}
import dev.bosatsu.library.LibraryDigests.PinKind

class LibraryDigestsTest extends munit.FunSuite {
  private val lib = proto.Library(
    name = "demo",
    descriptor =
      Some(proto.LibDescriptor(version = Some(Version(1, 2, 3).toProto)))
  )
  private val bytes = Bytes.fromMessage(lib)
  private val blake3 = Algo.hash[Algo.Blake3](bytes)
  private val sha256 = Algo.hash[Algo.Sha256](bytes)
  private val both = LibraryDigests(blake3, sha256)
  // as read from a file: the hash is the hash of the library's bytes
  private val read = Hashed(blake3, lib)
  private val wrong = "0" * 64
  // a hash that is not the hash of the library's bytes
  private val unproven = Hashed(HashValue[Algo.Blake3](wrong), lib)

  test("a loaded library gives both digests of its file") {
    assertEquals(LibraryDigests.ofBytes(bytes), both)
    assertEquals(LibraryDigests.ofLibrary(read), Right(both))
    // whichever hash it was read with
    assertEquals(LibraryDigests.ofLibrary(Hashed(sha256, lib)), Right(both))
    assertEquals(
      LibraryDigests.idents(read),
      List(blake3.toIdent, sha256.toIdent)
    )
  }

  // why the digests of `unproven` cannot be taken
  private val notArtifactBytes = LibraryDigestError.NotArtifactBytes(
    readWith = Algo.WithAlgo(unproven.hash),
    encoded = Algo.WithAlgo(blake3)
  )

  test("no digest is taken when the hash is not the hash of the encoding") {
    assertEquals(LibraryDigests.ofLibrary(unproven), Left(notArtifactBytes))
    assertEquals(LibraryDigests.artifactBytes(unproven), Left(notArtifactBytes))
    assertEquals(LibraryDigests.idents(unproven), List(s"blake3:$wrong"))
  }

  test("a library is accepted by either hash, and every pin given must hold") {
    def check(pins: String*): Either[LibraryDigestError, Unit] =
      LibraryDigests.checkPins("demo", pins.toList, read)

    assertEquals(check(blake3.toIdent), Right(()))
    assertEquals(check(sha256.toIdent), Right(()))
    assertEquals(check(blake3.toIdent, sha256.toIdent), Right(()))
    // a pin of a kind that is not checked does not count either way
    assertEquals(check(sha256.toIdent, "other:123"), Right(()))

    assertEquals(
      check(blake3.toIdent, s"sha256:$wrong"),
      Left(
        LibraryDigestError.PinMismatch(
          "demo",
          PinKind.Sha256,
          wrong,
          sha256.hex
        )
      )
    )
    assertEquals(
      check(s"blake3:$wrong", sha256.toIdent),
      Left(
        LibraryDigestError.PinMismatch(
          "demo",
          PinKind.Blake3,
          wrong,
          blake3.hex
        )
      )
    )
    assertEquals(check(), Left(LibraryDigestError.NoPins("demo")))
    assertEquals(
      check("other:123"),
      Left(LibraryDigestError.NoSupportedPins("demo"))
    )
    assertEquals(
      check(blake3.toIdent, "sha256:abc"),
      Left(
        LibraryDigestError.MalformedPin("demo", PinKind.Sha256, "sha256:abc")
      )
    )
    // the same check on digests that are already at hand
    assertEquals(
      LibraryDigests.checkPins("demo", List(s"sha256:$wrong"), blake3, sha256),
      Left(
        LibraryDigestError.PinMismatch(
          "demo",
          PinKind.Sha256,
          wrong,
          sha256.hex
        )
      )
    )
  }

  test(
    "a pin of the other algorithm is refused when the bytes cannot be recovered"
  ) {
    assertEquals(
      LibraryDigests.checkPins("demo", List(s"blake3:$wrong"), unproven),
      Right(())
    )
    assertEquals(
      LibraryDigests.checkPins("demo", List(sha256.toIdent), unproven),
      Left(
        LibraryDigestError.UncheckedPin(
          "demo",
          PinKind.Sha256,
          notArtifactBytes
        )
      )
    )
  }

  test("each error says what was wrong with which artifact") {
    val messages = List[(LibraryDigestError, String)](
      notArtifactBytes ->
        s"encoding the library again gives ${blake3.toIdent}, not its blake3:$wrong",
      LibraryDigestError.NoPins("demo") ->
        "no expected hashes were supplied for demo",
      LibraryDigestError.NoSupportedPins("demo") ->
        "no supported expected hashes were supplied for demo",
      LibraryDigestError.MalformedPin("demo", PinKind.Sha256, "sha256:abc") ->
        "malformed sha256 hash 'sha256:abc' for demo",
      LibraryDigestError
        .PinMismatch("demo", PinKind.Blake3, wrong, blake3.hex) ->
        s"blake3 pin mismatch for demo: expected $wrong, actual ${blake3.hex}",
      LibraryDigestError
        .UncheckedPin("demo", PinKind.Sha256, notArtifactBytes) ->
        s"cannot check the sha256 pin for demo: encoding the library again gives ${blake3.toIdent}, not its blake3:$wrong"
    )
    messages.foreach { case (error, message) =>
      assertEquals(error.message, message)
    }
  }
}
