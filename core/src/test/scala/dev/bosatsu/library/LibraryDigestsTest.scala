package dev.bosatsu.library

import _root_.bosatsu.{TypedAst => proto}
import dev.bosatsu.Bytes
import dev.bosatsu.hashing.{Algo, HashValue, Hashed}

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

  test("no digest is taken when the hash is not the hash of the encoding") {
    assert(LibraryDigests.ofLibrary(unproven).isLeft)
    assertEquals(LibraryDigests.idents(unproven), List(s"blake3:$wrong"))
  }

  test("a library is accepted by either hash, and every pin given must hold") {
    def check(pins: String*): Either[String, Unit] =
      LibraryDigests.checkPins("demo", pins.toList, read)
    def refused(expected: String, pins: String*): Unit =
      check(pins*) match {
        case Right(_)  => fail(s"expected $pins to be refused")
        case Left(why) => assert(why.contains(expected), why)
      }

    assertEquals(check(blake3.toIdent), Right(()))
    assertEquals(check(sha256.toIdent), Right(()))
    assertEquals(check(blake3.toIdent, sha256.toIdent), Right(()))
    // a pin of a kind that is not checked does not count either way
    assertEquals(check(sha256.toIdent, "other:123"), Right(()))

    refused("sha256 pin mismatch", blake3.toIdent, s"sha256:$wrong")
    refused("blake3 pin mismatch", s"blake3:$wrong", sha256.toIdent)
    refused("no expected hashes")
    refused("no supported expected hashes", "other:123")
    refused("malformed sha256 hash", blake3.toIdent, "sha256:abc")
  }

  test(
    "a pin of the other algorithm is refused when the bytes cannot be recovered"
  ) {
    assertEquals(
      LibraryDigests.checkPins("demo", List(s"blake3:$wrong"), unproven),
      Right(())
    )
    LibraryDigests.checkPins("demo", List(sha256.toIdent), unproven) match {
      case Right(_)  => fail("a pin that cannot be checked must not pass")
      case Left(why) =>
        assert(why.contains("cannot check the sha256 pin"), why)
    }
  }
}
