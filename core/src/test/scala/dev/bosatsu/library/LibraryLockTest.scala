package dev.bosatsu.library

import cats.data.NonEmptyList
import dev.bosatsu.Json
import dev.bosatsu.hashing.{Algo, HashValue}
import org.scalacheck.{Gen, Prop}
import scala.collection.immutable.SortedMap

class LibraryLockTest extends munit.ScalaCheckSuite {

  /** `/libraries/dep_1/uris[0]`, and nothing for the whole file. */
  private def pathText(path: Json.Path): String =
    path match {
      case Json.Path.Root           => ""
      case Json.Path.Key(of, key)   => s"${pathText(of)}/$key"
      case Json.Path.Index(of, idx) => s"${pathText(of)}[$idx]"
    }

  private def read[A](reader: Json.Reader[A], text: String): Either[String, A] =
    Json.parserFile.parseAll(text) match {
      case Left(error) => fail(s"not JSON: $error")
      case Right(json) =>
        reader.read(Json.Path.Root, json).left.map { case (reason, _, path) =>
          s"${pathText(path)}: $reason"
        }
    }

  private val zeroSha256: Algo.WithAlgo[HashValue] =
    Algo.WithAlgo(Algo.sha256Algo, HashValue[Algo.Sha256]("0" * 64))

  private val genHex: Gen[String] =
    Gen.listOfN(64, Gen.oneOf("0123456789abcdef")).map(_.mkString)

  private val genDigests: Gen[LibraryDigests] =
    for {
      blake3 <- genHex
      sha256 <- genHex
    } yield LibraryDigests(
      HashValue[Algo.Blake3](blake3),
      HashValue[Algo.Sha256](sha256)
    )

  private val genName: Gen[Name] =
    Gen.oneOf("a", "b", "c", "lib_1", "core_alpha").map(Name(_))

  private val genVersion: Gen[Version] =
    for {
      major <- Gen.choose(0, 3)
      minor <- Gen.choose(1, 4)
      patch <- Gen.choose(0, 2)
    } yield Version(major, minor, patch)

  private val genUris: Gen[List[String]] =
    Gen
      .listOf(
        Gen.oneOf(
          "https://example.com/a",
          "https://mirror.example/b",
          "file:///tmp/c"
        )
      )
      .map(_.distinct)

  private def genStandIns(version: Version): Gen[List[LockStandIn]] =
    Gen.oneOf(
      Nil,
      List(
        LockStandIn(
          Version(version.major, 0L, version.patch),
          StandInEvidence.History
        )
      )
    )

  private val genLock: Gen[LibraryLock] =
    for {
      identities <- Gen.listOf(Gen.zip(genName, genVersion))
      keyed = identities
        .map(identity => LockKey.of(identity) -> identity)
        .to(SortedMap)
      core <- Gen.option(
        for {
          version <- genVersion
          digests <- genDigests
          standsInFor <- genStandIns(version)
        } yield LockedCore(
          Name("toolchain_core"),
          version,
          digests,
          standsInFor
        )
      )
      edgeKeys = keyed.keys.toList ::: core.toList.map(_.key)
      libraries <- keyed.toList.traverse { case (key, (name, version)) =>
        for {
          digests <- genDigests
          uris <- genUris
          exports <- Gen.someOf(edgeKeys)
          deps <- Gen.someOf(edgeKeys)
          standsInFor <- genStandIns(version)
        } yield key -> LockedLibrary(
          name,
          version,
          digests,
          uris,
          exports.toList.sorted,
          deps.toList.sorted,
          standsInFor
        )
      }
      wanted <- Gen
        .someOf(keyed.toList)
        .flatMap(_.toList.traverse { case (key, (name, version)) =>
          for {
            uris <- genUris
            hashes <- Gen.oneOf(Nil, List(zeroSha256))
          } yield key -> WantedLibrary(
            name,
            version,
            NonEmptyList("https://example.com/w", uris),
            hashes
          )
        })
    } yield LibraryLock(wanted.to(SortedMap), core, libraries.to(SortedMap))

  extension [A](values: List[A])
    private def traverse[B](fn: A => Gen[B]): Gen[List[B]] =
      values.foldRight(Gen.const(List.empty[B])) { (value, rest) =>
        for {
          head <- fn(value)
          tail <- rest
        } yield head :: tail
      }

  property("a lock reads back as what was written") {
    Prop.forAll(genLock) { lock =>
      assertEquals(read(LibraryLock.lockReader, lock.render), Right(lock))
      // Writing is a function of the lock alone.
      assertEquals(lock.render, lock.copy().render)
      assert(lock.render.endsWith("}\n"), lock.render)
    }
  }

  private val digests = LibraryDigests(
    HashValue[Algo.Blake3]("b" * 64),
    HashValue[Algo.Sha256]("5" * 64)
  )

  private val lock = LibraryLock(
    SortedMap(
      LockKey(Name("user"), 1) -> WantedLibrary(
        Name("user"),
        Version(1, 0, 0),
        NonEmptyList.of("https://example.com/user"),
        Nil
      )
    ),
    Some(
      LockedCore(
        Name("core_alpha"),
        Version(10, 1, 0),
        digests,
        List(LockStandIn(Version(10, 0, 0), StandInEvidence.History))
      )
    ),
    SortedMap(
      LockKey(Name("user"), 1) -> LockedLibrary(
        Name("user"),
        Version(1, 0, 0),
        digests,
        List("https://example.com/user"),
        List(LockKey(Name("dep"), 1)),
        List(LockKey(Name("core_alpha"), 10)),
        Nil
      ),
      LockKey(Name("dep"), 1) -> LockedLibrary(
        Name("dep"),
        Version(1, 1, 0),
        digests,
        List("https://example.com/dep"),
        Nil,
        Nil,
        List(LockStandIn(Version(1, 0, 0), StandInEvidence.History))
      )
    )
  )

  test("the file lists entries by key and names no time, machine or path") {
    assertEquals(
      lock.render,
      s"""{
         |  "schema_version": 1,
         |  "wanted": {
         |    "user_1": {
         |      "name": "user",
         |      "version": "1.0.0",
         |      "uris": [
         |        "https://example.com/user"
         |      ],
         |      "hashes": []
         |    }
         |  },
         |  "core": {
         |    "key": "core_alpha_10",
         |    "name": "core_alpha",
         |    "version": "10.1.0",
         |    "sha256": "${"5" * 64}",
         |    "blake3": "${"b" * 64}",
         |    "stands_in_for": [
         |      {
         |        "version": "10.0.0",
         |        "evidence": "history"
         |      }
         |    ]
         |  },
         |  "libraries": {
         |    "dep_1": {
         |      "name": "dep",
         |      "version": "1.1.0",
         |      "sha256": "${"5" * 64}",
         |      "blake3": "${"b" * 64}",
         |      "uris": [
         |        "https://example.com/dep"
         |      ],
         |      "exports": [],
         |      "deps": [],
         |      "stands_in_for": [
         |        {
         |          "version": "1.0.0",
         |          "evidence": "history"
         |        }
         |      ]
         |    },
         |    "user_1": {
         |      "name": "user",
         |      "version": "1.0.0",
         |      "sha256": "${"5" * 64}",
         |      "blake3": "${"b" * 64}",
         |      "uris": [
         |        "https://example.com/user"
         |      ],
         |      "exports": [
         |        "dep_1"
         |      ],
         |      "deps": [
         |        "core_alpha_10"
         |      ],
         |      "stands_in_for": []
         |    }
         |  }
         |}
         |""".stripMargin
    )
    assert(!lock.copy(core = None).render.contains("\"core\""))
  }

  /** The lock's text with one piece replaced, read again. */
  private def altered(from: String, to: String): Either[String, LibraryLock] = {
    val text = lock.render
    assert(text.contains(from), from)
    read(LibraryLock.lockReader, text.replace(from, to))
  }

  test("a lock that does not hold together is not read") {
    assertEquals(
      altered("\"dep_1\": {", "\"dep_2\": {"),
      Left("/libraries/dep_2: entry 'dep_2' holds dep_1")
    )
    assertEquals(
      altered("        \"dep_1\"\n", "        \"gone_1\"\n"),
      Left(
        "/libraries/user_1/exports: user_1 names 'gone_1', which this lock does not hold"
      )
    )
    assertEquals(
      altered("        \"core_alpha_10\"\n", "        \"core_alpha_9\"\n"),
      Left(
        "/libraries/user_1/deps: user_1 names 'core_alpha_9', which this lock does not hold"
      )
    )
    assertEquals(
      altered("\"key\": \"core_alpha_10\"", "\"key\": \"core_alpha_9\""),
      Left("/core/key: the core's key is core_alpha_10")
    )
    assertEquals(
      altered(
        "          \"evidence\": \"history\"",
        "          \"evidence\": \"hope\""
      ),
      Left(
        "/libraries/dep_1/stands_in_for[0]/evidence: unknown evidence 'hope', expected one of: history"
      )
    )
    assertEquals(
      altered(
        "          \"version\": \"1.0.0\",",
        "          \"version\": \"2.0.0\","
      ),
      Left(
        "/libraries/dep_1/stands_in_for: dep 1.1.0 cannot stand in for 2.0.0: a release stands " +
          "in only for older releases of its major version"
      )
    )
    assertEquals(
      altered(
        s"\n    \"blake3\": \"${"b" * 64}\"",
        s"\n    \"blake3\": \"${"B" * 64}\""
      ),
      Left("/core/blake3: expected 64 lowercase hex digits")
    )
    assertEquals(
      altered(s"\n    \"sha256\": \"${"5" * 64}\"", "\n    \"sha256\": \"55\""),
      Left("/core/sha256: expected 64 lowercase hex digits")
    )
    assertEquals(
      altered("\"schema_version\": 1", "\"schema_version\": 2"),
      Left("/schema_version: unsupported schema version 2, expected 1")
    )
    assertEquals(
      altered("\"schema_version\": 1,", "\"schema_version\": 1, \"extra\": 1,"),
      Left(": unknown library lock fields: extra")
    )
    assertEquals(
      read(
        LibraryLock.lockReader,
        """{"schema_version": 1, "wanted": {}, "libraries": []}"""
      ),
      Left("/libraries: expected an object of libraries")
    )
    // Two entries under one key cannot both be the release for it.
    val twice = lock.render.replace(
      "\"user_1\": {\n      \"name\": \"user\",\n      \"version\": \"1.0.0\",\n      \"sha256\"",
      "\"dep_1\": {\n      \"name\": \"dep\",\n      \"version\": \"1.0.0\",\n      \"sha256\""
    )
    assertEquals(
      read(LibraryLock.lockReader, twice),
      Left("/libraries/dep_1: repeated entry 'dep_1'")
    )
  }

  test(
    "the wanted list keeps one release for each key and may leave hashes out"
  ) {
    val text =
      """{"schema_version": 1, "libraries": [
        |  {"name": "b", "version": "2.1.0", "uris": ["https://example.com/b"], "hashes": ["ZERO"]},
        |  {"name": "a", "version": "1.0.0", "uris": ["file:///a", "https://example.com/a"]},
        |  {"name": "a", "version": "2.0.0", "uris": ["https://example.com/a2"]}
        |]}""".stripMargin.replace("ZERO", zeroSha256.toIdent)
    val wanted =
      read(LibraryLock.wantedListReader, text).fold(fail(_), identity)
    assertEquals(wanted.keys.toList.map(_.text), List("a_1", "a_2", "b_2"))
    assertEquals(wanted(LockKey(Name("a"), 1)).hashes, Nil)
    assertEquals(
      wanted(LockKey(Name("a"), 1)).uris,
      NonEmptyList.of("file:///a", "https://example.com/a")
    )
    assertEquals(wanted(LockKey(Name("b"), 2)).hashes, List(zeroSha256))
    assertEquals(
      wanted(LockKey(Name("b"), 2)).identity,
      (Name("b"), Version(2, 1, 0))
    )

    // What was read is what a lock copies, and what the list writes back.
    assertEquals(
      read(
        LibraryLock.wantedListReader,
        LibraryLock.wantedListJson(wanted.values).render
      ),
      Right(wanted)
    )

    assertEquals(
      read(
        LibraryLock.wantedListReader,
        """{"schema_version": 1, "libraries": [
          |  {"name": "a", "version": "1.0.0", "uris": ["https://example.com/a"]},
          |  {"name": "a", "version": "1.2.0", "uris": ["https://example.com/a12"]}
          |]}""".stripMargin
      ),
      Left(
        "/libraries: a is wanted as both 1.0.0 and 1.2.0: one release is selected for each " +
          "major version, so keep the newer"
      )
    )
    assertEquals(
      read(
        LibraryLock.wantedListReader,
        """{"schema_version": 1, "libraries": [{"name": "a", "version": "1.0.0", "uris": []}]}"""
      ),
      Left("/libraries[0]/uris: expected at least one URI")
    )
    assertEquals(
      read(
        LibraryLock.wantedListReader,
        """{"schema_version": 1, "libraries": [{"name": "a", "version": "1.0.0", "uris": ["u"], "sha": "x"}]}"""
      ),
      Left("/libraries[0]: unknown wanted library fields: sha")
    )
    // A hash is read as one: a short or unknown one is not kept for later.
    List("sha256:00", "md5:" + "0" * 32, "sha256:" + "A" * 64).foreach { hash =>
      assertEquals(
        read(
          LibraryLock.wantedListReader,
          s"""{"schema_version": 1, "libraries": [{"name": "a", "version": "1.0.0", "uris": ["u"], "hashes": ["$hash"]}]}"""
        ).left.map(_.takeWhile(_ != ':')),
        Left("/libraries[0]/hashes[0]"),
        hash
      )
    }
    assertEquals(
      read(
        LibraryLock.wantedListReader,
        """{"schema_version": 1, "libraries": [], "x": 1}"""
      ),
      Left(": unknown wanted libraries fields: x")
    )
  }
}
