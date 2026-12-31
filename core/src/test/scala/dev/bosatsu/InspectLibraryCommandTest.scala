package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.data.Chain
import dev.bosatsu.hashing.Algo
import dev.bosatsu.library.{LibraryInspectionFixtures, Name, Version}
import dev.bosatsu.tool.ExitCode
import java.nio.charset.StandardCharsets

class InspectLibraryCommandTest extends munit.FunSuite {
  private type ErrorOr[A] = Either[Throwable, A]
  private type Path = Chain[String]

  private val module = MemoryMain[ErrorOr]
  private val fixtures = LibraryInspectionFixtures.parsedLibraries
  private val parser = fixtures.find(_._2.name == "parser").get

  private def path(raw: String): Path =
    Chain.fromSeq(raw.split("/", -1).toIndexedSeq)

  private val fixtureState = LibraryInspectionFixtures.generatedFiles.foldLeft(
    MemoryMain.State.empty
  ) { case (state, file) =>
    state
      .withFile(
        path(file.path),
        MemoryMain.FileContent.Bytes(Bytes.copyFromArray(file.bytes))
      )
      .get
  }

  private def args(output: String, descriptorOnly: Boolean): List[String] =
    inspectionArgs(output, descriptorOnly, parser._4)

  private def inspectionArgs(
      output: String,
      descriptorOnly: Boolean,
      hashes: List[String]
  ): List[String] = {
    val (rootPath, library, _, _) = parser
    List(
      "tool",
      "inspect-library",
      "--input",
      rootPath,
      "--expected-name",
      Name(library.name).name,
      "--expected-version",
      "1.0.0"
    ) ++ hashes.flatMap(hash => List("--expected-hash", hash)) ++
      (if (descriptorOnly) List("--descriptors-only")
       else
         List(
           "--dependency-context",
           "test_workspace/inspect_library/parser-context.json"
         )) ++
      List("--descriptor-out", output) ++
      (if (descriptorOnly) Nil
       else
         List(
           "--sig-out",
           "parser.sig",
           "--exposures-out",
           "exposures.json",
           "--membership-out",
           "membership.json",
           "--implementation-out",
           "implementation.json"
         ))
  }

  private def signatureOnlyArgs(hashes: List[String]): List[String] = {
    val (rootPath, library, _, _) = parser
    List(
      "tool",
      "inspect-library",
      "--input",
      rootPath,
      "--expected-name",
      Name(library.name).name,
      "--expected-version",
      "1.0.0"
    ) ++ hashes.flatMap(hash => List("--expected-hash", hash)) ++ List(
      "--dependency-context",
      "test_workspace/inspect_library/parser-context.json",
      "--sig-out",
      "signature-only.sig"
    )
  }

  private def pins(bytes: Array[Byte]): List[String] = List(
    s"blake3:${Algo.hashBytes[Algo.Blake3](bytes).hex}",
    s"sha256:${Algo.hashBytes[Algo.Sha256](bytes).hex}"
  )

  private def failed(result: ErrorOr[?]): String =
    result.swap.toOption
      .flatMap(error => Option(error.getMessage))
      .getOrElse(
        fail("expected inspection to reject malformed serialized version")
      )

  private def run(
      command: List[String],
      state: MemoryMain.State
  ): ErrorOr[(MemoryMain.State, ExitCode)] =
    module.run(command) match {
      case Left(help)    => Left(new Exception(s"unexpected help: $help"))
      case Right(action) =>
        action.run(state).flatMap { case (next, output) =>
          module.reportOutput(output).run(next)
        }
    }

  private def text(state: MemoryMain.State, name: String): String =
    state.get(path(name)) match {
      case Some(Right(MemoryMain.FileContent.Bytes(value))) =>
        new String(value.unsafeReadOnlyView, StandardCharsets.UTF_8)
      case Some(Right(MemoryMain.FileContent.Str(value))) => value
      case other => fail(s"expected JSON output at $name, found $other")
    }

  private def bytes(state: MemoryMain.State, name: String): Array[Byte] =
    state.get(path(name)) match {
      case Some(Right(MemoryMain.FileContent.Bytes(value))) => value.copyToArray
      case other => fail(s"expected binary output at $name, found $other")
    }

  test(
    "inspection options reject invalid names and missing hashes during parsing"
  ) {
    val valid = args("descriptor.json", descriptorOnly = true)
    val emptyName = valid.updated(valid.indexOf("--expected-name") + 1, "")
    assert(module.run(emptyName).isLeft)
    val noHashes = valid
      .grouped(2)
      .flatMap {
        case List("--expected-hash", _) => Nil
        case pair                       => pair
      }
      .toList
    assert(module.run(noHashes).isLeft)
  }

  test(
    "inspection mode and every output subset are validated before creating an action"
  ) {
    val common = List(
      "tool",
      "inspect-library",
      "--input",
      parser._1,
      "--expected-name",
      "parser",
      "--expected-version",
      "1.0.0",
      "--expected-hash",
      parser._4.head
    )
    val outputs = List(
      "--sig-out",
      "--exposures-out",
      "--membership-out",
      "--implementation-out",
      "--descriptor-out"
    )
    for {
      onlyDescriptors <- List(false, true)
      context <- List(false, true)
      mask <- 0 until (1 << outputs.size)
    } {
      val selected = outputs.zipWithIndex.collect {
        case (flag, index) if (mask & (1 << index)) != 0 =>
          List(flag, s"out-$index")
      }.flatten
      val command = common ++
        (if (onlyDescriptors) List("--descriptors-only") else Nil) ++
        (if (context) List("--dependency-context", "context.json")
         else Nil) ++ selected
      val valid =
        if (onlyDescriptors) !context && mask == (1 << (outputs.size - 1))
        else context && mask != 0
      assertEquals(module.run(command).isRight, valid, command.mkString(" "))
    }
  }

  test(
    "full inspection runs through the in-memory command and emits independent projections"
  ) {
    val result =
      run(args("descriptor.json", descriptorOnly = false), fixtureState)
        .fold(error => fail(error.getMessage), identity)
    assertEquals(result._2, ExitCode.Success)
    assert(
      proto.Interfaces
        .parseFrom(bytes(result._1, "parser.sig"))
        .interfaces
        .nonEmpty
    )
    assert(
      text(result._1, "descriptor.json").contains("unused_transitive_public")
    )
    assert(text(result._1, "exposures.json").contains("witness_path"))
    assert(text(result._1, "membership.json").contains("Parser"))
    val implementation = text(result._1, "implementation.json")
    assert(implementation.contains("\"name\": \"shared\""), implementation)
    assert(implementation.contains("\"version\": \"2.0.0\""), implementation)
  }

  test(
    "descriptor-only inspection authenticates the root without child files or typed decoding"
  ) {
    val (rootPath, _, bytes, _) = parser
    val rootOnly = MemoryMain.State.empty
      .withFile(
        path(rootPath),
        MemoryMain.FileContent.Bytes(Bytes.copyFromArray(bytes))
      )
      .get
    val result =
      run(args("root-descriptor.json", descriptorOnly = true), rootOnly)
        .fold(error => fail(error.getMessage), identity)
    assertEquals(result._2, ExitCode.Success)
    assert(text(result._1, "root-descriptor.json").contains("public_child"))
  }

  private val parserPublic =
    List("public_child@1.0.0", "common@1.0.0", "legacy@1.0.0")
  private val parserPrivate =
    List("private_child@1.0.0", "left@1.0.0", "right@1.0.0")

  private def exactArgs(
      publicDeps: List[String],
      privateDeps: List[String]
  ): List[String] =
    signatureOnlyArgs(parser._4) ++ List("--exact-dependencies") ++
      publicDeps.flatMap(List("--public-dependency", _)) ++
      privateDeps.flatMap(List("--private-dependency", _))

  test(
    "declared dependency options parse NAME@VERSION and need --exact-dependencies in full mode"
  ) {
    assert(module.run(exactArgs(parserPublic, parserPrivate)).isRight)
    assert(module.run(exactArgs(Nil, Nil)).isRight)
    List("parser", "@1.0.0", "common@", "common@one").foreach { bad =>
      assert(module.run(exactArgs(List(bad), Nil)).isLeft, bad)
    }
    val withoutFlag = signatureOnlyArgs(parser._4) ++ List(
      "--public-dependency",
      "common@1.0.0"
    )
    assert(module.run(withoutFlag).isLeft)
    val descriptorsOnly =
      args("descriptor.json", descriptorOnly = true) ++ List(
        "--exact-dependencies"
      )
    assert(module.run(descriptorsOnly).isLeft)
  }

  test(
    "exact dependencies accept the descriptor's edges in any order and change no output"
  ) {
    def signature(command: List[String]): Array[Byte] = {
      val (state, code) = run(command, fixtureState).fold(
        error => fail(error.getMessage),
        identity
      )
      assertEquals(code, ExitCode.Success)
      bytes(state, "signature-only.sig")
    }
    val unchecked = signature(signatureOnlyArgs(parser._4))
    assert(
      java.util.Arrays
        .equals(signature(exactArgs(parserPublic, parserPrivate)), unchecked)
    )
    assert(
      java.util.Arrays.equals(
        signature(exactArgs(parserPublic.reverse, parserPrivate.reverse)),
        unchecked
      )
    )
  }

  test(
    "exact dependencies reject missing, unused and misclassified edges before reading dependencies"
  ) {
    def rejected(
        publicDeps: List[String],
        privateDeps: List[String]
    ): String = {
      // Only the root and the dependency context are present: the check
      // runs before any dependency file is read. The context says which
      // release answers each edge, so it is read first.
      val contextFile = "test_workspace/inspect_library/parser-context.json"
      val rootOnly = MemoryMain.State.empty
        .withFile(
          path(parser._1),
          MemoryMain.FileContent.Bytes(Bytes.copyFromArray(parser._3))
        )
        .get
        .withFile(
          path(contextFile),
          MemoryMain.FileContent.Bytes(
            Bytes.copyFromArray(
              LibraryInspectionFixtures.generatedFiles
                .find(_.path == contextFile)
                .get
                .bytes
            )
          )
        )
        .get
      val message = failed(run(exactArgs(publicDeps, privateDeps), rootOnly))
      assert(
        message.contains(
          "declared dependencies of parser 1.0.0 do not match its descriptor"
        ),
        message
      )
      message
    }
    val missing =
      rejected(parserPublic, parserPrivate.filterNot(_.startsWith("left")))
    assert(
      missing.contains("private dependency left 1.0.0 is not declared"),
      missing
    )
    val unused = rejected(parserPublic :+ "extra@2.0.0", parserPrivate)
    assert(
      unused.contains("extra 2.0.0 is declared public but is not a dependency"),
      unused
    )
    val publicAsPrivate = rejected(
      parserPublic.filterNot(_.startsWith("public_child")),
      parserPrivate :+ "public_child@1.0.0"
    )
    assert(
      publicAsPrivate.contains(
        "public dependency public_child 1.0.0 is declared private"
      ),
      publicAsPrivate
    )
    // A legacy unused-transitive-public edge is a public edge.
    val legacyAsPrivate = rejected(
      parserPublic.filterNot(_.startsWith("common")),
      parserPrivate :+ "common@1.0.0"
    )
    assert(
      legacyAsPrivate.contains(
        "public dependency common 1.0.0 is declared private"
      ),
      legacyAsPrivate
    )
    val both = rejected(parserPublic, parserPrivate :+ "common@1.0.0")
    assert(
      both.contains(
        "public dependency common 1.0.0 is declared private and public"
      ),
      both
    )
    // Every mismatch is reported, in identity order.
    val all = rejected(Nil, List("extra@1.0.0"))
    val order = List(
      "common 1.0.0",
      "extra 1.0.0",
      "left 1.0.0",
      "legacy 1.0.0",
      "private_child 1.0.0",
      "public_child 1.0.0",
      "right 1.0.0"
    ).map(all.indexOf(_))
    assert(order.forall(_ >= 0) && order == order.sorted, all)
  }

  // `stand_user` records a public edge to `stand_dep` 1.0.0, and 1.1.0 is
  // the release supplied; see LibraryInspectionFixtures.standIn.
  private val standUser =
    LibraryInspectionFixtures.standIn("stand_user", Version(1, 0, 0))
  private val standDep10 =
    LibraryInspectionFixtures.standIn("stand_dep", Version(1, 0, 0))
  private val standDep11 =
    LibraryInspectionFixtures.standIn("stand_dep", Version(1, 1, 0))

  // Inspect `stand_user` with `stand_dep` 1.1.0 in the context, and with
  // 1.0.0 beside it when `alsoRecorded`. Only 1.1.0's file is supplied.
  private def standInRun(
      standsInFor: Option[String],
      alsoRecorded: Boolean,
      declared: List[String]
  ): ErrorOr[(MemoryMain.State, ExitCode)] = {
    val claim =
      standsInFor.fold("")(versions => s""","stands_in_for":$versions""")
    val recordedEntry =
      if (alsoRecorded)
        s""",{"name":"stand_dep","version":"1.0.0","path":"${standDep10._1}",""" +
          s""""hashes":["${standDep10._4.head}"]}"""
      else ""
    val context =
      s"""{"schema_version":1,"libraries":[{"name":"stand_dep","version":"1.1.0",""" +
        s""""path":"${standDep11._1}","hashes":["${standDep11._4.head}"]$claim}$recordedEntry]}"""
    val state = List(
      standUser._1 -> standUser._3,
      standDep11._1 -> standDep11._3,
      "stand-context.json" -> context.getBytes(StandardCharsets.UTF_8)
    ).foldLeft(MemoryMain.State.empty) { case (current, (file, content)) =>
      current
        .withFile(
          path(file),
          MemoryMain.FileContent.Bytes(Bytes.copyFromArray(content))
        )
        .get
    }
    run(
      List(
        "tool",
        "inspect-library",
        "--input",
        standUser._1,
        "--expected-name",
        "stand_user",
        "--expected-version",
        "1.0.0",
        "--expected-hash",
        standUser._4.head,
        "--dependency-context",
        "stand-context.json",
        "--sig-out",
        "stand_user.sig",
        "--implementation-out",
        "stand-implementation.json",
        "--exact-dependencies"
      ) ++ declared.flatMap(List("--public-dependency", _)),
      state
    )
  }

  test(
    "a declared stand-in answers the root's edge, and the edge is declared by the stand-in"
  ) {
    val (state, code) =
      standInRun(Some("""["1.0.0"]"""), false, List("stand_dep@1.1.0"))
        .fold(error => fail(error.getMessage), identity)
    assertEquals(code, ExitCode.Success)
    assert(
      proto.Interfaces
        .parseFrom(bytes(state, "stand_user.sig"))
        .interfaces
        .nonEmpty
    )
    // The projection names the release that answers and the one recorded.
    val projection = text(state, "stand-implementation.json")
    def field(json: Json, key: String): Json = json match {
      case obj: Json.JObject =>
        obj.toMap.getOrElse(key, fail(s"no $key in ${json.render}"))
      case _ => fail(s"expected an object with $key: ${json.render}")
    }
    def string(json: Json): String = json match {
      case Json.JString(value) => value
      case _                   => fail(s"expected a string: ${json.render}")
    }
    def nameVersion(json: Json): (String, String) =
      (string(field(json, "name")), string(field(json, "version")))
    val edges =
      Json.parserFile.parseAll(projection).map(field(_, "edges")) match {
        case Right(Json.JArray(items)) => items.toList
        case _ => fail(s"expected a projection with edges: $projection")
      }
    assertEquals(
      edges.map(edge => nameVersion(field(edge, "to"))),
      List("stand_dep" -> "1.1.0")
    )
    assertEquals(
      edges.map(edge => nameVersion(field(edge, "recorded"))),
      List("stand_dep" -> "1.0.0")
    )
    assertEquals(
      edges.map(edge => nameVersion(field(edge, "from"))),
      List("stand_user" -> "1.0.0")
    )

    // Declaring the release the root recorded no longer matches.
    val recorded =
      failed(standInRun(Some("""["1.0.0"]"""), false, List("stand_dep@1.0.0")))
    assert(
      recorded.contains(
        "public dependency stand_dep 1.1.0 (standing in for 1.0.0) is not declared"
      ),
      recorded
    )
    assert(
      recorded.contains(
        "stand_dep 1.0.0 is declared public but is not a dependency"
      ),
      recorded
    )

    // Without the claim the newer release answers nothing.
    val unclaimed = failed(standInRun(None, false, List("stand_dep@1.1.0")))
    assert(
      unclaimed.contains(
        "public dependency stand_dep 1.0.0 is not declared; stand_dep 1.1.0 is declared, " +
          "but not as standing in for 1.0.0"
      ),
      unclaimed
    )

    // The recorded release declared beside its stand-in leaves the root's
    // edge with two answers, whichever one the caller declares.
    val both =
      failed(standInRun(Some("""["1.0.0"]"""), true, List("stand_dep@1.1.0")))
    assert(
      both.contains(
        "stand_dep 1.0.0 is declared and stand_dep 1.1.0 is declared as standing in for it: " +
          "keep one of them for a dependency of stand_user 1.0.0"
      ),
      both
    )
  }

  test("a projection of a graph without stand-ins names no recorded release") {
    val (state, _) =
      run(args("descriptor.json", descriptorOnly = false), fixtureState)
        .fold(error => fail(error.getMessage), identity)
    assert(!text(state, "implementation.json").contains("\"recorded\""))
  }

  test(
    "serialized root and dependency versions fail before descriptor or signature output"
  ) {
    val invalidVersion = proto.Version(
      major = 1L,
      minor = 0L,
      patch = 0L,
      preRelease = "alpha."
    )
    val malformedRoot = parser._2.copy(
      descriptor =
        parser._2.descriptor.map(_.copy(version = Some(invalidVersion)))
    )
    val malformedRootBytes = malformedRoot.toByteArray
    val rootOnly = MemoryMain.State.empty
      .withFile(
        path(parser._1),
        MemoryMain.FileContent.Bytes(Bytes.copyFromArray(malformedRootBytes))
      )
      .get
    val rootDescriptorFailure = failed(
      run(
        inspectionArgs(
          "bad-root.json",
          descriptorOnly = true,
          hashes = pins(malformedRootBytes)
        ),
        rootOnly
      )
    )
    assert(
      rootDescriptorFailure.contains("invalid version"),
      rootDescriptorFailure
    )
    assert(rootDescriptorFailure.contains(parser._1), rootDescriptorFailure)

    val rootFullFailure = failed(
      run(
        signatureOnlyArgs(pins(malformedRootBytes)),
        fixtureState
          .withFile(
            path(parser._1),
            MemoryMain.FileContent
              .Bytes(Bytes.copyFromArray(malformedRootBytes))
          )
          .get
      )
    )
    assert(rootFullFailure.contains("invalid version"), rootFullFailure)
    assert(rootFullFailure.contains(parser._1), rootFullFailure)

    val malformedTargets = List(
      parser._2.copy(publicDependencies = parser._2.publicDependencies.map {
        dependency =>
          dependency.copy(desc =
            dependency.desc.map(_.copy(version = Some(invalidVersion)))
          )
      }),
      parser._2.copy(privateDependencies = parser._2.privateDependencies.map {
        dependency =>
          dependency.copy(desc =
            dependency.desc.map(_.copy(version = Some(invalidVersion)))
          )
      }),
      parser._2.copy(
        unusedTransitivePublicDependencies =
          parser._2.unusedTransitivePublicDependencies.map(dependency =>
            dependency.copy(
              desc = dependency.desc.map(_.copy(version = Some(invalidVersion)))
            )
          )
      )
    )

    malformedTargets.foreach { library =>
      val bytes = library.toByteArray
      val descriptorOnlyState = MemoryMain.State.empty
        .withFile(
          path(parser._1),
          MemoryMain.FileContent.Bytes(Bytes.copyFromArray(bytes))
        )
        .get
      val descriptorFailure = failed(
        run(
          inspectionArgs(
            "bad-target.json",
            descriptorOnly = true,
            hashes = pins(bytes)
          ),
          descriptorOnlyState
        )
      )
      assert(descriptorFailure.contains("invalid version"), descriptorFailure)
      assert(descriptorFailure.contains("parser 1.0.0"), descriptorFailure)

      val fullFailure = failed(
        run(
          signatureOnlyArgs(pins(bytes)),
          fixtureState
            .withFile(
              path(parser._1),
              MemoryMain.FileContent.Bytes(Bytes.copyFromArray(bytes))
            )
            .get
        )
      )
      assert(fullFailure.contains("invalid version"), fullFailure)
      assert(fullFailure.contains("parser 1.0.0"), fullFailure)
    }
  }
}
