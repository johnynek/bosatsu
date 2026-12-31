import com.github.sbt.git.SbtGit.GitKeys
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}
import sbt.protocol.testing.TestResult
import Dependencies._
import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import sbt.util.Digest
import scala.sys.process._
import scala.util.Try

lazy val generateCoreAlphaParadoxDocs =
  taskKey[Unit](
    "Generate core_alpha markdown docs (including predef) and copy them into paradox sources"
  )

lazy val generatePredef =
  taskKey[File]("Generate the compiled Predef snapshot source for core")
lazy val generatePredefSources =
  taskKey[Seq[File]]("Provide the generated Predef snapshot source to core")
lazy val generateCoreAlpha =
  taskKey[Seq[File]]("Compile the core_alpha packages for the playground")

lazy val versionString = "3.8.2"

ThisBuild / scalaVersion := versionString
ThisBuild / crossScalaVersions := Seq(versionString)
ThisBuild / dynverVTagPrefix := true
// sbt-dynver sets the version; we only use sbt-git for the head commit.
// sbt-git 3 runs `git describe --tags` with the system git while loading,
// which logs an error on tag-less CI checkouts, so skip that lookup.
ThisBuild / GitKeys.gitDescribedVersion := None

// sbt 2 caches task results, such as compiled classes, by their inputs. With
// BUILDBUDDY_API_KEY set (CI passes it from a repository secret), that cache
// is also shared through BuildBuddy, so a build reuses results from other
// machines. Without the key, sbt uses only its local disk cache.
lazy val buildBuddyApiKey: Option[String] =
  sys.env.get("BUILDBUDDY_API_KEY").map(_.trim).filter(_.nonEmpty)
Global / remoteCache ~= { configured =>
  buildBuddyApiKey match {
    case Some(_) => Some(uri("grpcs://remote.buildbuddy.io"))
    case None    => configured
  }
}
Global / remoteCacheHeaders ++=
  buildBuddyApiKey.map(key => s"x-buildbuddy-api-key=$key").toList
ThisBuild / organization := "dev.bosatsu"
ThisBuild / homepage := Some(uri("https://github.com/johnynek/bosatsu"))
ThisBuild / licenses := List(
  "Apache-2.0" -> uri("https://www.apache.org/licenses/LICENSE-2.0.txt")
)
ThisBuild / developers := List(
  Developer(
    "johnynek",
    "Oscar Boykin",
    "oscar.boykin@gmail.com",
    uri("https://github.com/johnynek")
  )
)
ThisBuild / scmInfo := Some(
  ScmInfo(
    uri("https://github.com/johnynek/bosatsu"),
    "scm:git:git@github.com:johnynek/bosatsu.git"
  )
)

// Repo files that tests read while they run. sbt 2's `test` skips a suite
// whose last pass is cached. That cache key covers the suite's classes and
// everything they depend on, classpath resources and test options, but not
// files read at runtime, so these are hashed into every suite's key: a change
// to any of them reruns the tests.
lazy val testDataPaths =
  List("test_workspace", ".github/workflows", "bosatsu_libs.json")

lazy val testDataDigest =
  taskKey[Digest]("Hash of the repo files that tests read while they run")

// Hashes the paths and current contents of the files under `paths`. git lists
// them, so ignored build outputs don't count; outside a git checkout, every
// file under `paths` counts.
def repoFilesDigest(root: File, paths: Seq[String]): Digest = {
  val gitCommand = Seq(
    "git",
    "ls-files",
    "-z",
    "--cached",
    "--others",
    "--exclude-standard",
    "--"
  ) ++ paths
  val gitListed = Try(Process(gitCommand, root).!!).toOption
    .map(_.split('\u0000').toList.filter(_.nonEmpty))
  val relPaths = gitListed.getOrElse {
    paths.flatMap { p =>
      (root / p).allPaths.get().filter(_.isFile).flatMap(IO.relativize(root, _))
    }
  }
  val sha = MessageDigest.getInstance("SHA-256")
  relPaths.distinct.sorted.foreach { rel =>
    sha.update(rel.getBytes(StandardCharsets.UTF_8))
    sha.update(0.toByte)
    val file = root / rel
    if (file.isFile) sha.update(IO.readBytes(file))
    sha.update(0.toByte)
  }
  Digest.sha256Hash(sha.digest())
}

ThisBuild / testDataDigest := Def.uncached(
  repoFilesDigest((ThisBuild / baseDirectory).value, testDataPaths)
)

// coreJVM's ReservedNamesTest reads, while it runs, the c_runtime/*.h headers
// and the main sources that name reserved packages or C runtime functions,
// the ones that mention ReservedPackage or RuntimeIdent. A suite's cache key
// covers only the classes it depends on, which don't reach most of those
// sources (PythonGen, ClangGen, the JS-only sources, ...), so coreJVM's tests
// also key on these files: editing one reruns them. Only those files count,
// so editing other main sources doesn't rerun every suite.
lazy val reservedNamesDigest =
  taskKey[Digest]("Hash of the files ReservedNamesTest reads while it runs")

ThisBuild / reservedNamesDigest := Def.uncached {
  val root = (ThisBuild / baseDirectory).value
  val sourceRoots =
    List(
      "core/src/main/scala",
      "core/.jvm/src/main/scala",
      "core/.js/src/main/scala"
    )
  val namingSources =
    sourceRoots
      .flatMap(r => ((root / r) ** "*.scala").get())
      .filter { f =>
        val text = IO.read(f)
        text.contains("ReservedPackage") || text.contains("RuntimeIdent")
      }
      .flatMap(IO.relativize(root, _))
  val headers =
    ((root / "c_runtime") * "*.h").get().flatMap(IO.relativize(root, _))
  repoFilesDigest(root, namingSources ++ headers)
}

// Repo files that core's main code reads at compile time, through the macros
// in base: the Predef source, which it embeds and checks Predef names
// against. Neither layer of incremental compilation sees a file a macro reads:
// sbt 2 caches a compile by its sources, classpath and options, and zinc
// recompiles only sources whose own text or dependencies changed. So core
// hashes these files into its extraIncOptions, which are in both the cache
// key and zinc's setup: editing one misses the cache and makes zinc recompile
// all of core main, and of core's tests, which expand those macros too. Keep
// this list short, since each edit costs that recompile. The other built-in
// names are checked by ReservedNamesTest, which reads its files at test time
// (see reservedNamesDigest).
lazy val coreMacroInputPaths = List(
  "core/src/main/resources/bosatsu/predef.bosatsu"
)

lazy val coreMacroInputDigest =
  taskKey[Digest](
    "Hash of the repo files that core's macros read at compile time"
  )

ThisBuild / coreMacroInputDigest := Def.uncached(
  repoFilesDigest((ThisBuild / baseDirectory).value, coreMacroInputPaths)
)

lazy val coreMacroInputOption = "bosatsu.coreMacroInputs"

// Scala.js tests also depend on two things outside their classpath: the
// linker settings they're linked with and the Node.js that runs them. The JS
// projects hash both into their test cache keys (see commonJsSettings).
lazy val nodeVersion =
  taskKey[String]("Version of the Node.js that runs the Scala.js tests")

lazy val jsTestRuntimeDigest =
  taskKey[Digest](
    "Hash of the linker settings and Node.js version JS tests run with"
  )

ThisBuild / nodeVersion := Def.uncached(
  Try(Seq("node", "--version").!!.trim).getOrElse("unknown")
)

lazy val strictCompilerSettings = Seq(
  // Scaladoc 3.8 sets -classpath twice when reading TASTy (scala/scala3#22875).
  // Use the docs project's toolchain only for doc, keeping compilation on versionString.
  Compile / doc / compilers := Def.uncached(
    (LocalProject("docs") / Compile / doc / compilers).value
  ),
  scalacOptions ++= Seq(
    "-deprecation",
    "-encoding",
    "utf-8",
    "-feature",
    "-unchecked",
    "-language:strictEquality",
    "-Ycheck-all-patmat",
    "-explain",
    "-Wunused:all",
    "-Wnonunit-statement",
    "-Wvalue-discard",
    "-Werror"
  ),
  // Finds a field that is read before it is set, in one class. Where a class
  // only stores or hashes itself, `this: @unchecked` says that it is fine.
  // The check for cycles between objects, -Ysafe-init-global, crashes on core
  // in 3.8.2, so ObjectInitializationTest looks for those.
  Compile / scalacOptions += "-Wsafe-init",
  // Tests inherit the options of Compile. munit registers each test body while
  // the suite is built, and the check can't tell that it runs later.
  Test / scalacOptions -= "-Wsafe-init"
)

lazy val commonSettings = strictCompilerSettings ++ Seq(
  Test / testOptions += Tests.Argument("-oDF"),
  // munit reports only failing tests.
  Test / testOptions += Tests.Argument(TestFrameworks.MUnit, "--log=failure"),
  Test / extraTestDigests += (ThisBuild / testDataDigest).value
)

lazy val commonJsSettings = Seq(
  Global / scalaJSStage := FastOptStage,
  parallelExecution := false,
  jsEnv := Def.uncached(new org.scalajs.jsenv.nodejs.NodeJSEnv()),
  // batch mode decreases the amount of memory needed to compile scala.js code
  scalaJSLinkerConfig := scalaJSLinkerConfig.value
    .withBatchMode(scala.sys.env.get("BOSATSU_CI").isDefined)
    .withModuleKind(ModuleKind.CommonJSModule),
  coverageEnabled := false,
  scalaJSUseMainModuleInitializer := false,
  jsTestRuntimeDigest := Def.uncached {
    // Batch mode only changes how much memory the linker uses.
    val linkerConfig =
      (Test / fastLinkJS / scalaJSLinkerConfig).value.withBatchMode(false)
    val node = (ThisBuild / nodeVersion).value
    Digest.sha256Hash(s"$linkerConfig\n$node".getBytes(StandardCharsets.UTF_8))
  },
  Test / extraTestDigests += jsTestRuntimeDigest.value
)

lazy val root =
  crossProject(JSPlatform, JVMPlatform)
    .crossType(CrossType.Pure)
    .in(file("."))
    .aggregate(intdecide, core)
    .settings(
      commonSettings,
      name := "bosatsu",
      publish / skip := true
    )
    .jsSettings(commonJsSettings)

lazy val docsSourceUrl = "https://github.com/johnynek/bosatsu/blob/main"

lazy val docs = (project in file("docs"))
  .enablePlugins(ParadoxPlugin)
  .settings(
    name := "paradox docs",
    scalaVersion := "3.10.1",
    homepage := Some(uri("https://johnynek.github.io/bosatsu/")),
    paradoxTheme := Some(builtinParadoxTheme("generic")),
    // Include chapters nested under Learn > Language Guide and h3s in the outline.
    Compile / paradoxNavigationDepth := 3,
    Compile / paradoxNavigationExpandDepth := Some(1),
    Compile / paradoxProperties ++= Map(
      "empty" -> "",
      "version" -> version.value,
      "project.version.short" -> "Development (main)",
      "project.description" -> "Learn Bosatsu, build a project and browse the language and core library reference.",
      "github.base_url" -> "https://github.com/johnynek/bosatsu/tree/main"
    ),
    // Runs bosatsuj and writes files, so it must run every time rather than
    // being restored from the sbt 2 task cache.
    Compile / generateCoreAlphaParadoxDocs := Def.uncached {
      val log = streams.value.log
      val repoRoot = (LocalRootProject / baseDirectory).value
      val paradoxGeneratedRoot =
        (Compile / sourceDirectory).value / "paradox" / "generated" / "core_alpha"
      val disableParadoxSourceMarkdownLink =
        """---
          |github.base_url=
          |---
          |
          |""".stripMargin
      def rewriteMarkdownLinksToHtml(content: String): String = {
        val linkPattern = raw"\]\(([^)]+)\)".r
        linkPattern.replaceAllIn(
          content,
          m => {
            val target = m.group(1)
            val hashIdx = target.indexOf('#')
            val (path, suffix) =
              if (hashIdx >= 0) {
                (target.substring(0, hashIdx), target.substring(hashIdx))
              } else (target, "")

            if (path.endsWith(".md") && !path.contains("://")) {
              s"](${path.stripSuffix(".md")}.html$suffix)"
            } else {
              m.matched
            }
          }
        )
      }

      // Paradox builds a second set of anchors for its outline, folding case
      // and punctuation. Keep the first link (and old bookmarks) intact. On
      // collisions, include the API entry's stable id in a Markdown comment:
      // Paradox counts it in the anchor without changing the displayed title.
      def disambiguateApiHeadings(content: String): String = {
        val entry = """<a id="((?:type|value)-[^"]+)"></a>""".r
        val symbol = """### `(.+)`""".r
        val punctuation = """[^\p{L}\p{N}]+""".r
        val seen = scala.collection.mutable.Set.empty[String]
        var id = ""
        def heading(line: String, title: String): String = {
          val key = punctuation
            .replaceAllIn(title.toLowerCase(java.util.Locale.ROOT), "-")
          if (seen.add(key)) line else s"$line <!-- $id -->"
        }
        content.linesIterator
          .map {
            case line @ entry(anchor) =>
              id = anchor
              line
            case line @ symbol(title) => heading(line, title)
            case "#### Constructors"  =>
              heading("#### Constructors", "Constructors")
            case line => line
          }
          .mkString("\n") + "\n"
      }

      // Ensure bosatsuj has an up-to-date CLI assembly before generating docs.
      val _ = (cli / assembly).value

      val fetchCmd = Seq("./bosatsuj", "fetch")
      log.info(fetchCmd.mkString("running: ", " ", ""))
      val fetchExit = Process(fetchCmd, repoRoot).!
      if (fetchExit != 0) {
        sys.error(
          s"fetch failed with exit code $fetchExit: ${fetchCmd.mkString(" ")}"
        )
      }

      // The CLI writes one file per package and leaves old files in place.
      // Start fresh so a package that becomes private disappears from the site.
      IO.delete(paradoxGeneratedRoot)
      val docCmd = Seq(
        "./bosatsuj",
        "doc",
        "--outdir",
        paradoxGeneratedRoot.getAbsolutePath,
        "--include_predef",
        "--exclude_private_packages",
        "--source_repo_url",
        docsSourceUrl
      )
      log.info(docCmd.mkString("running: ", " ", ""))
      val docExit = Process(docCmd, repoRoot).!
      if (docExit != 0) {
        sys.error(
          s"doc generation failed with exit code $docExit: ${docCmd.mkString(" ")}"
        )
      }

      val markdownFiles =
        (paradoxGeneratedRoot ** "*.md")
          .get()
          .filterNot(_.getName == "index.md")

      val packages = markdownFiles.map { file =>
        paradoxGeneratedRoot.toPath
          .relativize(file.toPath)
          .toString
          .replace(java.io.File.separatorChar, '/')
          .stripSuffix(".md")
      }.sorted
      val predef = "Bosatsu/Predef"
      if (!packages.contains(predef) || packages.size < 2) {
        sys.error(
          "expected Predef and exported core_alpha packages in generated docs"
        )
      }

      val groups = packages
        .filterNot(_ == predef)
        .groupBy {
          case name if name.startsWith("Bosatsu/IO/") =>
            "Files, processes and other I/O"
          case "Bosatsu/Prog" | "Bosatsu/Prog/Concurrent" | "Bosatsu/Eval" |
              "Bosatsu/Lazy" =>
            "Effects and evaluation"
          case "Bosatsu/Json" | "Bosatsu/Proto/Wire" => "JSON and protobuf"
          case _ => "Data types and collections"
        }
        .toSeq
        .sortBy(_._1)
      val tocLinkLines =
        (predef +: groups.flatMap(_._2)).map(name => s"* [$name]($name.md)")
      val sections = groups.map { case (heading, names) =>
        val links = names.map(name => s"* [$name]($name.html)")
        s"## $heading\n\n${links.mkString("\n")}"
      }

      val generatedIndex =
        s"""# Core Alpha API
           |
           |This reference follows the development branch, including
           |[changes for core_alpha 10](../../core_alpha_10.html).
           |The [quickstart](../../getting_started.html) uses a released compiler.
           |
           |@@@ index
           |${tocLinkLines.mkString("\n")}
           |@@@
           |
           |Every package has access to [Bosatsu/Predef](Bosatsu/Predef.html).
           |Start there for integers, strings, lists, options and tests.
           |Import names from the packages below as needed.
           |
           |${sections.mkString("\n\n")}
           |""".stripMargin

      markdownFiles.foreach { file =>
        val markdown = disambiguateApiHeadings(IO.read(file))
        IO.write(
          file,
          disableParadoxSourceMarkdownLink + rewriteMarkdownLinksToHtml(
            markdown
          )
        )
      }
      IO.write(
        paradoxGeneratedRoot / "index.md",
        disableParadoxSourceMarkdownLink + generatedIndex
      )
      log.info(
        s"generated ${markdownFiles.size} markdown files into $paradoxGeneratedRoot"
      )
    },
    // Copies generated markdown and indexes rendered articles on every build.
    Compile / paradox := Def.uncached {
      val paradoxResult = (Compile / paradox)
        .dependsOn(Compile / generateCoreAlphaParadoxDocs)
        .value
      val log = streams.value.log
      val generatedSourceRoot =
        (Compile / sourceDirectory).value / "paradox" / "generated" / "core_alpha"
      val paradoxSiteRoot = (Compile / paradox / target).value
      val generatedSiteRoot = paradoxSiteRoot / "generated" / "core_alpha"

      // These copies are outside Paradox's own file tracking.
      IO.delete((generatedSiteRoot ** "*.md").get())
      val markdownFiles = (generatedSourceRoot ** "*.md").get()
      markdownFiles.foreach { sourceFile =>
        IO.relativize(generatedSourceRoot, sourceFile) match {
          case Some(relPath) =>
            val targetFile = generatedSiteRoot / relPath
            IO.createDirectory(targetFile.getParentFile)
            IO.copyFile(sourceFile, targetFile)
          case None =>
            sys.error(
              s"failed to relativize generated markdown path: $sourceFile against $generatedSourceRoot"
            )
        }
      }
      log.info(
        s"copied ${markdownFiles.size} generated markdown files into $generatedSiteRoot"
      )

      // Preserve old example bookmarks without listing private packages as API.
      val formerExamples = Seq(
        "ApplicativeTraverse",
        "CoreNames",
        "Json/Github/Workflows/Ci",
        "Json/Github/Workflows/CodecovMain",
        "Json/Github/Workflows/DeployWeb",
        "Json/Github/Workflows/Release",
        "Json/Github/Workflows/Util",
        "Proto/ConfigDemo"
      )
      formerExamples.foreach { name =>
        val pack = s"Bosatsu/Example/$name"
        val source = if (name == "ApplicativeTraverse") name else pack
        val url = s"$docsSourceUrl/test_workspace/$source.bosatsu"
        if (!(generatedSourceRoot / s"$pack.md").exists()) {
          IO.write(
            generatedSiteRoot / s"$pack.html",
            s"""<!doctype html><meta charset="utf-8"><title>$pack</title>
               |<link rel="canonical" href="$url">
               |<meta http-equiv="refresh" content="0;url=$url">
               |<a href="$url">View the $pack example on GitHub</a>
               |""".stripMargin
          )
        }
      }
      val repoRoot = (LocalRootProject / baseDirectory).value
      val indexDocs = Seq(
        "python3",
        "scripts/docs_search.py",
        paradoxSiteRoot.getAbsolutePath
      )
      if (Process(indexDocs, repoRoot).! != 0) {
        sys.error("failed to build documentation search index")
      }
      paradoxResult
    },
    publish / skip := true
  )

lazy val rootJVM = root.jvm
lazy val rootJS = root.js

lazy val headCommit = git.gitHeadCommit

// BuildInfo holds the version and git commit, which change with every commit.
// Only the entry point projects (cli, cliJS, jsapi and jsui) generate it and
// hand it to core as a dev.bosatsu.CompilerBuildInfo, so a new commit doesn't change the
// compiled output of core and the other shared projects, and sbt's build cache
// can reuse it.
lazy val compilerBuildInfoSettings = Seq(
  buildInfoKeys := Seq[BuildInfoKey](
    version,
    scalaVersion,
    headCommit,
    BuildInfoKey.action("cRuntimeArchiveHash") {
      sys.env.getOrElse("BOSATSU_C_RUNTIME_HASH", "")
    }
  ),
  buildInfoPackage := "dev.bosatsu",
  buildInfoOptions += BuildInfoOption.Traits("dev.bosatsu.CompilerBuildInfo")
)

lazy val base =
  crossProject(JSPlatform, JVMPlatform)
    .crossType(CrossType.Pure)
    .in(file("base"))
    .settings(
      commonSettings,
      name := "bosatsu-base",
      moduleName := "compiler-base"
    )
    .jsSettings(commonJsSettings)

lazy val baseJS = base.js
lazy val baseJVM = base.jvm

lazy val cli = (project in file("cli"))
  .enablePlugins(NativeImagePlugin, BuildInfoPlugin)
  .settings(
    commonSettings,
    compilerBuildInfoSettings,
    name := "bosatsu-cli",
    moduleName := "compiler-cli",
    Compile / javacOptions ++= Seq("--release", "17"),
    assembly / test := TestResult.Passed,
    assembly / assemblyMergeStrategy := {
      case PathList("module-info.class") =>
        // fat jars shouldn't include module metadata
        MergeStrategy.discard
      case PathList("META-INF", "versions", _, "module-info.class") =>
        // drop multi-release module metadata to avoid duplicate conflicts
        MergeStrategy.discard
      case PathList("scala", "annotation", "nowarn$.class" | "nowarn.class") =>
        // this is duplicated in scala-collection-compat
        MergeStrategy.last
      case x =>
        val oldStrategy = (assembly / assemblyMergeStrategy).value
        oldStrategy(x)
    },
    assembly / mainClass := Some("dev.bosatsu.Main"),
    Compile / mainClass := Some("dev.bosatsu.Main"),
    libraryDependencies ++=
      Seq(
        catsEffect.value,
        http4sEmber.value,
        fs2core.value,
        fs2io.value,
        slf4jNop.value,
        jawnParser.value % Test,
        jawnAst.value % Test,
        "us.bpsm" % "edn-java" % "0.7.1" % Test,
        jacksonYaml.value % Test,
        jython.value % Test,
        protobufJava.value,
        munit.value % Test,
        munitScalaCheck.value % Test
      ),
    // static linking doesn't work with macos or with linux http4s on the path
    nativeImageOptions ++= {
      val nativeImageBuilderXmx =
        sys.env
          .get("BOSATSU_NATIVE_IMAGE_BUILD_JAVA_XMX")
          .filter(_.nonEmpty)
          .getOrElse("12g")
      val watchdogOpts =
        sys.env
          .get("BOSATSU_NATIVE_IMAGE_DEADLOCK_WATCHDOG_INTERVAL_MINUTES")
          .filter(_.nonEmpty)
          .toList
          .map(minutes => s"-H:DeadlockWatchdogInterval=$minutes") ++
          sys.env
            .get("BOSATSU_NATIVE_IMAGE_DEADLOCK_WATCHDOG_EXIT_ON_TIMEOUT")
            .collect {
              case value if value.equalsIgnoreCase("true") =>
                "-H:+DeadlockWatchdogExitOnTimeout"
              case value if value.equalsIgnoreCase("false") =>
                "-H:-DeadlockWatchdogExitOnTimeout"
            }
            .toList
      val nativeImageThreadOpts =
        sys.env
          .get("BOSATSU_NATIVE_IMAGE_THREADS")
          .filter(_.nonEmpty)
          .toList
          .map(threads => s"-H:NumberOfThreads=$threads")
      val staticOpt =
        if (sys.env.get("BOSATSU_STATIC_NATIVE_IMAGE").exists(_.nonEmpty))
          List("--static")
        else
          Nil
      val muslOpt =
        if (
          sys.env.get("BOSATSU_STATIC_NATIVE_IMAGE").exists(_.nonEmpty) &&
          sys.env.get("BOSATSU_NATIVE_IMAGE_LIBC").contains("musl")
        )
          List("--libc=musl")
        else
          Nil
      val clibPaths =
        sys.env
          .get("BOSATSU_NATIVE_IMAGE_CLIB_PATH")
          .toList
          .flatMap(_.split(java.io.File.pathSeparator).toList)
          .map(_.trim)
          .filter(_.nonEmpty)
          .map(p => s"-H:CLibraryPath=$p")
      List(
        "--no-fallback",
        "--verbose",
        "-O2",
        s"-J-Xmx$nativeImageBuilderXmx",
        "-H:+RemoveUnusedSymbols",
        "-H:CompilationExpirationPeriod=0",
        "-H:CompilationNoProgressPeriod=0"
      ) ++ watchdogOpts ++ nativeImageThreadOpts ++ staticOpt ++ muslOpt ++ clibPaths
    },
    nativeImageJvm := "graalvm-java23",
    nativeImageVersion := "23.0.2"
  )
  .dependsOn(protoJVM, coreJVM % "compile->compile;test->test")

lazy val proto =
  crossProject(JSPlatform, JVMPlatform)
    .crossType(CrossType.Pure)
    .in(file("proto"))
    .settings(
      name := "bosatsu-proto",
      moduleName := "compiler-proto",
      // ScalaPB-generated sources currently trigger -Wvalue-discard on builder APIs.
      // Keep strict warnings for handwritten code while silencing warnings in managed code.
      Compile / scalacOptions += "-Wconf:src=.*[/\\\\]src_managed[/\\\\].*:s",
      // sbt-protoc adds PB.protoSources to the resource directories, so the
      // .proto files are packaged without listing the directory again here.
      Compile / PB.targets := Seq(
        scalapb.gen(scala3Sources = true) -> (Compile / sourceManaged).value
      ),
      // The trick is in this line:
      Compile / PB.protoSources := Seq(
        (ThisBuild / baseDirectory).value / "proto" / "src" / "main" / "protobuf"
      ),
      libraryDependencies ++= Seq(
        "com.thesamet.scalapb" %% "scalapb-runtime" % scalapb.compiler.Version.scalapbVersion
      ),
      // Run the protoc that matches the protobuf-java ScalaPB is built against.
      PB.protocVersion := scalapb.compiler.Version.protobufVersion,
      commonSettings
    )

lazy val protoJs = proto.js
lazy val protoJVM = proto.jvm

// Decides the Int obligations of the recursion check. Pure Scala with no
// dependency on the rest of the compiler (only cats, which core uses too); z3
// is only used by its tests in core, to check that the two agree.
lazy val intdecide =
  crossProject(JSPlatform, JVMPlatform)
    .crossType(CrossType.Pure)
    .in(file("intdecide"))
    .settings(
      commonSettings,
      name := "bosatsu-intdecide",
      moduleName := "compiler-intdecide",
      scalacOptions += "-Yexplicit-nulls",
      // Scaladoc keeps state between runs in one JVM: documenting this
      // module first makes core's scaladoc, run next as part of `doc`, fail
      // with an NPE in SignatureBuilder on signatures that use this module's
      // types. Nothing reads this module's API docs, so none are generated.
      Compile / doc / sources := Seq.empty,
      libraryDependencies ++=
        Seq(
          cats.value,
          scalaCheck.value % Test,
          munit.value % Test,
          munitScalaCheck.value % Test
        )
    )
    .jsSettings(commonJsSettings)

lazy val intdecideJS = intdecide.js
lazy val intdecideJVM = intdecide.jvm

lazy val coreMainDependencies = Def.setting(
  Seq(
    blake3.value,
    sha.value,
    cats.value,
    catsCol.value,
    catsParse.value,
    decline.value,
    paiges.value,
    "com.thesamet.scalapb" %% "scalapb-runtime" % scalapb.compiler.Version.scalapbVersion
  )
)

lazy val coreMainCompileSettings = Seq(
  scalacOptions += "-Yexplicit-nulls",
  // See coreMacroInputPaths. CheckedNamesTest also expands these macros, so
  // the Compile option is inherited by Test to invalidate its compile cache.
  Compile / extraIncOptions +=
    coreMacroInputOption -> (ThisBuild / coreMacroInputDigest).value.toString,
  libraryDependencies ++= coreMainDependencies.value
)

lazy val predefBootstrap =
  project
    .in(file("predef_bootstrap"))
    .settings(
      strictCompilerSettings ++ coreMainCompileSettings ++ Seq(
        name := "bosatsu-predef-bootstrap",
        libraryDependencies ++= Seq(jna.value, nativeImageSdk.value),
        moduleName := "predef-bootstrap",
        publish / skip := true,
        publishArtifact := false,
        Compile / unmanagedSources ++= {
          val root = (ThisBuild / baseDirectory).value
          val productionPredefHelper =
            root / "core" / "src" / "main" / "scala" / "dev" / "bosatsu" / "PrecompiledPredef.scala"
          (coreJVM / Compile / unmanagedSources).value
            .filterNot(_ == productionPredefHelper)
        },
        Compile / unmanagedResourceDirectories := {
          val root = (ThisBuild / baseDirectory).value
          Seq(
            root / "core" / "src" / "main" / "resources",
            baseDirectory.value / "src" / "main" / "resources"
          )
        },
        generatePredef := Def.uncached {
          val fileConverter = (Global / Keys.fileConverter).value
          val classpath = (Compile / fullClasspath).value.map { entry =>
            fileConverter.toPath(entry.data)
          }
          val output =
            target.value / "predef-snapshot" / "PrecompiledPredefData.scala"
          (Compile / runner).value
            .run(
              "dev.bosatsu.GeneratePredef",
              classpath,
              Seq(output.getAbsolutePath),
              streams.value.log
            )
            .get
          output
        }
      )
    )
    // The bootstrap compiler reuses core's unmanaged sources only to generate
    // snapshots, so it should not duplicate core's coverage measurements.
    .settings(coverageEnabled := false)
    .dependsOn(baseJVM, protoJVM, intdecideJVM)

lazy val core =
  crossProject(JSPlatform, JVMPlatform)
    .crossType(CrossType.Pure)
    .in(file("core"))
    .settings(
      commonSettings ++ coreMainCompileSettings ++ Seq(
        name := "bosatsu-core",
        moduleName := "compiler-core",
        assembly / test := TestResult.Passed,
        libraryDependencies ++= Seq(
          scalawasiz3.value % Test,
          scalaCheck.value % Test,
          munit.value % Test,
          munitScalaCheck.value % Test
        )
      )
    )
    .dependsOn(base, proto, intdecide % "compile->compile;test->test")
    .jvmSettings(
      // The CLI assembly includes core's Java helpers and runs on the
      // rules_bosatsu JDK 17 even when sbt runs on a newer JDK.
      Compile / javacOptions ++= Seq("--release", "17"),
      libraryDependencies ++= Seq(jna.value, nativeImageSdk.value),
      // see reservedNamesDigest
      Test / extraTestDigests += (ThisBuild / reservedNamesDigest).value
    )
    .jsSettings(
      commonJsSettings
    )

lazy val coreJVM = core.jvm
lazy val coreJS =
  core.js.enablePlugins(ScalaJSPlugin)

coreJVM / generatePredefSources := Def.uncached {
  val snapshot = (predefBootstrap / generatePredef).value
  val output =
    (coreJVM / Compile / sourceManaged).value / "predef" / snapshot.getName
  IO.copyFile(snapshot, output, preserveLastModified = true)
  Seq(output)
}

coreJS / generatePredefSources := Def.uncached {
  val snapshot = (predefBootstrap / generatePredef).value
  val output =
    (coreJS / Compile / sourceManaged).value / "predef" / snapshot.getName
  IO.copyFile(snapshot, output, preserveLastModified = true)
  Seq(output)
}

coreJVM / Compile / sourceGenerators +=
  (coreJVM / generatePredefSources).taskValue

coreJS / Compile / sourceGenerators +=
  (coreJS / generatePredefSources).taskValue

lazy val cliJS =
  crossProject(JSPlatform)
    .crossType(CrossType.Pure)
    .in(file("cliJS"))
    .enablePlugins(BuildInfoPlugin)
    .settings(
      commonSettings,
      commonJsSettings,
      compilerBuildInfoSettings,
      name := "bosatsu-clijs",
      moduleName := "compiler-clijs",
      assembly / test := TestResult.Passed,
      mainClass := Some("dev.bosatsu.tool.Fs2Main"),
      libraryDependencies ++= Seq(
        fs2core.value,
        fs2io.value,
        catsEffect.value,
        http4sCore.value,
        http4sEmber.value,
        munit.value % Test
      )
    )
    .jsSettings(
      scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) },
      scalaJSLinkerConfig ~= { _.withSourceMap(false).withOptimizer(true) },
      mainClass := Some("dev.bosatsu.tool.Fs2Main"),
      scalaJSUseMainModuleInitializer := true
    )
    .dependsOn(base, core)

lazy val jsapi =
  crossProject(JSPlatform)
    .crossType(CrossType.Pure)
    .in(file("jsapi"))
    .enablePlugins(BuildInfoPlugin)
    .settings(
      commonSettings,
      commonJsSettings,
      compilerBuildInfoSettings,
      name := "bosatsu-jsapi",
      moduleName := "compiler-jsapi",
      assembly / test := TestResult.Passed,
      libraryDependencies ++=
        Seq(
          cats.value,
          decline.value,
          munit.value % Test,
          scalaCheck.value % Test
        )
    )
    .dependsOn(base, core)

lazy val jsapiJS = jsapi.js

// Build the playground's copy of core_alpha with the same compiler as the
// page, without fetching a release or depending on the CLI assembly.
lazy val jsuiBundle = (project in file("jsui/bundle"))
  .settings(
    commonSettings,
    name := "bosatsu-jsui-bundle",
    publish / skip := true,
    coverageEnabled := false
  )
  .dependsOn(coreJVM)

// jsui is browser-only: ff4s has no JVM build.
lazy val jsui =
  crossProject(JSPlatform)
    .crossType(CrossType.Pure)
    .in(file("jsui"))
    .enablePlugins(BuildInfoPlugin)
    .settings(
      commonSettings,
      commonJsSettings,
      compilerBuildInfoSettings,
      name := "bosatsu-jsui",
      moduleName := "compiler-jsui",
      libraryDependencies ++=
        Seq(
          cats.value,
          ff4s.value,
          scalaCheck.value % Test,
          munit.value % Test,
          munitScalaCheck.value % Test
        )
    )
    .jsSettings(
      scalaJSUseMainModuleInitializer := true,
      // index.html loads the UI with a plain <script> tag, and the linked
      // code has no npm imports, so Scala.js can emit the browser script
      // directly without a bundler.
      scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.NoModule) },
      // The deployed page is the single fullLinkJS file, with no source map.
      Compile / fullLinkJS / scalaJSLinkerConfig ~= { _.withSourceMap(false) }
    )
    .dependsOn(base, core)

lazy val jsuiJS = jsui.js

jsuiJS / generateCoreAlpha := Def.uncached {
  val converter = (Global / Keys.fileConverter).value
  val cp = (jsuiBundle / Compile / fullClasspath).value.map(entry =>
    converter.toPath(entry.data)
  )
  val workspace = (ThisBuild / baseDirectory).value / "test_workspace"
  val output =
    (jsuiJS / Compile / sourceManaged).value / "core-alpha" / "CoreAlphaData.scala"
  val inputs = Seq(output, workspace / "core_alpha_conf.json") ++
    (workspace ** "*.bosatsu").get().sortBy(_.getPath)
  (jsuiBundle / Compile / runner).value
    .run(
      "dev.bosatsu.GenerateCoreAlpha",
      cp,
      inputs.map(_.getAbsolutePath),
      streams.value.log
    )
    .get
  Seq(output)
}

jsuiJS / Compile / sourceGenerators += (jsuiJS / generateCoreAlpha).taskValue

lazy val bench = project
  .dependsOn(core.jvm)
  .settings(moduleName := "bosatsu-bench")
  .settings(commonSettings)
  .settings(
    publish := {},
    publishLocal := {},
    libraryDependencies ++=
      Seq(),
    publishArtifact := false
  )
  .settings(coverageEnabled := false)
  .enablePlugins(JmhPlugin)
