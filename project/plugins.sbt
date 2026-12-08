addSbtPlugin("com.eed3si9n" % "sbt-assembly" % "2.5.0")
addSbtPlugin("com.github.sbt" % "sbt-dynver" % "5.2.0")
addSbtPlugin("com.eed3si9n" % "sbt-buildinfo" % "0.14.0")
addSbtPlugin("com.lightbend.paradox" % "sbt-paradox" % "0.11.1")
addSbtPlugin("com.thesamet" % "sbt-protoc" % "1.1.0-RC3")
addSbtPlugin("com.github.sbt" % "sbt-git" % "3.0.0")
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")
addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.23.0")
addSbtPlugin("org.scalameta" % "sbt-native-image" % "0.7.0")
addSbtPlugin("org.scalameta" % "sbt-scalafmt" % "2.6.2")
addSbtPlugin("org.scoverage" % "sbt-scoverage" % "2.4.4")
addSbtPlugin("com.github.sbt" % "sbt-jmh" % "0.4.9")
addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")
// The gRPC client for sbt 2's remote build cache. It does nothing unless
// Global / remoteCache is set, which build.sbt does only when
// BUILDBUDDY_API_KEY is in the environment.
addRemoteCachePlugin

// This is adding this compiler plugin as a dependency for the build, not the code itself.
// Keep it on a ScalaPB release whose protoc-gen uses the same protoc-bridge as
// sbt-protoc above (0.10.x), and whose scalapb-runtime uses the protobuf-java in
// Dependencies.protobufJava (4.x): sbt fails the build on the first mismatch,
// and the second one only shows up at run time.
libraryDependencies += "com.thesamet.scalapb" %% "compilerplugin" % "1.0.0-alpha.8"
