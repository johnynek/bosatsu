package dev.bosatsu

import java.io.IOException
import java.math.BigInteger
import java.net.InetAddress
import java.nio.charset.CharacterCodingException
import java.nio.file.{Files, NoSuchFileException, Path, Paths}

/** The JVM's answers for Bosatsu/IO/System.
  *
  * Each choice among host sources is a function of what the host reported, so
  * tests cover every branch without changing the environment of the running
  * JVM.
  */
private[bosatsu] object JvmSystem {
  import PredefImpl.{
    fileEffect,
    hostText,
    isUnicode,
    pathValue,
    prog_effect,
    prog_pure
  }
  import Value.{Str, Tuple, UnitValue, VInt, VOption}

  private val windows = Platform.detectOs() eq OsPlatformId.Windows

  private def env(name: String): Option[String] = Option(System.getenv(name))

  private def property(name: String): Option[String] =
    Option(System.getProperty(name))

  /** The working directory, or NoSuchFileException when it is gone.
    *
    * The JVM answers from the directory it started in and does not notice that
    * the directory was removed. The other backends ask the host, which fails,
    * so look before answering.
    */
  def existingDirectory(dir: Path): Path =
    if (Files.isDirectory(dir)) dir
    else throw new NoSuchFileException(dir.toString)

  /** The home directory: the variable when it is set and not empty, then the
    * JVM's user.home.
    *
    * The JVM takes user.home from the account database and never reads $HOME,
    * so the variable has to come first for this backend to follow the rule the
    * other three do. A path that is not absolute is not a home directory: the
    * JVM reports "?" when the account has no entry.
    */
  def homePath(
      fromEnv: Option[String],
      userHome: Option[String]
  ): Option[Path] =
    fromEnv
      .filter(_.nonEmpty)
      .orElse(userHome.filter(_.nonEmpty))
      .map(Paths.get(_))
      .filter(_.isAbsolute)

  /** The host's name: the variable when it is set and not empty, then the
    * kernel's record of it, then the lookup.
    *
    * InetAddress.getLocalHost resolves the name it returns. That can take
    * seconds, and it fails for a name that does not resolve, which a host name
    * need not do. So it is the last resort. Shells set HOSTNAME but few export
    * it, so the variable alone would leave most calls to the lookup.
    */
  def hostName(
      fromEnv: Option[String],
      kernel: () => Option[String],
      lookup: () => String
  ): String =
    fromEnv
      .filter(_.nonEmpty)
      .orElse(kernel().filter(_.nonEmpty))
      .getOrElse(lookup())

  /** What gethostname returns, which Linux publishes in this file. None on a
    * host that has no such file or will not let it be read.
    */
  def kernelHostName(file: Path): Option[String] =
    try Some(Files.readString(file).trim)
    catch {
      // A name that is not text is an error, not a missing file.
      case e: CharacterCodingException => throw e
      case _: IOException              => None
    }

  private val kernelHostNameFile = Paths.get("/proc/sys/kernel/hostname")

  /** A host name as a Bosatsu String, or CharacterCodingException when it is
    * not text
    */
  def textValue(name: String): Value =
    if (isUnicode(name)) Str(name)
    else throw new CharacterCodingException

  val workingDir: Value =
    fileEffect("working_dir") {
      val dir = existingDirectory(Paths.get("").toAbsolutePath)
      Right(pathValue(JvmPathBytes.fromPath(dir)))
    }

  val homeDir: Value =
    fileEffect("home_dir") {
      val home =
        homePath(
          env(if (windows) "USERPROFILE" else "HOME"),
          property("user.home")
        )
      Right(home match {
        case Some(path) => VOption.some(pathValue(JvmPathBytes.fromPath(path)))
        case None       => VOption.none
      })
    }

  val hostname: Value =
    fileEffect("hostname") {
      Right(
        textValue(
          hostName(
            env(if (windows) "COMPUTERNAME" else "HOSTNAME"),
            () => kernelHostName(kernelHostNameFile),
            () => InetAddress.getLocalHost.getHostName
          )
        )
      )
    }

  val processId: Value =
    prog_effect(
      UnitValue,
      _ => prog_pure(VInt(BigInteger.valueOf(ProcessHandle.current().pid())))
    )

  // availableProcessors is at least one, and follows the CPU affinity and
  // the container limits the JVM detects.
  val availableParallelism: Value =
    prog_effect(
      UnitValue,
      _ => prog_pure(VInt(Runtime.getRuntime.availableProcessors()))
    )

  val nativePlatform: Value =
    prog_effect(
      UnitValue,
      _ =>
        prog_pure(
          Tuple(
            Str(hostText(property("os.name").getOrElse(""))),
            Str(hostText(property("os.arch").getOrElse("")))
          )
        )
    )
}
