package dev.bosatsu

import java.io.Console
import java.lang.{Boolean => JBoolean}

/** The JVM's one fact for Bosatsu/IO/Terminal: whether its console is a
  * terminal.
  *
  * The JDK cannot ask about one descriptor. From JDK 22 a Console says whether
  * it is a terminal, which is true only when both stdin and stdout are. An
  * older JDK has no such question, and whether it has a console at all is not
  * an answer on every one of them, so there it is never true.
  */
private[bosatsu] object JvmTerminal {

  /** The public method of `cls` with this name and no arguments, as a question
    * that is true only when the method answers true. None when `cls` has no
    * such method. A method that cannot be called, throws, or answers anything
    * else is a question with the answer false.
    */
  def booleanQuery[C](cls: Class[C], name: String): Option[C => Boolean] =
    try {
      val method = cls.getMethod(name)
      Some { (c: C) =>
        try JBoolean.TRUE.equals(method.invoke(c))
        catch { case _: ReflectiveOperationException => false }
      }
    } catch { case _: NoSuchMethodException => None }

  // Console.isTerminal arrived in JDK 22 and this code is compiled against
  // JDK 17, so the method is found by name. The native image is built from
  // JDK 23, where reflect-config.json registers it.
  private val askConsole: Option[Console => Boolean] =
    booleanQuery(classOf[Console], "isTerminal")

  /** True only when there is a console, it can be asked, and it says it is a
    * terminal. `isTerminal` is None on a JDK that cannot ask.
    */
  def consoleIsTerminal[C](
      console: Option[C],
      isTerminal: Option[C => Boolean]
  ): Boolean =
    (console, isTerminal) match {
      case (Some(c), Some(ask)) => ask(c)
      case _                    => false
    }

  def isTerminal(h: Value): Value =
    PredefImpl.prog_core_is_terminal(
      h,
      () => consoleIsTerminal(Option(System.console()), askConsole)
    )
}
