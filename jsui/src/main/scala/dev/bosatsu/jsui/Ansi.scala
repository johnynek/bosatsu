package dev.bosatsu.jsui

/** Reads the colors the compiler writes for a terminal, so the page can show
  * them without treating any compiler output as markup.
  */
object Ansi {
  enum Style derives CanEqual {
    case Plain
    case Red
    case Green
  }

  /** A run of text in one style. The text is never empty. */
  final case class Segment(style: Style, text: String) derives CanEqual

  // "Select graphic rendition": ESC [ numbers ;-separated m
  private val sgr = "\u001b\\[([0-9;]*)m".r

  private def styleAfter(current: Style, codes: String): Style =
    // The limit keeps a trailing empty code, which is a reset like any other.
    codes.split(";", -1).foldLeft(current) {
      case (_, "" | "0") => Style.Plain
      case (_, "31")     => Style.Red
      case (_, "32")     => Style.Green
      // The compiler writes no other code: one from elsewhere changes nothing.
      case (style, _) => style
    }

  // Text in the style of the newest run joins that run.
  private def add(
      newestFirst: List[Segment],
      style: Style,
      text: String
  ): List[Segment] =
    if (text.isEmpty) newestFirst
    else
      newestFirst match {
        case Segment(last, before) :: rest if last == style =>
          Segment(style, before + text) :: rest
        case _ => Segment(style, text) :: newestFirst
      }

  /** The text with its color codes taken out, as runs of one style each. No
    * two neighbors have the same style.
    */
  def parse(str: String): List[Segment] = {
    val start: (List[Segment], Style, Int) = (Nil, Style.Plain, 0)
    val (runs, style, position) =
      sgr.findAllMatchIn(str).foldLeft(start) {
        case ((runs, style, position), code) =>
          (
            add(runs, style, str.substring(position, code.start)),
            styleAfter(style, code.group(1)),
            code.end
          )
      }
    add(runs, style, str.substring(position)).reverse
  }

  /** The text alone. */
  def plain(str: String): String =
    sgr.replaceAllIn(str, "")
}
