package dev.bosatsu.jsui

import cats.{Order, Show}

/** The name of a saved branch: one to [[BranchName.maxLength]] of the
  * characters that a storage key and a menu both show plainly.
  */
opaque type BranchName = String

object BranchName {
  val maxLength: Int = 64

  /** Why a string is not a branch name. */
  enum Invalid derives CanEqual {
    case Empty
    case TooLong(length: Int)
    case BadCharacter(char: Char)

    def message: String =
      this match {
        case Empty           => "a branch needs a name"
        case TooLong(length) =>
          s"a branch name has at most $maxLength characters, this one has $length"
        case BadCharacter(char) =>
          s"a branch name is made of letters, digits, '-', '_', '.' and '/', not '$char'"
      }
  }

  private def allowed(c: Char): Boolean =
    (('a' <= c) && (c <= 'z')) ||
      (('A' <= c) && (c <= 'Z')) ||
      (('0' <= c) && (c <= '9')) ||
      (c == '-') || (c == '_') || (c == '.') || (c == '/')

  /** Space around the name is not part of it. */
  def parse(str: String): Either[Invalid, BranchName] = {
    val name = str.trim
    if (name.isEmpty) Left(Invalid.Empty)
    else if (name.length > maxLength) Left(Invalid.TooLong(name.length))
    else
      name.find(c => !allowed(c)) match {
        case Some(c) => Left(Invalid.BadCharacter(c))
        case None    => Right(name)
      }
  }

  /** The branch a first visit starts on. */
  val main: BranchName = "main"

  extension (name: BranchName) {
    def asString: String = name
  }

  given order: Order[BranchName] = Order[String]
  given ordering: Ordering[BranchName] = order.toOrdering
  given show: Show[BranchName] = Show.show(name => name)
  given canEqual: CanEqual[BranchName, BranchName] = CanEqual.derived
}
