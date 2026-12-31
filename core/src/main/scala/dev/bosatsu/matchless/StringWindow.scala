package dev.bosatsu.matchless

import StringFindMode.{Anywhere, Prefix, Suffix}

/** A literal window with optional anchors and at most one interior search. Only
  * the final slices can escape. Each cursor must be private to the predicate,
  * and each read must use the same immutable subject.
  */
object StringWindow {

  /** Match prefix and suffix at opposite ends of owner without overlap. Find
    * the first middle entirely between them. An empty middle matches at the end
    * of prefix. On success, write the two gaps on either side of middle to the
    * requested cells, excluding the anchors and middle. On failure, leave both
    * cells untouched.
    */
  final case class Plan(
      owner: Capture,
      prefix: String,
      middle: String,
      suffix: String,
      before: Option[LocalAnonMut],
      after: Option[LocalAnonMut]
  )

  def unapply[A](test: BoolExpr[A]): Option[Plan] = {
    def tail(
        owner: Capture,
        prefix: String,
        start: CheapExpr[Nothing],
        rest: BoolExpr[A]
    ): Option[Plan] = {
      def interior(
          limit: Option[LocalAnonMut],
          suffix: String,
          body: BoolExpr[A]
      ): Option[Plan] =
        body match {
          case StringFind(Anywhere, `owner`, `start`, `limit`, m, None, None) =>
            Some(Plan(owner, prefix, m, suffix, None, None))
          case LetMutBool(
                at,
                LetMutBool(
                  end,
                  And(
                    StringFind(
                      Anywhere,
                      `owner`,
                      `start`,
                      `limit`,
                      m,
                      Some(i),
                      Some(j)
                    ),
                    And(
                      SetMut(l, StringSlice(`owner`, `start`, Some(to))),
                      SetMut(r, StringSlice(`owner`, from, `limit`))
                    )
                  )
                )
              )
              if at == i && at == to && end == j && end == from &&
                List(at, end, l, r).distinct.size == 4 &&
                List(at, end, l, r)
                  .forall(x => x != start && !limit.contains(x)) =>
            Some(Plan(owner, prefix, m, suffix, Some(l), Some(r)))
          case LetMutBool(
                end,
                And(
                  StringFind(
                    Anywhere,
                    `owner`,
                    `start`,
                    `limit`,
                    m,
                    None,
                    Some(out)
                  ),
                  SetMut(dest, StringSlice(`owner`, from, `limit`))
                )
              )
              if end == out && end == from && end != start && !limit.contains(
                end
              ) &&
                dest != start && dest != end && !limit.contains(dest) =>
            Some(Plan(owner, prefix, m, suffix, None, Some(dest)))
          case SetMut(dest, StringSlice(`owner`, `start`, `limit`))
              if dest != start && !limit.contains(dest) =>
            Some(Plan(owner, prefix, "", suffix, None, Some(dest)))
          case _ => None
        }

      rest match {
        case StringFind(Suffix, `owner`, `start`, None, s, None, None) =>
          Some(Plan(owner, prefix, "", s, None, None))
        case LetMutBool(
              stop,
              And(
                StringFind(Suffix, `owner`, `start`, None, s, Some(out), None),
                body
              )
            ) if stop == out && stop != start =>
          interior(Some(stop), s, body)
        case _ => interior(None, "", rest)
      }
    }

    test match {
      case StringFind(
            Prefix,
            owner: Capture,
            CursorZero,
            None,
            p,
            None,
            None
          ) =>
        Some(Plan(owner, p, "", "", None, None))
      case LetMutBool(
            start,
            And(
              StringFind(
                Prefix,
                owner: Capture,
                CursorZero,
                None,
                p,
                None,
                Some(out)
              ),
              rest
            )
          ) if start == out =>
        tail(owner, p, start, rest)
      case LetMutBool(
            _,
            LetMutBool(
              _,
              And(StringFind(Anywhere, owner: Capture, _, _, _, _, _), _)
            )
          ) =>
        tail(owner, "", CursorZero, test)
      case LetMutBool(
            _,
            And(StringFind(_, owner: Capture, _, _, _, _, _), _)
          ) =>
        tail(owner, "", CursorZero, test)
      case StringFind(_, owner: Capture, _, _, _, _, _) =>
        tail(owner, "", CursorZero, test)
      case _ => None
    }
  }

  /** Read the first code point and store the remaining string on success. The
    * returned step omits the private cursor consumed by the slice.
    */
  object HeadTail {
    def unapply[A](test: BoolExpr[A]): Option[(StringNext[A], LocalAnonMut)] =
      test match {
        case LetMutBool(
              end,
              And(
                step @ StringNext(
                  StringNextMode.Advance,
                  owner: Capture,
                  CursorZero,
                  ch,
                  Some(out)
                ),
                SetMut(rest, StringSlice(s, from, None))
              )
            )
            if end == out && end == from && owner == s && end != rest &&
              !ch.contains(end) && !ch.contains(rest) =>
          Some((step.copy(end = None), rest))
        case _ => None
      }
  }

  /** Replace a whole-string character capture used only for literal equality
    * with a comparison of the original string.
    */
  object ExactChar {
    import dev.bosatsu.Lit
    import Expr.{FalseExpr, TrueExpr}

    def unapply[A](expr: Expr[A]): Option[Compare[Nothing]] =
      expr match {
        case LetMut(
              cell,
              If(
                StringNext(
                  StringNextMode.RequireEnd,
                  owner: Capture,
                  CursorZero,
                  Some(out),
                  None
                ),
                Let(
                  Right(name),
                  read: LocalAnonMut,
                  If(
                    Compare(
                      BuiltinCompareDomain.CharDomain,
                      Local(arg),
                      CompareRel.Eq,
                      Literal(Lit.Chr(ch))
                    ),
                    TrueExpr,
                    FalseExpr
                  )
                ),
                FalseExpr
              )
            ) if cell == out && cell == read && name == arg =>
          Some(Compare.literal(owner, CompareRel.Eq, Lit.Str(ch)))
        case _ => None
      }
  }
}
