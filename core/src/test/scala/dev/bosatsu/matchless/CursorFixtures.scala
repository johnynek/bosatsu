package dev.bosatsu.matchless

/** Shared by the instrumented tests and the native/Python benchmark driver. */
private[matchless] object CursorFixtures {
  val source = """package CursorProbe
export (prefix, suffix, contains, split, segment, overlap, listsegment, between, unicode, headtail, one, main)

def prefix(s: String) -> Bool: s matches "http://${_}"
def suffix(s: String) -> Bool: s matches "${_}!"
def contains(s: String) -> Bool: s matches "${_}foo${_}"
def split(s: String) -> (String, String):
  match s:
    case "${k}=${v}": (k, v)
    case _: ("", "")
def segment(s: String) -> Bool: s matches "p${_}a${_}b"
def overlap(s: String) -> Bool: s matches "${_}aa${rest}" if rest matches ""
def listsegment(s: List[Char]) -> Bool: s matches [.'p', *_, .'a', *_, .'b']
def between(s: String) -> String:
  match s:
    case "p${_}aa${mid}ab": mid
    case _: "#"
def unicode(s: String) -> Bool: s matches "${_}👋👋${rest}" if rest matches "!"
def headtail(s: String) -> (Char, String):
  match s:
    case "$.{c}${rest}": (c, rest)
    case _: (.'?', "")
def one(s: String) -> Bool:
  match s:
    case "$.{c}": c matches .'👋'
    case _: False
main = (prefix, suffix, contains, split, segment, overlap, listsegment, between, unicode, headtail, one)
"""
}
