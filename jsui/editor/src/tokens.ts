// What the highlight query says about a text, as plain values: nothing here
// knows about tree-sitter, CodeMirror or the page.

/** A place in a text: a line, counted from 0, and a column in that line,
 *  counted in UTF-16 code units like any JavaScript string index.
 */
export interface Point {
  readonly row: number
  readonly column: number
}

/** One node a highlight query captured: its capture name, such as
 *  `punctuation.bracket`, and where the node is in the text, as string
 *  indices.
 */
export interface Capture {
  readonly name: string
  readonly from: number
  readonly to: number
}

/** A stretch of text and the CSS classes to draw it with. */
export interface Token {
  readonly from: number
  readonly to: number
  readonly classes: string
}

const classPrefix = 'tok-'

/** The classes for a capture name: one for each dotted prefix, so a rule for
 *  `.tok-punctuation` also styles `punctuation.bracket`, and a rule for
 *  `.tok-punctuation-bracket` can then refine it.
 */
export function classesOf(name: string): string {
  const parts = name.split('.')
  return parts
    .map((_, i) => classPrefix + parts.slice(0, i + 1).join('-'))
    .join(' ')
}

/** The capture names a query uses, each once, in the order they first appear.
 */
export function captureNames(query: string): string[] {
  // A `;` starts a comment that runs to the end of its line.
  const code = query.replace(/;[^\n]*/g, '')
  const names = Array.from(code.matchAll(/@([A-Za-z_][A-Za-z0-9_.-]*)/g), m => m[1])
  return names.filter((name, i) => names.indexOf(name) === i)
}

/** The tokens to draw for a list of captures, one for each node, in the order
 *  the nodes were first captured.
 *
 *  An empty node draws nothing. When patterns capture the same node more than
 *  once the last one wins, which is how tree-sitter reads a highlight query.
 *  Tokens may nest, a node inside another: both are kept.
 */
export function tokensOf(captures: readonly Capture[]): Token[] {
  // A map keeps its keys in the order they were first set.
  const byNode = new Map<string, Token>()
  for (const capture of captures) {
    if (capture.from < capture.to) {
      byNode.set(`${capture.from}:${capture.to}`, {
        from: capture.from,
        to: capture.to,
        classes: classesOf(capture.name),
      })
    }
  }
  return Array.from(byNode.values())
}
