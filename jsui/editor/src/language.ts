import Parser from 'web-tree-sitter'
import highlights from '../../../syntax/tree-sitter-bosatsu/queries/highlights.scm'
import type { Capture, Point } from './tokens'

/** The highlight query of the grammar in `syntax/tree-sitter-bosatsu`, which
 *  is the one Neovim uses.
 */
export const highlightQuery: string = highlights

/** A text that has been read. It holds a tree in WebAssembly memory, which is
 *  not collected: whoever asked for it must `free` it.
 */
export interface Parsed {
  /** What the highlight query captures from `from` to `to`, ordered by where
   *  each node starts. A node that lies only partly between them is included.
   */
  captures(from: Point, to: Point): Capture[]
  free(): void
}

/** Reads Bosatsu with the tree-sitter grammar. */
export interface Highlighter {
  /** Reads a whole text. Tree-sitter recovers from what it cannot parse, so
   *  any text can be read.
   */
  parse(text: string): Parsed
}

/** Loads the tree-sitter runtime and the Bosatsu grammar.
 *
 *  @param runtime where `tree-sitter.wasm` is: a URL in a browser, a path
 *    under Node
 *  @param grammar where `tree-sitter-bosatsu.wasm` is, in the same way
 */
export async function loadHighlighter(
  runtime: string,
  grammar: string,
): Promise<Highlighter> {
  await Parser.init({ locateFile: () => runtime })
  const language = await Parser.Language.load(grammar)
  const parser = new Parser()
  parser.setLanguage(language)
  const query = language.query(highlightQuery)

  return {
    parse(text) {
      const tree = parser.parse(text)
      return {
        captures(from, to) {
          // The range is given as places and not as string indices: this
          // version of the runtime reads the `startIndex` and `endIndex`
          // options as offsets into its own two-byte encoding, twice what a
          // string index is.
          return query
            .captures(tree.rootNode, { startPosition: from, endPosition: to })
            .map(capture => ({
              name: capture.name,
              from: capture.node.startIndex,
              to: capture.node.endIndex,
            }))
        },
        free() {
          tree.delete()
        },
      }
    },
  }
}
