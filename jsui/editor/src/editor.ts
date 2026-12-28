import { defaultKeymap, history, historyKeymap, indentWithTab } from '@codemirror/commands'
import { indentUnit } from '@codemirror/language'
import { Compartment, EditorState, type Extension, type Text } from '@codemirror/state'
import {
  Decoration,
  type DecorationSet,
  EditorView,
  ViewPlugin,
  type ViewUpdate,
  keymap,
  placeholder,
} from '@codemirror/view'
import type { Highlighter, Parsed } from './language'
import { type Point, tokensOf } from './tokens'

function pointAt(doc: Text, position: number): Point {
  const line = doc.lineAt(position)
  return { row: line.number - 1, column: position - line.from }
}

/** Draws the text with the classes the highlighter gives it.
 *
 *  The whole text is read again after each change, which takes about a
 *  millisecond for a hundred lines and six for the 1,400 lines of the largest
 *  source in `test_workspace`. Only the lines on screen are then asked for
 *  their tokens, so drawing does not grow with the text.
 */
export function highlighting(highlighter: Highlighter): Extension {
  return ViewPlugin.fromClass(
    class {
      private parsed: Parsed
      decorations: DecorationSet

      constructor(view: EditorView) {
        this.parsed = highlighter.parse(view.state.doc.toString())
        this.decorations = this.draw(view)
      }

      update(update: ViewUpdate): void {
        if (update.docChanged) {
          this.parsed.free()
          this.parsed = highlighter.parse(update.state.doc.toString())
        }
        if (update.docChanged || update.viewportChanged) {
          this.decorations = this.draw(update.view)
        }
      }

      destroy(): void {
        this.parsed.free()
      }

      private draw(view: EditorView): DecorationSet {
        const doc = view.state.doc
        const { from, to } = view.viewport
        const tokens = tokensOf(this.parsed.captures(pointAt(doc, from), pointAt(doc, to)))
        return Decoration.set(
          tokens.map(token =>
            Decoration.mark({ class: token.classes }).range(token.from, token.to),
          ),
          // Put them in the order a set wants, whatever order they came in.
          true,
        )
      }
    },
    { decorations: plugin => plugin.decorations },
  )
}

// How the editor sits in the page. The colors are the page's own variables,
// so the editor follows its light and dark themes; the classes of the tokens
// are styled by the page's stylesheet.
const theme = EditorView.theme({
  '&': {
    flex: '1',
    minWidth: '0',
    minHeight: '0',
    color: 'var(--text)',
    backgroundColor: 'var(--bg)',
  },
  '&.cm-focused': { outline: 'none' },
  '.cm-scroller': {
    fontFamily: 'var(--mono)',
    fontSize: '13.5px',
    lineHeight: '1.6',
  },
  '.cm-content': { padding: '14px 0', caretColor: 'var(--text)' },
  '.cm-line': { padding: '0 16px' },
  '.cm-placeholder': { color: 'var(--muted)' },
})

/** What an editor is made with. */
export interface EditorOptions {
  /** The text it starts with. */
  readonly text: string
  /** Shown while it is empty. */
  readonly hint: string
  /** What a screen reader calls it. */
  readonly label: string
  /** Where the highlighting goes once the grammar has loaded; until then the
   *  text is plain.
   */
  readonly language: Compartment
  /** Told the whole text each time it changes. */
  readonly onChange: (text: string) => void
}

/** An editor in `parent`. */
export function createEditor(parent: HTMLElement, options: EditorOptions): EditorView {
  return new EditorView({
    parent,
    state: EditorState.create({
      doc: options.text,
      extensions: [
        history(),
        // Bosatsu blocks are indented, so Tab indents and does not leave the
        // editor. The default keys keep a way out for the keyboard: Ctrl-m
        // (Shift-Alt-m on a Mac) turns that off and on.
        keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
        indentUnit.of('  '),
        EditorState.tabSize.of(2),
        placeholder(options.hint),
        EditorView.contentAttributes.of({ 'aria-label': options.label }),
        theme,
        options.language.of([]),
        EditorView.updateListener.of(update => {
          if (update.docChanged) options.onChange(update.state.doc.toString())
        }),
      ],
    }),
  })
}
