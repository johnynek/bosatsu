import { editorElement } from './element'
import { type Highlighter, loadHighlighter } from './language'

// The page's script. Defining the element turns each `<bosatsu-editor>` the
// page has, or goes on to make, into an editor.

// The grammar's two files sit beside the page.
const beside = (file: string): string => new URL(file, document.baseURI).href

// It is loaded once, when the first editor asks for it.
let loading: Promise<Highlighter | undefined> | undefined

function grammar(): Promise<Highlighter | undefined> {
  loading ??= loadHighlighter(
    beside('tree-sitter.wasm'),
    beside('tree-sitter-bosatsu.wasm'),
  ).catch((problem: unknown) => {
    // The editor works without colors.
    console.warn('Bosatsu syntax highlighting is not available:', problem)
    return undefined
  })
  return loading
}

customElements.define('bosatsu-editor', editorElement(grammar))
