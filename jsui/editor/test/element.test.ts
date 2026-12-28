import assert from 'node:assert/strict'
import { join } from 'node:path'
import { before, test } from 'node:test'
import { fileURLToPath } from 'node:url'
import { JSDOM } from 'jsdom'
import type { EditorView } from '@codemirror/view'
import type { Highlighter } from '../src/language'

// The element is tried in a page that jsdom keeps in memory. A page has to be
// there before CodeMirror is loaded, since it looks at the browser it is in
// as it loads: so the modules that need one are imported in `before`.
const dom = new JSDOM('<!DOCTYPE html><body></body>', { pretendToBeVisual: true })
const page = dom.window
const document = page.document

const dist = fileURLToPath(new URL('..', import.meta.url))

// What the editor and the element expect a browser to have.
const browserGlobals = [
  'window',
  'Window',
  'document',
  'navigator',
  'HTMLElement',
  'Event',
  'Node',
  'MutationObserver',
  'getComputedStyle',
  'requestAnimationFrame',
  'cancelAnimationFrame',
] as const

let Editor: typeof EditorView
let viewOf: (editor: Element) => EditorView
let grammar: Highlighter

before(async () => {
  for (const name of browserGlobals) {
    Object.defineProperty(globalThis, name, {
      value: page[name],
      configurable: true,
      writable: true,
    })
  }
  // jsdom lays nothing out, and has no answer when the editor asks where a
  // piece of text is on screen: here, nowhere.
  Object.defineProperty(page.Range.prototype, 'getClientRects', { value: () => [] })
  Editor = (await import('@codemirror/view')).EditorView
  const { editorElement } = await import('../src/element')
  const { loadHighlighter } = await import('../src/language')

  grammar = await loadHighlighter(
    join(dist, 'tree-sitter.wasm'),
    join(dist, 'tree-sitter-bosatsu.wasm'),
  )
  page.customElements.define('with-grammar', editorElement(() => Promise.resolve(grammar)))
  page.customElements.define('without-grammar', editorElement(() => Promise.resolve(undefined)))

  viewOf = editor => {
    const shown = editor.querySelector<HTMLElement>('.cm-editor')
    assert.ok(shown !== null)
    const found = Editor.findFromDOM(shown)
    assert.ok(found !== null)
    return found
  }
})

// A text box in an element of the given name, in the page.
function mount(tag: string, text: string): { element: HTMLElement; area: HTMLTextAreaElement } {
  const element = document.createElement(tag)
  const area = document.createElement('textarea')
  area.textContent = text
  area.placeholder = 'Type here.'
  area.setAttribute('aria-label', 'Source')
  element.append(area)
  document.body.append(element)
  return { element, area }
}

// The grammar is put in after a promise: this waits for what is waiting now.
const settled = (): Promise<void> => new Promise(resolve => setTimeout(resolve, 0))

const lines = (element: Element): string[] =>
  Array.from(element.querySelectorAll('.cm-line'), line => line.textContent ?? '')

const drawn = (element: Element): [string, string][] =>
  Array.from(element.querySelectorAll('.cm-line span'), span => [
    span.textContent ?? '',
    span.className,
  ])

test('the editor takes the place of the text box, with its text and its names', () => {
  const { element, area } = mount('with-grammar', 'x = 1\ny = 2')
  assert.deepEqual(lines(element), ['x = 1', 'y = 2'])
  assert.equal(area.hidden, true)
  assert.equal(element.querySelector('.cm-content')?.getAttribute('aria-label'), 'Source')
  assert.equal(viewOf(element).state.doc.toString(), 'x = 1\ny = 2')
  element.remove()

  const empty = mount('with-grammar', '')
  assert.equal(empty.element.querySelector('.cm-placeholder')?.textContent, 'Type here.')
  empty.element.remove()
})

test('a change in the editor is written to the text box and announced there', () => {
  const { element, area } = mount('with-grammar', 'x = 1')
  const heard: string[] = []
  // Heard from outside the element, as a page listening to its text box would.
  document.body.addEventListener('input', event => {
    if (event.target === area) heard.push(area.value)
  })

  const view = viewOf(element)
  view.dispatch({ changes: { from: 5, insert: '0' } })
  view.dispatch({ changes: { from: 0, to: 1, insert: 'total' } })
  // Moving the caret changes no text, so nothing is said.
  view.dispatch({ selection: { anchor: 0 } })

  assert.deepEqual(heard, ['x = 10', 'total = 10'])
  assert.equal(area.value, 'total = 10')
  element.remove()
})

test('the text is drawn with the classes of the grammar, and again as it changes', async () => {
  const { element } = mount('with-grammar', 'def id(x): x')
  // Plain until the grammar is there.
  assert.deepEqual(drawn(element), [])
  await settled()
  assert.deepEqual(drawn(element), [
    ['def', 'tok-keyword'],
    ['id', 'tok-function'],
    ['(', 'tok-punctuation tok-punctuation-bracket'],
    ['x', 'tok-variable tok-variable-parameter'],
    [')', 'tok-punctuation tok-punctuation-bracket'],
    [':', 'tok-punctuation tok-punctuation-delimiter'],
    ['x', 'tok-variable'],
  ])

  // A change that leaves the text as long as it was, and so the lines on
  // screen where they were, is drawn too.
  viewOf(element).dispatch({ changes: { from: 0, to: 12, insert: 'id(x).add(x)' } })
  assert.deepEqual(drawn(element).slice(0, 6), [
    ['id', 'tok-function tok-function-call'],
    ['(', 'tok-punctuation tok-punctuation-bracket'],
    ['x', 'tok-variable'],
    [')', 'tok-punctuation tok-punctuation-bracket'],
    ['.', 'tok-punctuation tok-punctuation-delimiter'],
    ['add', 'tok-function tok-function-method tok-function-method-call'],
  ])

  viewOf(element).dispatch({ changes: { from: 0, to: 12, insert: '# gone\nBar' } })
  assert.deepEqual(drawn(element), [
    ['# gone', 'tok-comment'],
    ['Bar', 'tok-constructor'],
  ])
  element.remove()
})

test('lines that come on screen are drawn, and only those are asked for', async () => {
  const count = 2000
  const text = Array.from({ length: count }, (_, i) => `value_${i} = ${i}`).join('\n')
  const { element } = mount('with-grammar', text)
  await settled()
  const view = viewOf(element)

  // The editor keeps only the lines near the screen in the page.
  const atTop = lines(element)
  assert.ok(atTop.length < count / 2, `${atTop.length} lines in the page`)
  assert.equal(atTop[0], 'value_0 = 0')
  assert.deepEqual(drawn(element).slice(0, 3), [
    ['value_0', 'tok-variable'],
    ['=', 'tok-operator'],
    ['0', 'tok-number'],
  ])

  view.dispatch({ effects: Editor.scrollIntoView(view.state.doc.length) })
  const atEnd = lines(element)
  assert.ok(atEnd.length < count / 2, `${atEnd.length} lines in the page`)
  assert.equal(atEnd[atEnd.length - 1], `value_${count - 1} = ${count - 1}`)
  // The lines that came on screen have their three tokens each. (The line the
  // caret is on stays in the page too, off screen.)
  const shown = Array.from(element.querySelectorAll('.cm-line')).slice(-20)
  assert.deepEqual(
    shown.map(line => Array.from(line.querySelectorAll('span'), span => span.className)),
    shown.map(() => ['tok-variable', 'tok-operator', 'tok-number']),
  )
  element.remove()
})

test('without a grammar the editor works, with plain text', async () => {
  const { element, area } = mount('without-grammar', 'def id(x): x')
  await settled()
  assert.deepEqual(drawn(element), [])
  viewOf(element).dispatch({ changes: { from: 0, insert: '# ' } })
  assert.equal(area.value, '# def id(x): x')
  element.remove()
})

test('out of the page the text box is back; in it again, a new editor has the text', async () => {
  const { element, area } = mount('with-grammar', 'x = 1')
  viewOf(element).dispatch({ changes: { from: 5, insert: '2' } })

  element.remove()
  assert.equal(element.querySelector('.cm-editor'), null)
  assert.equal(area.hidden, false)
  assert.equal(area.value, 'x = 12')

  document.body.append(element)
  assert.equal(element.querySelectorAll('.cm-editor').length, 1)
  assert.deepEqual(lines(element), ['x = 12'])
  assert.equal(area.hidden, true)
  await settled()
  assert.deepEqual(drawn(element).slice(0, 1), [['x', 'tok-variable']])
  element.remove()
})

test('an element that left the page before the grammar came stays as it was', async () => {
  const { element, area } = mount('with-grammar', 'def id(x): x')
  element.remove()
  await settled()
  assert.equal(element.querySelector('.cm-editor'), null)
  assert.equal(area.hidden, false)
})

test('an element with no text box does nothing', () => {
  const element = document.createElement('with-grammar')
  document.body.append(element)
  assert.equal(element.childNodes.length, 0)
  element.remove()
})
