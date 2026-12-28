import assert from 'node:assert/strict'
import { readFileSync, readdirSync } from 'node:fs'
import { join } from 'node:path'
import { before, test } from 'node:test'
import { fileURLToPath } from 'node:url'
import { type Highlighter, highlightQuery, loadHighlighter } from '../src/language'
import { type Capture, type Point, captureNames, classesOf, tokensOf } from '../src/tokens'

// The tests are built into dist/test, beside what the page is served.
const dist = fileURLToPath(new URL('..', import.meta.url))
const editor = join(dist, '..')
const jsui = join(editor, '..')
const repo = join(jsui, '..')

let highlighter: Highlighter

before(async () => {
  highlighter = await loadHighlighter(
    join(dist, 'tree-sitter.wasm'),
    join(dist, 'tree-sitter-bosatsu.wasm'),
  )
})

const start: Point = { row: 0, column: 0 }

function endOf(text: string): Point {
  return {
    row: text.split('\n').length - 1,
    column: text.length - (text.lastIndexOf('\n') + 1),
  }
}

function capturesBetween(text: string, from: Point, to: Point): Capture[] {
  const parsed = highlighter.parse(text)
  try {
    return parsed.captures(from, to)
  } finally {
    parsed.free()
  }
}

const capturesOf = (text: string): Capture[] => capturesBetween(text, start, endOf(text))

// Each token of a text as the text it covers and the classes it is drawn with.
function drawn(text: string): [string, string][] {
  return tokensOf(capturesOf(text)).map(token => [
    text.slice(token.from, token.to),
    token.classes,
  ])
}

const keyword = 'tok-keyword'
const type = 'tok-type'
const variable = 'tok-variable'
const operator = 'tok-operator'
const bracket = 'tok-punctuation tok-punctuation-bracket'
const delimiter = 'tok-punctuation tok-punctuation-delimiter'

test('a definition with a match', () => {
  const text = [
    'def fee(delivery: Delivery) -> Int:',
    '  match delivery:',
    '    case Pickup: 0',
    '    case Shipping: 5',
    '',
  ].join('\n')
  assert.deepEqual(drawn(text), [
    ['def', keyword],
    ['fee', variable],
    ['(', bracket],
    ['delivery', variable],
    [':', delimiter],
    ['Delivery', type],
    [')', bracket],
    ['->', operator],
    ['Int', type],
    [':', delimiter],
    ['match', keyword],
    ['delivery', variable],
    [':', delimiter],
    ['case', keyword],
    ['Pickup', type],
    [':', delimiter],
    ['0', 'tok-number'],
    ['case', keyword],
    ['Shipping', type],
    [':', delimiter],
    ['5', 'tok-number'],
  ])
})

test('comments, strings, characters and lists', () => {
  assert.deepEqual(drawn('# a note\nxs = ["a b", .\'c\', 0x1F]\n'), [
    ['# a note', 'tok-comment'],
    ['xs', variable],
    ['[', bracket],
    ['"a b"', 'tok-string'],
    [',', delimiter],
    [".'c'", 'tok-string tok-string-special'],
    [',', delimiter],
    ['0x1F', 'tok-number'],
    [']', bracket],
  ])
})

// What the grammar does not name yet is left plain. These are here so that a
// grammar that learns them is noticed, and the page's colors looked at again.
test('package names, dotted names and spliced names are not tokens yet', () => {
  assert.deepEqual(drawn('package Demo/Main\n\nfrom Demo/Util import square\n'), [
    ['package', keyword],
    ['from', keyword],
    ['import', keyword],
    ['square', variable],
  ])
  assert.deepEqual(drawn('y = x.add(1)\n'), [
    ['y', variable],
    ['(', bracket],
    ['1', 'tok-number'],
    [')', bracket],
  ])
  assert.deepEqual(drawn('[head, *tail] = xs\n'), [
    ['[', bracket],
    ['head', variable],
    [',', delimiter],
    [']', bracket],
    ['xs', variable],
  ])
})

test('positions are string indices, whatever the characters before them', () => {
  // A character outside the basic plane is two code units, and three or four
  // bytes in the encodings a parser might count in.
  const text = '# déjà vu 🎉🎉\nname = "日本語 🎉"\nmatch name:\n'
  assert.deepEqual(drawn(text), [
    ['# déjà vu 🎉🎉', 'tok-comment'],
    ['name', variable],
    ['"日本語 🎉"', 'tok-string'],
    ['match', keyword],
    ['name', variable],
    [':', delimiter],
  ])
})

test('text that is not Bosatsu yet is still drawn', () => {
  const tokens = drawn('def (((\n  match \n"open\nstruct Foo(a: Int\n')
  assert.ok(tokens.some(([text, classes]) => text === 'def' && classes === keyword))
  assert.ok(tokens.some(([text, classes]) => text === 'struct' && classes === keyword))
  assert.ok(tokens.some(([text, classes]) => text === 'Foo' && classes === type))
  assert.deepEqual(drawn(''), [])
})

function sources(dir: string): string[] {
  return readdirSync(dir, { recursive: true, encoding: 'utf8' })
    .filter(file => file.endsWith('.bosatsu'))
    .map(file => join(dir, file))
    .sort()
}

const workspace = sources(join(repo, 'test_workspace'))

test('every source in test_workspace gives tokens the editor can draw', () => {
  assert.ok(workspace.length > 50, `found only ${workspace.length} sources`)
  for (const file of workspace) {
    const text = readFileSync(file, 'utf8')
    const tokens = tokensOf(capturesOf(text))
    assert.ok(tokens.length > 0, file)
    let from = 0
    for (const token of tokens) {
      // In order of where they start, inside the text, and never empty.
      assert.ok(token.from >= from, `${file} at ${token.from}`)
      assert.ok(token.from < token.to && token.to <= text.length, `${file} at ${token.from}`)
      assert.ok(token.classes.startsWith('tok-'), `${file} at ${token.from}`)
      from = token.from
    }
  }
})

test('the captures of some lines are those of the whole text that touch them', () => {
  // A line with characters of every width comes first, so that a place
  // counted in the wrong unit lands somewhere else.
  const texts = ['# 🎉 déjà 日本語\n' + readFileSync(workspace[0], 'utf8')].concat(
    workspace.slice(1, 12).map(file => readFileSync(file, 'utf8')),
  )
  for (const text of texts) {
    const lines = text.split('\n')
    const lineStart = (row: number): number =>
      lines.slice(0, row).reduce((sum, line) => sum + line.length + 1, 0)
    const whole = capturesOf(text)
    const last = lines.length - 1
    const spans = [
      [0, 1],
      [0, Math.min(5, last)],
      [Math.min(1, last), Math.min(4, last)],
      [last >> 1, Math.min((last >> 1) + 7, last)],
      [Math.max(last - 3, 0), last],
    ]
    for (const [first, end] of spans) {
      const from = lineStart(first)
      const to = lineStart(end)
      assert.deepEqual(
        capturesBetween(text, { row: first, column: 0 }, { row: end, column: 0 }),
        whole.filter(capture => capture.to > from && capture.from < to),
        `lines ${first} to ${end}`,
      )
    }
  }
})

test('every capture the query can make has a style in the page', () => {
  const css = readFileSync(join(jsui, 'app.css'), 'utf8')
  const names = captureNames(highlightQuery)
  assert.ok(names.includes('keyword') && names.includes('comment'), names.join(' '))
  for (const name of names) {
    // A rule for any of its classes will do: the general one covers it.
    const styled = classesOf(name)
      .split(' ')
      .some(cls => new RegExp(`\\.${cls}(?![A-Za-z0-9_-])`).test(css))
    assert.ok(styled, `app.css has no rule for a class of @${name}`)
  }
})

test('the grammar is compiled by the version of tree-sitter that runs it', () => {
  const pinned = JSON.parse(readFileSync(join(editor, 'package.json'), 'utf8'))
  assert.equal(
    pinned.devDependencies['tree-sitter-cli'],
    pinned.dependencies['web-tree-sitter'],
  )
})
