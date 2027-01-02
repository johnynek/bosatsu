import assert from 'node:assert/strict'
import { test } from 'node:test'
import { type Capture, captureNames, classesOf, tokensOf } from '../src/tokens'

test('a capture name gives a class for each dotted prefix', () => {
  assert.equal(classesOf('keyword'), 'tok-keyword')
  assert.equal(
    classesOf('punctuation.bracket'),
    'tok-punctuation tok-punctuation-bracket',
  )
  assert.equal(classesOf('a.b.c'), 'tok-a tok-a-b tok-a-b-c')
})

test('the capture names of a query, each once, comments left out', () => {
  const query = `
    (comment) @comment ; not @this
    ; nor @that
    (keyword) @keyword
    (package_declaration "package" @keyword)
    ["(" ")"] @punctuation.bracket
    (character) @string.special
  `
  assert.deepEqual(captureNames(query), [
    'comment',
    'keyword',
    'punctuation.bracket',
    'string.special',
  ])
  assert.deepEqual(captureNames(''), [])
})

const capture = (name: string, from: number, to: number): Capture => ({ name, from, to })

test('captures become tokens in the order they came', () => {
  assert.deepEqual(
    tokensOf([capture('keyword', 0, 3), capture('variable', 4, 7), capture('number', 10, 11)]),
    [
      { from: 0, to: 3, classes: 'tok-keyword' },
      { from: 4, to: 7, classes: 'tok-variable' },
      { from: 10, to: 11, classes: 'tok-number' },
    ],
  )
  assert.deepEqual(tokensOf([]), [])
})

test('an empty node draws nothing', () => {
  assert.deepEqual(tokensOf([capture('keyword', 3, 3), capture('number', 5, 4)]), [])
})

test('the last capture of a node is the one drawn', () => {
  assert.deepEqual(
    tokensOf([
      capture('variable', 4, 7),
      capture('function', 4, 7),
      capture('function.definition', 4, 7),
      capture('number', 8, 9),
    ]),
    [
      { from: 4, to: 7, classes: 'tok-function tok-function-definition' },
      { from: 8, to: 9, classes: 'tok-number' },
    ],
  )
})

test('a node inside another keeps both, the outer first', () => {
  assert.deepEqual(
    tokensOf([capture('string', 0, 10), capture('string.special', 2, 5)]),
    [
      { from: 0, to: 10, classes: 'tok-string' },
      { from: 2, to: 5, classes: 'tok-string tok-string-special' },
    ],
  )
})
