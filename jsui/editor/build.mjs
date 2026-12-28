// Builds the playground's editor into dist/:
//
//   bosatsu_editor.js         the page's script
//   tree-sitter.wasm          the tree-sitter runtime
//   tree-sitter-bosatsu.wasm  the grammar in syntax/tree-sitter-bosatsu
//
// With --test it also builds the tests into dist/test/, for `node --test`.
//
// The grammar is compiled by the tree-sitter CLI, which must be the version
// of the web-tree-sitter runtime: package.json pins both, and `npm ci`
// installs the CLI. TREE_SITTER_BIN names another one to use. The CLI runs
// emscripten: one on the PATH, or one in a docker or podman container that it
// fetches.
import { build } from 'esbuild'
import { spawnSync } from 'node:child_process'
import { copyFileSync, existsSync, mkdirSync, readdirSync, statSync } from 'node:fs'
import { dirname, join } from 'node:path'
import { fileURLToPath } from 'node:url'

const here = dirname(fileURLToPath(import.meta.url))
const grammarDir = join(here, '..', '..', 'syntax', 'tree-sitter-bosatsu')
const dist = join(here, 'dist')
const grammarWasm = join(dist, 'tree-sitter-bosatsu.wasm')

const modified = path => statSync(path).mtimeMs

// The grammar is rebuilt when the C it is compiled from is newer than it, or
// package.json is, which is where the version of the compiler changes.
function grammarIsCurrent() {
  if (!existsSync(grammarWasm)) return false
  const built = modified(grammarWasm)
  const sources = join(grammarDir, 'src')
  return readdirSync(sources, { recursive: true })
    .map(file => join(sources, file))
    .concat(join(here, 'package.json'))
    .every(path => modified(path) <= built)
}

function buildGrammar() {
  const cli =
    process.env.TREE_SITTER_BIN ?? join(here, 'node_modules', '.bin', 'tree-sitter')
  const ran = spawnSync(
    cli,
    ['build', '--wasm', '--output', grammarWasm, grammarDir],
    { stdio: 'inherit' },
  )
  if (ran.error !== undefined) {
    throw new Error(
      `could not run the tree-sitter CLI (${cli}): ${ran.error.message}. ` +
        'Run `npm ci` here, or set TREE_SITTER_BIN.',
    )
  }
  if (ran.status !== 0) {
    throw new Error(`tree-sitter build --wasm failed with status ${ran.status}`)
  }
}

const shared = {
  bundle: true,
  // A query file is bundled as its text.
  loader: { '.scm': 'text' },
  target: 'es2020',
  logLevel: 'info',
}

mkdirSync(dist, { recursive: true })
if (!grammarIsCurrent()) buildGrammar()
copyFileSync(
  join(here, 'node_modules', 'web-tree-sitter', 'tree-sitter.wasm'),
  join(dist, 'tree-sitter.wasm'),
)

await build({
  ...shared,
  entryPoints: [join(here, 'src', 'main.ts')],
  outfile: join(dist, 'bosatsu_editor.js'),
  format: 'iife',
  platform: 'browser',
  minify: true,
  // The tree-sitter runtime asks for these only when it runs under Node.
  external: ['fs', 'path'],
})

if (process.argv.includes('--test')) {
  const tests = join(here, 'test')
  await build({
    ...shared,
    entryPoints: readdirSync(tests)
      .filter(file => file.endsWith('.test.ts'))
      .map(file => join(tests, file)),
    outdir: join(dist, 'test'),
    format: 'esm',
    platform: 'node',
    // These are loaded from node_modules when the tests run.
    external: ['web-tree-sitter', 'jsdom'],
  })
}
