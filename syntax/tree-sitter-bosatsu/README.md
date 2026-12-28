# Tree-sitter for Bosatsu

Neovim and the [web playground](../../jsui/editor) share this parser and
[`queries/highlights.scm`](queries/highlights.scm). The tree describes package
headers, declarations, indented and inline bodies, patterns, calls, type
annotations and interpolated strings. See the [corpus](test/corpus/editor.txt)
for examples with field names.

This is an editor grammar. It accepts fragments such as a standalone expression
and recovers from unfinished code. The compiler determines operator precedence
from the operator spelling, checks patterns and resolves names. Use
`bosatsu tool check` for diagnostics.

## Neovim

Use Neovim, a C compiler, Node.js 20.19 or newer and npm. This setup was
tested with Neovim 0.12.2. Run these commands
from the repository root on macOS or Linux. The editor lockfile pins the
Tree-sitter CLI used in CI.

```sh
(cd jsui/editor && npm ci)
export PATH="$PWD/jsui/editor/node_modules/.bin:$PATH"
(
  cd syntax/tree-sitter-bosatsu
  mkdir -p .tree-sitter
  tree-sitter build -o .tree-sitter/bosatsu.so
)
```

Put this line in `init.lua`, replacing the path with your checkout.

```lua
dofile("/absolute/path/to/bosatsu/syntax/tree-sitter-bosatsu/nvim/bosatsu.lua")
```

The helper registers `.bosatsu` files, loads the local parser and all six
queries, and starts highlighting with Neovim's built-in Tree-sitter support.
It works from any working directory. Remove any earlier Bosatsu
`:TSInstall` setup so a second parser does not load first.

Open `test_workspace/Quicksort.bosatsu`. Check `:set filetype?` for
`bosatsu`, `:InspectTree` for `def_statement` and `match_block`, and
`:Inspect` on a method name for `@function.method.call`. To fold definitions
and branches in the current window, run

```vim
:setlocal foldmethod=expr foldexpr=v:lua.vim.treesitter.foldexpr()
```

The locals, indents, tags and text-object queries are available to plugins
that use them. After pulling parser changes, rerun the build above and
restart Neovim. For query-only changes, restart Neovim.

## Changing the grammar

With the CLI on your PATH as above, run from the repository root

```sh
(cd syntax/tree-sitter-bosatsu && tree-sitter generate && tree-sitter test)
./scripts/test_tree_sitter.sh
```

Commit the generated `src/grammar.json`, `src/node-types.json` and
`src/parser.c` alongside `grammar.js`. The script also checks the queries
and compares fixtures, generated programs and malformed examples with the
compiler parser. It requires the project's JVM build tools.

## Building the playground

Run after regenerating the parser. The CLI needs Emscripten (`emcc`) on
PATH or a running Docker or Podman engine.

```sh
cd jsui/editor
npm run check
npm test
```

`npm test` builds the editor, compiles the grammar to WebAssembly and runs
the tests against it. `npm run build` builds just the deployable files.
The web deployment builds from the committed C sources and bundles the
highlight query. It copies `bosatsu_editor.js`, `tree-sitter.wasm` and
`tree-sitter-bosatsu.wasm` from the ignored `jsui/editor/dist/` directory
to the compiler page.
