# How-to guides

@@@ index
* [Generating JSON and YAML](generating_json.md)
* [Generating protobuf](generating_protobuf.md)
* [Debugging with eval](debugging_with_eval.md)
* [Files and directories](files_and_directories.md)
* [Compiling to Python](transpile_python.md)
@@@

## Generate configuration

- Write the shop's configuration as [JSON](generating_json.html#write-json)
  or [YAML](generating_json.html#write-yaml). For a larger example, see
  [the GitHub Actions workflows](generating_json.html#full-commands-used-in-this-workflow-example).
- [Generate Bosatsu types and codecs](generating_protobuf.html#quick-start)
  from a schema, then [encode and decode the same configuration as protobuf](generating_protobuf.html#encode-a-message).

## Test and debug

- [Write a test](language_testing.html#testing) and learn which test the
  compiler selects when a file contains several assertions.
- [Look up a compiler error](compiler_errors.html) and try a fix.
- [Inspect a value with `eval`](debugging_with_eval.html) to check both
  the result and its type. To investigate how the compiler translated
  a function, [inspect the compiled output](debugging_with_show.html).

## Run a program

- [Run code in the playground](debugging_with_eval.html#run-code-in-the-playground)
  to try `Main` and `println` without installing anything.
- If `eval` prints `Prog(...)`, [wrap the program in `Main` and run it](debugging_with_eval.html#opaque-prog-values)
  with `./bosatsu eval --main App/CheckJson --run`. The example checks
  JSON from standard input and returns an exit code you can use in CI.
- [Build and run a native executable](platforms.html#run-the-same-program-two-ways)
  to run your program without the Bosatsu compiler.

## Work with files and other languages

- [Read and write files](files_and_directories.html) with `core_alpha` 10,
  including how to close a handle on success or failure.
- [Compile to Python](transpile_python.html) to produce a Python module
  for each Bosatsu package.
- [Set up Neovim](https://github.com/johnynek/bosatsu/blob/main/syntax/tree-sitter-bosatsu/README.md)
  with the Tree-sitter grammar.
