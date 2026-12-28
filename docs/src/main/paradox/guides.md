# How-to guides

@@@ index
* [Generating JSON](generating_json.md)
* [Generating protobuf](generating_protobuf.md)
* [Debugging with eval](debugging_with_eval.md)
* [Files and directories](files_and_directories.md)
* [Compiling to Python](transpile_python.md)
@@@

## Generate configuration

- [Generate JSON or YAML](generating_json.html) from a typed value. The
  worked example generates a GitHub Actions workflow.
- [Generate Bosatsu types and codecs](generating_protobuf.html) from a
  protobuf schema to encode and decode binary messages.

## Test and debug

- [Write a test](language_testing.html#testing) and learn which test the
  compiler selects when a file contains several assertions.
- [Inspect a value with `eval`](debugging_with_eval.html) to check both
  the result and its type. To investigate how the compiler translated
  a function, [inspect the compiled output](debugging_with_show.html).

## Work with files and other languages

- [Read and write files](files_and_directories.html) with `core_alpha` 10,
  including how to close a handle on success or failure.
- [Compile to Python](transpile_python.html) to produce a Python module
  for each Bosatsu package.
- [Set up Neovim](https://github.com/johnynek/bosatsu/blob/main/syntax/tree-sitter-bosatsu/README.md)
  with the Tree-sitter grammar.
