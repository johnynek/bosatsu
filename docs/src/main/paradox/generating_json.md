# Generating JSON and YAML

Use `json write` to turn a Bosatsu value into a file that another
program can read. The CLI uses the type of the value to choose how to
encode it. If your consumer expects a `.proto` schema, see
[Generating protobuf](generating_protobuf.html#encode-a-message).

## Quick start

In the [quickstart project](getting_started.html), save the package
from [Why Bosatsu?](why_bosatsu.html#try-changing-a-rule) as
`src/MyLib/Config.bosatsu`. It uses only Predef and works with 0.0.71.

@@snip [Config.bosatsu](../../../examples/config/Config.bosatsu) { type=bosatsu }

Run `./bosatsu check` and `./bosatsu test` from the project root.
The test checks the production replica count. The commands below
select the exported `production` record by its package and value name.

## Write JSON

With [the shop package](#quick-start) in place, run this command.

```sh
./bosatsu json write --main MyLib/Config::production
```

The record's field names become object keys. The replica count stays
a number.

```json
{
  "name": "shop",
  "replicas": 3
}
```

Add `--output shop.json` to write the result to a file.

## Write YAML

Use `--yaml` with [the same package](#quick-start). Only the output
format changes.

```sh
./bosatsu json write --main MyLib/Config::production --yaml --output shop.yaml
```

Open `shop.yaml`. It contains the two fields below.

```yaml
name: shop
replicas: 3
```

For a larger example, see how [the GitHub Actions workflows](#full-commands-used-in-this-workflow-example)
share helpers and model optional settings.

## Command reference

```bash
./bosatsu json write [--repo_root <path>] [--name <lib_name>] --main <valueIdent> [--yaml] [--output <path>]
```

Common flags:

- `--name`: library name from your `bosatsu_libs.json`
- `--main`: package/value to evaluate and encode
- `--yaml`: emit YAML output (default remains JSON)
- `--output`: write JSON/YAML to a file instead of stdout

On the development compiler, `json` and `tool json` use the same
[stable values](debugging_with_eval.html) as `eval`. A package selects
its final value. A qualified name selects an export, the selected test
or the final value. Use [`show --summary`](debugging_with_show.html) to
find these names and their types. The selected value still needs to
support the requested JSON operation.

## Encoding shape

`json` uses type-directed encoding:

- `Int` -> JSON number
- `Float64` -> JSON number
- `String` -> JSON string
- `Bool` -> JSON boolean
- `List[a]` -> JSON array
- `Dict[String, a]` -> JSON object
- `struct` -> JSON object
- `enum` -> JSON object (constructors must remain distinguishable after encoding)

## `Option` behavior

`Option` is especially useful for configuration records:

- `None` encodes as `null` when that is unambiguous
- `Some(x)` encodes as `x`
- Nested options (`Option[Option[a]]`) use array encoding to avoid ambiguity:
  - outer `None` -> `[]`
  - outer `Some(None)` -> `[null]`
  - outer `Some(Some(x))` -> `[x]`

For record fields, `Option` lets you model shape variation directly:

```bosatsu
struct Step(
  uses: Option[String],
  run: Option[String],
  with: Option[WithConfig],
)
```

This usually replaces many near-duplicate structs.

You can combine this with constructor defaults to remove repetitive `None` noise
when building large JSON objects:

```bosatsu
struct Step(
  uses: Option[String] = None,
  name: Option[String] = None,
  run: Option[String] = None,
  env: Option[StepEnv] = None,
)

checkout = Step { uses: Some("actions/checkout@v4") }
run_tests = Step { name: Some("run tests"), run: Some("sbt test") }
```

This is the default-arguments pattern for JSON records with many optional fields:
define one struct with optional fields defaulted to `None`, then construct values
with record syntax and set only the fields you need.

This pattern is especially useful for JSON-heavy models (like CI workflows)
where many fields are optional most of the time. It keeps definitions compact,
reduces copy/paste variants, and makes it safer to add new optional fields later
without rewriting every call site.

## Patterns that worked well for GitHub workflow modeling

- Put shared types/constants/helpers in a common module (for example `Util.bosatsu`)
- Use constants for repeated literals (runner names, action versions, `17`, step labels)
- Use helper functions for multi-line shell scripts (for example `cat_lines`)
- Prefer one record with `Option[...]` fields over many one-off variants
- Add `= None` defaults on frequently-optional fields, then construct with
  record syntax (`Struct { field: Some(x) }`) to keep values concise
- Use backticks only when a field is not a valid bindable name, such as `` `runs-on` `` and `` `timeout-minutes` ``

## Practical gotchas

- Keep running `check` while editing models; it catches most mistakes before JSON generation.
- JSON field names come from your Bosatsu field names exactly.
- `Float64` JSON encoding requires finite values; `.NaN`, `∞`, and `-∞` are not valid JSON numbers.
- If your consumer treats absent and `null` differently, model that intentionally and test it.
- `json write` requires a serializable value. Function-typed mains are rejected.
- Non-regular recursive types, which recur at a larger type argument such as `enum Nest[a]: Done(a: a), More(x: Nest[(a, a)])`, are rejected.

## Full commands used in this workflow example

Compare [`Ci.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Example/Json/Github/Workflows/Ci.bosatsu)
with [`ci.yml`](https://github.com/johnynek/bosatsu/blob/main/.github/workflows/ci.yml).
The [workflow test](https://github.com/johnynek/bosatsu/blob/main/cli/src/test/scala/dev/bosatsu/GithubWorkflowJsonParityTest.scala)
parses the generated JSON and the checked-in YAML and compares their
values. This catches a missing job even if the resulting YAML is valid.

These examples use the [Bosatsu source checkout](contribute.html#work-from-a-checkout).
After `sbt cli/assembly`, run these commands at the repository root to
render the four workflow values. Add `--yaml` for YAML output.

```bash
./bosatsuj json write --name core_alpha --main Bosatsu/Example/Json/Github/Workflows/Ci::workflow
./bosatsuj json write --name core_alpha --main Bosatsu/Example/Json/Github/Workflows/CodecovMain::workflow
./bosatsuj json write --name core_alpha --main Bosatsu/Example/Json/Github/Workflows/DeployWeb::workflow
./bosatsuj json write --name core_alpha --main Bosatsu/Example/Json/Github/Workflows/Release::workflow
```
