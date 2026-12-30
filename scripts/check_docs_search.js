// Exercise the same scripts served by the documentation site, without a server.
const assert = require("node:assert/strict");
const path = require("node:path");
const scripts = path.resolve(process.argv[2], "js");
const search = require(path.join(scripts, "search.js"));
global.window = {};
require(path.join(scripts, "search-index.js"));

const results = query => search(window.bosatsuSearchIndex, query).map(entry => entry.url);
const api = "generated/core_alpha/Bosatsu/";
for (const [query, url] of [
  ["pattern matching", "language_patterns.html"],
  ["unused value", "compiler_errors.html#unused-value"],
  ["left apply", "language_functions.html#left-apply-syntax"],
  ["default_main", "project_configuration.html#entry-point-and-documentation"],
  ["Int vs Int64", "idiomatic_bosatsu.html#choose-between-int-and-int64"],
  ["--summary", "debugging_with_show.html#discover-stable-values-with-summary"],
  ["run Prog", "guides.html#run-a-program"],
  ["run playground", "debugging_with_eval.html#run-code-in-the-playground"],
  ["Prog(...)", "debugging_with_eval.html#opaque-prog-values"],
  ["map_List", api + "Predef.html#value-map-list"],
  ["map list", api + "Predef.html#value-map-list"],
  [" list ", api + "Predef.html#type-list"],
  ["Bosatsu/List", api + "List.html"],
  ["Bosatsu/Prog::await", api + "Prog.html#value-await"],
  ["Bosatsu/IO/System::Platform", api + "IO/System.html#type-platform"],
  ["Bosatsu/IO/System::platform", api + "IO/System.html#value-platform"],
  ["Bosatsu/Num/Int64::operator +", api + "Num/Int64.html#value-operator-2b"],
  ["Bosatsu/Num/Int64::operator <<", api + "Num/Int64.html#value-operator-3c-3c"],
]) {
  assert.equal(results(query)[0], url, query);
}
assert.ok(results("<-").includes("language_functions.html#left-apply-syntax"));
assert.deepEqual(results("   "), []);
assert.deepEqual(results("no_such_bosatsu_symbol"), []);
