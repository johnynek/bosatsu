# Release process

This repo publishes releases when a `v*` tag is pushed. The GitHub Actions workflow builds and uploads all assets (jar, node JS, native images, c_runtime archive, bosatsu libs, `TypedAst.proto`, Matchless conformance files, `SHA256SUMS`, `B3SUMS`), then commits updated `*_conf.json` files back to `main`.

The release jar generates `matchless-smoke.edn` and
`matchless-conformance.edn`. The JVM test host must reproduce the direct
test results before the workflow uploads them and `matchless-expected.json`.
See [Matchless conformance](docs/design/matchless-semantics.md#conformance)
for the host requirements and local verification command.

## Create a release

1) Make sure `main` is clean and updated locally.
2) The project version is derived from the git tag via `sbt-dynver`. No version edit in `build.sbt` is required.
   - `versionString` in `build.sbt` is the Scala version. Only change this if you are upgrading Scala.
3) Tag and push:

```sh
git tag v0.0.7

git push origin v0.0.7
```

That is it. The `Release` workflow runs and publishes the assets.
It also verifies that the `sbt-dynver` version matches the tag.

## Build the macOS release binary without a tag

In GitHub Actions, open **Release**, choose **Run workflow**, and select the branch you want to build. You can also run it from the CLI.

```sh
gh workflow run release.yml --ref my-branch
```

Download `bosatsu-native-macos` from the run's artifacts. Manual runs and pull requests that change the release workflow build the ARM64 binary without publishing a release.

## Find the latest release

- GitHub UI: open the Releases page for this repo.
- Using `gh`:

```sh
gh release list --limit 1
```

- Using only `git`:

```sh
git tag --list 'v*' --sort=-v:refname | head -n 1
```

If you want the latest tag on the remote without the web UI, you can also do:

```sh
git ls-remote --tags origin 'v*' | awk -F/ '{print $3}' | sort -V | tail -n 1
```
