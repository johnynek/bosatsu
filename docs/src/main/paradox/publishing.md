# Publish on GitHub

Start with the [two-package library](library.html). This guide uses GitHub
Actions to validate changes and the GitHub CLI to upload a release from
a reviewed commit. Until the upload step, all library files stay local.

## Set up the repository

Create an empty GitHub repository named `my-bosatsu-project` with
`main` as the default branch. Use a public repository so the examples
can download assets without credentials. Replace `OWNER` below with
your GitHub account or organization. Set `repo_uri` in `src/mylib_conf.json`
to `https://github.com/OWNER/my-bosatsu-project.git`.

Organize the project like this. Keep the executable bit on the launcher.

```text
my-bosatsu-project/
  .github/workflows/ci.yml
  .bosatsu_version
  .gitignore
  bosatsu
  bosatsu_libs.json
  src/
    mylib_conf.json
    MyLib/
      Delivery.bosatsu
      Rates.bosatsu
```

- Commit the launcher and `.bosatsu_version` so CI and contributors use
  the same compiler. Each machine chooses its own `.bosatsu_platform`.
- Commit the library map, configuration and sources. Keep tests in
  the packages they exercise so they can check private helpers.
- Ignore `.bosatsu_platform`, `.bosatsuc/` and `dist/`. They contain a
  machine choice, local downloads and build output.

## Run CI on pull requests

Save the following as `.github/workflows/ci.yml`. The job uses the native
Linux compiler and the build tools on the Ubuntu runner. It needs read
access to source. It has no release credentials.

@@snip [ci.yml](../../../examples/delivery/library/.github/workflows/ci.yml) { type=yaml }

The first fetch installs the compiler and runtime. The second fetch
downloads library dependencies and any previous release needed for the
compatibility check. The final step checks that the dry run left the
tracked version history unchanged.

From the library root, commit the configuration and workflow. For a new
local repository with no remote, push the first branch as follows.

```sh
git add .github/workflows/ci.yml src/mylib_conf.json
git commit -m "Check the library on GitHub"
git branch -M main
git remote add origin https://github.com/OWNER/my-bosatsu-project.git
git push -u origin main
```

Check the **Library** run in the Actions tab. After it passes, you can
require the `verify` job on pull requests to `main`. The
[Bazel consumer](bazel.html#run-bazel-on-github) has a separate job.

## Prepare the first release

Install [GitHub CLI](https://cli.github.com/) and
[`b3sum`](https://github.com/BLAKE3-team/BLAKE3/tree/master/b3sum).
Authenticate with `gh auth login` using an account that can publish
releases. Start at the tested commit on `main`. Check `git status --short`
for uncommitted files and verify that `next_version` is `0.1.0`.

```sh
version=0.1.0
tag="v$version"
sha=$(git rev-parse HEAD)
repo=$(gh repo view --json nameWithOwner --jq .nameWithOwner)
base="https://github.com/$repo/releases/download/$tag/"
asset="mylib-$tag.bosatsu_lib"

./bosatsu fetch
./bosatsu check
./bosatsu test
./bosatsu publish --outdir dist/release --git_sha "$sha" --uri-base "$base"
(cd dist/release && b3sum "$asset" > "$asset.b3")
git diff -- src/mylib_conf.json
```

`publish` creates a local library file. The trailing slash lets the
publisher append the filename to the download URL. In the diff, check
that `previous` records version `0.1.0`, its BLAKE3 digest and the full
asset URL, and that `next_version` advanced to `0.1.1`.

## Upload the exact files

In the same shell, create the GitHub release. This command creates the
tag on the commit you built. Use a fresh tag for each version.

```sh
gh release create "$tag" --target "$sha" --title "$tag" --generate-notes \
  "dist/release/$asset" "dist/release/$asset.b3"
```

Check that the release contains both files. If the upload fails, keep
the files and inspect the release before retrying. Running `publish`
again now targets the **next** version.

After the upload, commit the updated `src/mylib_conf.json` in a follow-up
pull request. A clean build can now fetch `previous` from the URL you
just made available. A tag-only workflow that discards the runner's
working tree would lose this history unless it saves the updated file.

## Install the release

In the [shop](dependencies.html), use the public release URL in place
of the trial server. Compare the checksum with the one published by
the library author. Here the checksum file has one line from `b3sum`.

```sh
base=https://github.com/OWNER/my-bosatsu-project/releases/download/v0.1.0
asset=mylib-v0.1.0.bosatsu_lib
curl -fLsS "$base/$asset.b3" -o "$asset.b3"
digest=$(cut -d' ' -f1 "$asset.b3")
./bosatsu deps add --dep mylib --version 0.1.0 \
  --hash "blake3:$digest" --uri "$base/$asset"
./bosatsu fetch --cas_dir "$(mktemp -d)"
./bosatsu test
```

Review `./bosatsu deps list` and commit `src/shop_conf.json` with the
public URL. Fetching with an empty store checks the download even when
your usual store already has the bytes.

## Check the next version

Bosatsu's package manager enforces semantic versioning when you
publish. It compares the exported API and public dependencies with
the [recorded previous release](project_configuration.html#release-history).
For `mylib` 0.1.0, here are three possible changes.

| Change | Minimum next version | Effect on callers |
| --- | --- | --- |
| Change how `shipping_fee` is calculated | Patch, `0.1.1` | The API is unchanged. |
| Export a new function alongside `fee` | Minor, `0.2.0` | Existing calls still compile. |
| Add `Express` to the exported `Delivery()` enum | Major, `1.0.0` | A client's exhaustive match on `Pickup` and `Shipping` would miss a case. |

That last change can break callers even though `fee` still has type
`Delivery -> Int`. Checking the whole public interface lets clients
compile against a compatible release without changing their source.

In the library, try removing `fee` from the export list while keeping
the function and its callers. Run `./bosatsu publish --dry-run --outdir dist/check`.
With the previous release available, the compiler reports a removed
binding and asks for `1.0.0` to accept this breaking change. Restore
the export to continue with a patch release. For intentional API changes,
choose the appropriate `next_version` and rerun validation before tagging.

For a larger project, compare Zafu's
[library configuration](https://github.com/johnynek/zafu/blob/main/src/zafu_conf.json),
[documentation job](https://github.com/johnynek/zafu/blob/main/.github/workflows/docs-pages.yml)
and [tag workflow](https://github.com/johnynek/zafu/blob/main/.github/workflows/release.yml).
Zafu pins its own compiler. Use the top-level commands above for 0.0.71.
