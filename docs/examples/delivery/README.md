# Delivery tutorial files

These files supply the code blocks in the [project guides](https://johnynek.github.io/bosatsu/projects.html).
Copy them into separate repositories to run the example.

- [Build the library](https://johnynek.github.io/bosatsu/library.html) using
  `library/src` and the quickstart launcher. The
  [publishing guide](https://johnynek.github.io/bosatsu/publishing.html)
  explains `library/.github/workflows/ci.yml`.
- For the [standalone shop](https://johnynek.github.io/bosatsu/dependencies.html),
  initialize a new library and use just `shop/src`.
- For the [Bazel shop](https://johnynek.github.io/bosatsu/bazel.html),
  copy the entire `shop` directory, including dotfiles. The sample URL
  requires the local trial release server. Replace it with your published
  asset and commit both lockfiles before enabling GitHub Actions.
