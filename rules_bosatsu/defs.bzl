"""Public rules and providers for building Bosatsu with Bazel."""

load("//private:packages.bzl", _bosatsu_packages = "bosatsu_packages")
load(
    "//private:providers.bzl",
    _BosatsuLibraryInfo = "BosatsuLibraryInfo",
    _BosatsuPackagesInfo = "BosatsuPackagesInfo",
)

bosatsu_packages = _bosatsu_packages
BosatsuLibraryInfo = _BosatsuLibraryInfo
BosatsuPackagesInfo = _BosatsuPackagesInfo
