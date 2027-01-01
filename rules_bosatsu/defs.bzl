"""Public rules and providers for building Bosatsu with Bazel."""

load("//private:binary.bzl", _bosatsu_binary = "bosatsu_binary")
load("//private:bundle.bzl", _bosatsu_bundle = "bosatsu_bundle")
load("//private:json.bzl", _bosatsu_json = "bosatsu_json")
load("//private:library.bzl", _bosatsu_import = "bosatsu_import")
load("//private:packages.bzl", _bosatsu_packages = "bosatsu_packages")
load("//private:protobuf.bzl", _bosatsu_protobuf = "bosatsu_protobuf")
load(
    "//private:providers.bzl",
    _BosatsuLibraryInfo = "BosatsuLibraryInfo",
    _BosatsuPackagesInfo = "BosatsuPackagesInfo",
)
load("//private:test.bzl", _bosatsu_test = "bosatsu_test")

bosatsu_binary = _bosatsu_binary
bosatsu_bundle = _bosatsu_bundle
bosatsu_import = _bosatsu_import
bosatsu_json = _bosatsu_json
bosatsu_packages = _bosatsu_packages
bosatsu_protobuf = _bosatsu_protobuf
bosatsu_test = _bosatsu_test
BosatsuLibraryInfo = _BosatsuLibraryInfo
BosatsuPackagesInfo = _BosatsuPackagesInfo
