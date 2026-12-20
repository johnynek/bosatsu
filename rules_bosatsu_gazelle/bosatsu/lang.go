// Package bosatsu is a Gazelle language extension for rules_bosatsu.
//
// It groups each directory's .bosatsu files into a bosatsu_packages target,
// keeping hand-chosen groups. Its headers determine deps (imports) and
// exports (exposes) independently. Directives in a BUILD file select bosatsu_test and
// bosatsu_binary targets for that directory only:
//
//	# gazelle:bosatsu_protobuf PROTO_LIBRARY
//	# gazelle:bosatsu_test GROUP
//	# gazelle:bosatsu_binary NAME PACKAGE
//
// Packages that no local group holds, such as the toolchain core's, resolve
// through Gazelle's own `# gazelle:resolve bosatsu PACKAGE LABEL` and
// `# gazelle:resolve_regexp` directives.
package bosatsu

import (
	"flag"
	"log"

	"github.com/bazelbuild/bazel-gazelle/config"
	"github.com/bazelbuild/bazel-gazelle/label"
	"github.com/bazelbuild/bazel-gazelle/language"
	"github.com/bazelbuild/bazel-gazelle/rule"
)

const (
	languageName = "bosatsu"
	rulesModule  = "rules_bosatsu"

	packagesKind = "bosatsu_packages"
	protobufKind = "bosatsu_protobuf"
	testKind     = "bosatsu_test"
	binaryKind   = "bosatsu_binary"

	// Bosatsu/Predef is implicit: no group supplies it.
	predef = "Bosatsu/Predef"
)

type bosatsuLang struct {
	headers *headerCache
	// edges records each dependency Resolve has written, with the reason for
	// it, so it can report a cycle that grouping creates.
	edges *groupEdges
	// partialIndex is set when Gazelle indexes only some directories. A
	// package name does not say which directory supplies it, so Resolve
	// then keeps the deps a group has instead of dropping ones it cannot see.
	partialIndex bool
	// unreadable is set when a source does not parse. Its package is then
	// missing from the index, so Resolve keeps every group's deps rather
	// than drop the edges to it.
	unreadable, reportedUnreadable bool
}

// NewLanguage is the entry point gazelle_binary calls.
func NewLanguage() language.Language {
	return &bosatsuLang{headers: newHeaderCache(), edges: &groupEdges{byFrom: map[string][]groupEdge{}}}
}

func (*bosatsuLang) Name() string { return languageName }

func (*bosatsuLang) RegisterFlags(*flag.FlagSet, string, *config.Config) {}

// indexesEverything reports whether Gazelle indexes every directory. Gazelle
// 1 does by default. -index=lazy, the default from Gazelle 2, indexes only the
// directories it updates: all of them only when it names none and recurses.
// -index=none indexes none.
func indexesEverything(fs *flag.FlagSet, c *config.Config) bool {
	if !c.IndexLibraries {
		return false
	}
	if !c.IndexLazy {
		return true
	}
	recurse := fs.Lookup("r")
	return fs.NArg() == 0 && (recurse == nil || recurse.Value.String() != "false")
}

// CheckFlags notes whether Gazelle indexes every directory.
func (l *bosatsuLang) CheckFlags(fs *flag.FlagSet, c *config.Config) error {
	l.partialIndex = !indexesEverything(fs, c)
	if l.partialIndex {
		log.Printf("bosatsu: Gazelle is not indexing every directory, so existing deps are kept and new groups get none; pass -index=all to resolve imports")
	}
	return nil
}

func (*bosatsuLang) Kinds() map[string]rule.KindInfo {
	defs := label.New(rulesModule, "", "defs.bzl")
	return map[string]rule.KindInfo{
		packagesKind: {
			Name:           packagesKind,
			LoadedFrom:     defs,
			NonEmptyAttrs:  map[string]bool{"srcs": true},
			MergeableAttrs: map[string]bool{"srcs": true},
			ResolveAttrs:   map[string]bool{"deps": true, "exports": true},
		},
		protobufKind: {
			Name:          protobufKind,
			LoadedFrom:    defs,
			NonEmptyAttrs: map[string]bool{"deps": true},
		},
		// Tests and binaries are generated only where none exists for the
		// group or main package, so they are never merged.
		testKind: {
			Name:          testKind,
			LoadedFrom:    defs,
			NonEmptyAttrs: map[string]bool{"packages": true},
		},
		binaryKind: {
			Name:          binaryKind,
			LoadedFrom:    defs,
			NonEmptyAttrs: map[string]bool{"packages": true, "main_package": true},
		},
	}
}

func loads(repo string) []rule.LoadInfo {
	return []rule.LoadInfo{{
		Name:    "@" + repo + "//:defs.bzl",
		Symbols: []string{binaryKind, packagesKind, protobufKind, testKind},
	}}
}

func (*bosatsuLang) Loads() []rule.LoadInfo { return loads(rulesModule) }

// ApparentLoads names rules_bosatsu as the root module's MODULE.bazel does.
func (*bosatsuLang) ApparentLoads(moduleToApparentName func(string) string) []rule.LoadInfo {
	if name := moduleToApparentName(rulesModule); name != "" {
		return loads(name)
	}
	return loads(rulesModule)
}

func (*bosatsuLang) Fix(*config.Config, *rule.File) {}

func (*bosatsuLang) Embeds(*rule.Rule, label.Label) []label.Label { return nil }
