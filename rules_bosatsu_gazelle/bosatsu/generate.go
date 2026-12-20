package bosatsu

import (
	"errors"
	"log"
	"path"
	"path/filepath"
	"sort"
	"strings"

	"github.com/bazelbuild/bazel-gazelle/label"
	"github.com/bazelbuild/bazel-gazelle/language"
	"github.com/bazelbuild/bazel-gazelle/rule"
	"github.com/johnynek/bosatsu/rules_bosatsu_gazelle/headers"
)

// group is one bosatsu_packages target being generated.
type group struct {
	name string
	// srcs are this directory's .bosatsu files in the group. other holds the
	// entries Gazelle cannot read, such as labels and generated sources; they
	// are kept as they are, along with both dependency attributes.
	srcs  []string
	other []string
	isNew bool
	// Keep the original expressions when Gazelle cannot resolve every source.
	deps, exports interface{}
}

// groupImports is what Resolve needs for one group.
type groupImports struct {
	// own holds the packages the group's files declare.
	own map[string]bool
	// imports pairs each importing package with a package it imports.
	imports []edge
	exposes []edge
	// Expressions from rule.Rule.Attr, passed back to SetAttr unchanged.
	deps, exports interface{}
	// keepDeps is set when some of the group's sources cannot be read, so
	// Resolve cannot know everything the group needs.
	keepDeps bool
}

type edge struct{ from, to string }

func isSource(name string) bool { return strings.HasSuffix(name, ".bosatsu") }

func isPlainFile(name string) bool { return !strings.ContainsAny(name, "/:") }

type srcKind int

const (
	// readSrc is a .bosatsu file in the directory, which Gazelle reads.
	readSrc srcKind = iota
	// keptSrc is an entry Gazelle cannot read: a label, a target name, or a
	// source a rule in the same BUILD file generates.
	keptSrc
	// goneSrc is a .bosatsu file that no longer exists.
	goneSrc
)

// classify says what an existing bosatsu_packages srcs entry is, given the
// directory's .bosatsu files and the files its BUILD file's rules generate.
func classify(src string, present, generated map[string]bool) srcKind {
	switch {
	case present[src]:
		return readSrc
	case isPlainFile(src) && isSource(src) && !generated[src]:
		return goneSrc
	default:
		return keptSrc
	}
}

func defaultGroupName(rel string) string {
	if rel == "" {
		return "root"
	}
	return path.Base(rel)
}

func (l *bosatsuLang) GenerateRules(args language.GenerateArgs) language.GenerateResult {
	var res language.GenerateResult
	var sources []string
	for _, f := range args.RegularFiles {
		if isSource(f) {
			sources = append(sources, f)
		}
	}
	sort.Strings(sources)

	parsed := map[string]*headers.Header{}
	failed := false
	for _, src := range sources {
		h, err := l.headers.read(filepath.Join(args.Dir, src))
		if err != nil {
			var parseErr *headers.ParseError
			if errors.As(err, &parseErr) {
				log.Printf("%s:%v", path.Join(args.Rel, src), err)
			} else {
				log.Printf("%s: %v", path.Join(args.Rel, src), err)
			}
			failed = true
			continue
		}
		parsed[src] = h
	}
	if failed {
		l.unreadable = true
		log.Printf("//%s: leaving its Bosatsu targets unchanged until every source parses", args.Rel)
		return res
	}

	groups, good := l.groups(args, sources)
	if !good {
		return res
	}

	byName := map[string]*group{}
	for i := range groups {
		g := &groups[i]
		byName[g.name] = g
		if len(g.srcs)+len(g.other) == 0 {
			res.Empty = append(res.Empty, rule.NewRule(packagesKind, g.name))
			continue
		}
		r := rule.NewRule(packagesKind, g.name)
		r.SetAttr("srcs", append(append([]string{}, g.srcs...), g.other...))
		if g.isNew {
			r.SetAttr("visibility", []string{"//visibility:public"})
		}
		info := &groupImports{own: map[string]bool{}, deps: g.deps, exports: g.exports, keepDeps: len(g.other) > 0}
		for _, src := range g.srcs {
			info.own[parsed[src].Package] = true
		}
		for _, src := range g.srcs {
			h := parsed[src]
			for _, imp := range h.Imports {
				info.imports = append(info.imports, edge{from: h.Package, to: imp.Package})
			}
			for _, exposed := range h.Exposes {
				info.exposes = append(info.exposes, edge{from: h.Package, to: exposed})
			}
		}
		res.Gen = append(res.Gen, r)
		res.Imports = append(res.Imports, info)
	}

	cfg := getDirConfig(args.Config)
	for _, name := range cfg.protos {
		generateProtobuf(args, &res, name)
	}
	for _, name := range cfg.tests {
		l.generateTest(args, &res, byName, name)
	}
	for _, spec := range cfg.binaries {
		l.generateBinary(args, &res, groups, parsed, spec)
	}
	return res
}

// groups keeps each existing bosatsu_packages target's choice of files and
// puts every other source in the directory's default group. It returns false
// when an existing target's srcs are not a list of strings, which Gazelle
// cannot edit.
func (l *bosatsuLang) groups(args language.GenerateArgs, sources []string) ([]group, bool) {
	present := map[string]bool{}
	for _, src := range sources {
		present[src] = true
	}
	generated := map[string]bool{}
	for _, out := range args.GenFiles {
		generated[out] = true
	}
	claimed := map[string]bool{}
	var groups []group
	if args.File != nil {
		for _, r := range args.File.Rules {
			if r.Kind() != packagesKind {
				continue
			}
			srcs := r.AttrStrings("srcs")
			if r.Attr("srcs") != nil && srcs == nil {
				log.Printf("//%s:%s: srcs is not a list of file names; leaving the directory's Bosatsu targets unchanged", args.Rel, r.Name())
				return nil, false
			}
			g := group{name: r.Name()}
			if deps := r.Attr("deps"); deps != nil {
				g.deps = deps
			}
			if exports := r.Attr("exports"); exports != nil {
				g.exports = exports
			}
			for _, src := range srcs {
				switch classify(src, present, generated) {
				case readSrc:
					g.srcs = append(g.srcs, src)
					claimed[src] = true
				case keptSrc:
					g.other = append(g.other, src)
				}
			}
			groups = append(groups, g)
		}
	}

	var unclaimed []string
	for _, src := range sources {
		if !claimed[src] {
			unclaimed = append(unclaimed, src)
		}
	}
	if len(unclaimed) == 0 {
		return groups, true
	}
	name := defaultGroupName(args.Rel)
	for i := range groups {
		if groups[i].name == name {
			groups[i].srcs = append(groups[i].srcs, unclaimed...)
			sort.Strings(groups[i].srcs)
			return groups, true
		}
	}
	if conflict := existingRule(args.File, name); conflict != nil {
		log.Printf("//%s: %s would hold %s, but it is a %s; list these files in a bosatsu_packages target", args.Rel, name, strings.Join(unclaimed, ", "), conflict.Kind())
		return groups, true
	}
	return append(groups, group{name: name, srcs: unclaimed, isNew: true}), true
}

func existingRule(f *rule.File, name string) *rule.Rule {
	if f == nil {
		return nil
	}
	for _, r := range f.Rules {
		if r.Name() == name {
			return r
		}
	}
	return nil
}

// nameHolder returns the rule that already has name: one in the BUILD file,
// or one this run generates, such as a new group.
func nameHolder(f *rule.File, gen []*rule.Rule, name string) *rule.Rule {
	if r := existingRule(f, name); r != nil {
		return r
	}
	for _, r := range gen {
		if r.Name() == name {
			return r
		}
	}
	return nil
}

// sameTarget reports whether a label attribute, written relative to the
// directory or not, names name in that directory.
func sameTarget(value, rel, name string) bool {
	l, err := label.Parse(value)
	if err != nil {
		return false
	}
	l = l.Abs("", rel)
	return l.Repo == "" && l.Pkg == rel && l.Name == name
}

func (l *bosatsuLang) generateTest(args language.GenerateArgs, res *language.GenerateResult, groups map[string]*group, name string) {
	where := "//" + args.Rel
	if g, found := groups[name]; !found || len(g.srcs)+len(g.other) == 0 {
		log.Printf("%s: # gazelle:%s %s: there is no bosatsu_packages target %s here", where, testDirective, name, name)
		return
	}
	if args.File != nil {
		for _, r := range args.File.Rules {
			if r.Kind() == testKind && sameTarget(r.AttrString("packages"), args.Rel, name) {
				return
			}
		}
	}
	testName := name + "_test"
	if conflict := nameHolder(args.File, res.Gen, testName); conflict != nil {
		log.Printf("%s: # gazelle:%s %s: %s is already a %s that does not test %s", where, testDirective, name, testName, conflict.Kind(), name)
		return
	}
	r := rule.NewRule(testKind, testName)
	r.SetAttr("packages", ":"+name)
	res.Gen = append(res.Gen, r)
	res.Imports = append(res.Imports, nil)
}

func (l *bosatsuLang) generateBinary(args language.GenerateArgs, res *language.GenerateResult, groups []group, parsed map[string]*headers.Header, spec binarySpec) {
	where := "//" + args.Rel
	var holders []string
	for _, g := range groups {
		for _, src := range g.srcs {
			if parsed[src].Package == spec.mainPackage {
				holders = append(holders, g.name)
				break
			}
		}
	}
	if len(holders) == 0 {
		log.Printf("%s: # gazelle:%s %s %s: no bosatsu_packages target here holds %s", where, binaryDirective, spec.name, spec.mainPackage, spec.mainPackage)
		return
	}
	if len(holders) > 1 {
		log.Printf("%s: # gazelle:%s %s %s: :%s all hold %s; write this bosatsu_binary by hand", where, binaryDirective, spec.name, spec.mainPackage, strings.Join(holders, ", :"), spec.mainPackage)
		return
	}
	holder := holders[0]
	if args.File != nil {
		for _, r := range args.File.Rules {
			if r.Kind() == binaryKind && r.AttrString("main_package") == spec.mainPackage &&
				sameTarget(r.AttrString("packages"), args.Rel, holder) {
				return
			}
		}
	}
	if conflict := nameHolder(args.File, res.Gen, spec.name); conflict != nil {
		log.Printf("%s: # gazelle:%s %s %s: %s is already a %s that does not run %s", where, binaryDirective, spec.name, spec.mainPackage, spec.name, conflict.Kind(), spec.mainPackage)
		return
	}
	r := rule.NewRule(binaryKind, spec.name)
	r.SetAttr("packages", ":"+holder)
	r.SetAttr("main_package", spec.mainPackage)
	res.Gen = append(res.Gen, r)
	res.Imports = append(res.Imports, nil)
}
