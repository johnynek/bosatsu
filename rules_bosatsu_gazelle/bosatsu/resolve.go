package bosatsu

import (
	"errors"
	"fmt"
	"io/fs"
	"log"
	"os"
	"path/filepath"
	"sort"
	"strings"

	"github.com/bazelbuild/bazel-gazelle/config"
	"github.com/bazelbuild/bazel-gazelle/label"
	"github.com/bazelbuild/bazel-gazelle/repo"
	"github.com/bazelbuild/bazel-gazelle/resolve"
	"github.com/bazelbuild/bazel-gazelle/rule"
	"github.com/johnynek/bosatsu/rules_bosatsu_gazelle/headers"
)

// headerCache reads each source once during generation and indexing.
type headerCache struct {
	byPath map[string]cached
}

type cached struct {
	header *headers.Header
	err    error
}

func newHeaderCache() *headerCache {
	return &headerCache{byPath: map[string]cached{}}
}

func (hc *headerCache) read(path string) (*headers.Header, error) {
	if entry, found := hc.byPath[path]; found {
		return entry.header, entry.err
	}
	src, err := os.ReadFile(path)
	var h *headers.Header
	if err == nil {
		h, err = headers.Parse(src)
	}
	hc.byPath[path] = cached{header: h, err: err}
	return h, err
}

// Imports indexes a bosatsu_packages target by the packages its files
// declare. Gazelle calls it for the targets it generates and for those in
// BUILD files it only indexes, so it reads sources itself.
func (l *bosatsuLang) Imports(c *config.Config, r *rule.Rule, f *rule.File) []resolve.ImportSpec {
	if r.Kind() == protobufKind {
		return protobufImports(r, f)
	}
	if r.Kind() != packagesKind {
		return nil
	}
	dir := filepath.Join(c.RepoRoot, filepath.FromSlash(f.Pkg))
	seen := map[string]bool{}
	var specs []resolve.ImportSpec
	for _, src := range r.AttrStrings("srcs") {
		if !isPlainFile(src) || !isSource(src) {
			continue
		}
		h, err := l.headers.read(filepath.Join(dir, src))
		if err != nil {
			// A file that is gone declares nothing; one that does not parse
			// declares a package Gazelle cannot name.
			if !errors.Is(err, fs.ErrNotExist) {
				l.unreadable = true
			}
			continue
		}
		if seen[h.Package] {
			continue
		}
		seen[h.Package] = true
		specs = append(specs, resolve.ImportSpec{Lang: languageName, Imp: h.Package})
	}
	return specs
}

type required struct {
	pkg, why string
}

// Resolve each attribute independently. A package can be imported, exposed,
// or both. Only the compiler needs to follow the public signature closure.
func (info *groupImports) requiredPackages(edges []edge, verb string) []required {
	seen := map[string]bool{}
	var out []required
	for _, e := range edges {
		if info.own[e.to] || e.to == predef || seen[e.to] {
			continue
		}
		seen[e.to] = true
		out = append(out, required{pkg: e.to, why: e.from + " " + verb + " " + e.to})
	}
	sort.Slice(out, func(i, j int) bool { return out[i].pkg < out[j].pkg })
	return out
}

func (l *bosatsuLang) Resolve(c *config.Config, ix *resolve.RuleIndex, _ *repo.RemoteCache, r *rule.Rule, imports interface{}, from label.Label) {
	info, isGroup := imports.(*groupImports)
	if !isGroup || info == nil {
		return
	}
	if l.unreadable && !l.reportedUnreadable {
		l.reportedUnreadable = true
		log.Printf("bosatsu: some sources do not parse, so existing deps are kept along with exports and new groups get neither until they do")
	}
	if l.partialIndex || l.unreadable || info.keepDeps {
		if info.deps != nil {
			r.SetAttr("deps", info.deps)
		}
		if info.exports != nil {
			r.SetAttr("exports", info.exports)
		}
		return
	}
	recorded := map[string]bool{}
	resolveAttr := func(attr string, needs []required) {
		deps := map[string]bool{}
		for _, need := range needs {
			dep, found := provider(c, ix, need, from)
			if !found || dep.Equal(from) {
				continue
			}
			written := dep.Rel(from.Repo, from.Pkg).String()
			deps[written] = true
			if recorded[written] {
				continue
			}
			recorded[written] = true
			// Packages have no import cycles, but groups of them can.
			edge := groupEdge{from: display(c, from), to: display(c, dep), why: need.why}
			if cycle := l.edges.add(edge); cycle != nil {
				steps := make([]string, len(cycle))
				for i, e := range cycle {
					steps[i] = fmt.Sprintf("%s needs %s (%s)", e.from, e.to, e.why)
				}
				log.Printf("%s: its deps form a cycle: %s; split or regroup these packages", edge.from, strings.Join(steps, ", then "))
			}
		}
		if len(deps) == 0 {
			r.DelAttr(attr)
			return
		}
		labels := make([]string, 0, len(deps))
		for dep := range deps {
			labels = append(labels, dep)
		}
		sort.Strings(labels)
		r.SetAttr(attr, labels)
	}
	resolveAttr("deps", info.requiredPackages(info.imports, "imports"))
	resolveAttr("exports", info.requiredPackages(info.exposes, "exposes"))
}

// groupEdge is one dependency Resolve wrote, with the import route behind it.
type groupEdge struct {
	from, to, why string
}

type groupEdges struct {
	byFrom map[string][]groupEdge
}

// add records e. When e closes a cycle, it returns the cycle: e, then the
// recorded edges leading from e.to back to e.from.
func (g *groupEdges) add(e groupEdge) []groupEdge {
	// Breadth-first from e.to, remembering the edge that reached each group.
	reached := map[string]groupEdge{}
	queue := []string{e.to}
	seen := map[string]bool{e.to: true}
	for len(queue) > 0 && !seen[e.from] {
		next := queue[0]
		queue = queue[1:]
		for _, out := range g.byFrom[next] {
			if !seen[out.to] {
				seen[out.to] = true
				reached[out.to] = out
				queue = append(queue, out.to)
			}
		}
	}
	g.byFrom[e.from] = append(g.byFrom[e.from], e)
	if !seen[e.from] {
		return nil
	}
	var back []groupEdge
	for at := e.from; at != e.to; at = reached[at].from {
		back = append([]groupEdge{reached[at]}, back...)
	}
	return append([]groupEdge{e}, back...)
}

// display writes a label of this repository the way its BUILD files do.
func display(c *config.Config, l label.Label) string {
	if l.Repo == c.RepoName {
		l.Repo = ""
	}
	return l.String()
}

// provider finds the one target supplying a package: a resolve directive
// first, then the indexed handwritten and generated package groups.
func provider(c *config.Config, ix *resolve.RuleIndex, need required, from label.Label) (label.Label, bool) {
	spec := resolve.ImportSpec{Lang: languageName, Imp: need.pkg}
	if l, found := resolve.FindRuleWithOverride(c, spec, languageName); found {
		return l, true
	}
	var labels []label.Label
	for _, result := range ix.FindRulesByImportWithConfig(c, spec, languageName) {
		if !result.Label.Equal(from) {
			labels = append(labels, result.Label)
		}
	}
	route := need.why
	switch len(labels) {
	case 0:
		log.Printf("%s: no target supplies %s (%s); add a group holding it or a # gazelle:resolve bosatsu %s LABEL directive", display(c, from), need.pkg, route, need.pkg)
		return label.Label{}, false
	case 1:
		return labels[0], true
	default:
		names := make([]string, len(labels))
		for i, l := range labels {
			names[i] = display(c, l)
		}
		sort.Strings(names)
		log.Printf("%s: %s is supplied by %s (%s); choose one with a # gazelle:resolve bosatsu %s LABEL directive", display(c, from), need.pkg, strings.Join(names, " and "), route, need.pkg)
		return label.Label{}, false
	}
}
