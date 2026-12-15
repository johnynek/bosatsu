package headers

import (
	"sort"
	"unicode/utf16"
)

// The JSON that `tool headers` writes (schema version 1), so the harness can
// compare the two readers' outputs directly.

// File is one source file's entry.
type File struct {
	Path    string          `json:"path"`
	Package string          `json:"package"`
	Imports []ImportSummary `json:"imports"`
	Exposes []string        `json:"exposes"`
}

// ImportSummary merges every clause importing one package.
type ImportSummary struct {
	Package string        `json:"package"`
	Names   []NameSummary `json:"names"`
}

// NameSummary is an imported name in its source spelling.
type NameSummary struct {
	Original string `json:"original"`
	Local    string `json:"local"`
}

// Index is the whole output.
type Index struct {
	SchemaVersion int    `json:"schema_version"`
	Packages      []File `json:"packages"`
}

// less orders strings as java.lang.String.compareTo does: by UTF-16 code
// unit, which differs from Go's byte order above U+FFFF.
func less(a, b string) bool {
	ua, ub := utf16.Encode([]rune(a)), utf16.Encode([]rune(b))
	for i := 0; i < len(ua) && i < len(ub); i++ {
		if ua[i] != ub[i] {
			return ua[i] < ub[i]
		}
	}
	return len(ua) < len(ub)
}

// Summarize gives HeadersCommand's entry for one header: imports grouped by
// package in package order, each package's distinct names sorted, and the
// distinct exposed packages sorted.
func Summarize(path string, h *Header) File {
	names := map[string]map[NameSummary]bool{}
	for _, imp := range h.Imports {
		if names[imp.Package] == nil {
			names[imp.Package] = map[NameSummary]bool{}
		}
		for _, n := range imp.Names {
			names[imp.Package][NameSummary{Original: n.Original, Local: n.Local}] = true
		}
	}
	imports := []ImportSummary{}
	for pkg, set := range names {
		entry := ImportSummary{Package: pkg, Names: []NameSummary{}}
		for n := range set {
			entry.Names = append(entry.Names, n)
		}
		sort.Slice(entry.Names, func(i, j int) bool {
			a, b := entry.Names[i], entry.Names[j]
			if a.Original != b.Original {
				return less(a.Original, b.Original)
			}
			return less(a.Local, b.Local)
		})
		imports = append(imports, entry)
	}
	sort.Slice(imports, func(i, j int) bool { return less(imports[i].Package, imports[j].Package) })
	return File{Path: path, Package: h.Package, Imports: imports, Exposes: Distinct(h.Exposes)}
}

// Distinct sorts names in java.lang.String order and removes repeats.
func Distinct(names []string) []string {
	seen := map[string]bool{}
	out := []string{}
	for _, n := range names {
		if !seen[n] {
			seen[n] = true
			out = append(out, n)
		}
	}
	sort.Slice(out, func(i, j int) bool { return less(out[i], out[j]) })
	return out
}
