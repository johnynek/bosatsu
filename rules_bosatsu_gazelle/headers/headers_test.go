package headers

import (
	"reflect"
	"strings"
	"testing"
)

// These cases document the grammar. The Bazel harness checks the reader
// against the compiler's `tool headers` on every tracked source and on the
// fixtures in testdata.

func TestParseAccepts(t *testing.T) {
	cases := []struct {
		name string
		src  string
		want Header
	}{
		{
			name: "package only, at end of input",
			src:  "package Foo/Bar",
			want: Header{Package: "Foo/Bar"},
		},
		{
			name: "comments, blank lines and tabs around clauses",
			src:  "# leading\n\npackage\tA # trailing\n\n# between\nfrom B import x\t# why\nexport y\nexposes B\n\ny = x\n",
			want: Header{Package: "A", Imports: []Import{{Package: "B", Names: []Name{{"x", "x"}}}}, Exposes: []string{"B"}},
		},
		{
			name: "renames, operators, constructors and backticks",
			src:  "package A\nfrom B import operator +, operator   <=> as cmp, Foo as Bar, `a b`, `x\\$` as y\n",
			want: Header{Package: "A", Imports: []Import{{Package: "B", Names: []Name{
				{"operator +", "operator +"}, {"operator <=>", "cmp"}, {"Foo", "Bar"}, {"`a b`", "`a b`"}, {"`x\\$`", "y"},
			}}}},
		},
		{
			name: "backtick escapes are spelled as the compiler spells them",
			src:  "package A\nfrom B import `\\x41'\\u0001\\o12`\n",
			want: Header{Package: "A", Imports: []Import{{Package: "B", Names: []Name{{"`A\\'\\u0001\\n`", "`A\\'\\u0001\\n`"}}}}},
		},
		{
			name: "parenthesized lists span lines with comments and a trailing comma",
			src:  "package A\nfrom B import (\n  x, # first\n  # alone\n  y as z,\n)\nexport (\n  q,\n  T(),\n  U,\n)\nexposes (\n  B,\n  C, )\n",
			want: Header{Package: "A", Imports: []Import{{Package: "B", Names: []Name{{"x", "x"}, {"y", "z"}}}}, Exposes: []string{"B", "C"}},
		},
		{
			name: "empty exposes and several exposes clauses",
			src:  "package A\nexposes ()\nexposes B, C\n",
			want: Header{Package: "A", Exposes: []string{"B", "C"}},
		},
		{
			name: "a body may start with bindings named like header keywords",
			src:  "package A\nexposes ()\n# body\nfrom = 1\nexport: Int = 1\nfromage = 1\n",
			want: Header{Package: "A"},
		},
		{
			name: "exported is a name, not an export clause",
			src:  "package A\nexported = 1\n",
			want: Header{Package: "A"},
		},
		{
			name: "operatorx is a name",
			src:  "package A\nfrom B import operatorx\n",
			want: Header{Package: "A", Imports: []Import{{Package: "B", Names: []Name{{"operatorx", "operatorx"}}}}},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			got, err := Parse([]byte(tc.src))
			if err != nil {
				t.Fatalf("Parse(%q): %v", tc.src, err)
			}
			if !reflect.DeepEqual(*got, tc.want) {
				t.Errorf("Parse(%q) = %+v, want %+v", tc.src, *got, tc.want)
			}
		})
	}
}

func TestParseRejects(t *testing.T) {
	cases := []struct{ name, src, message string }{
		{"empty file", "", "expected a package line"},
		{"indented package", " package A\n", "expected a package line"},
		{"byte-order mark", "\uFEFFpackage A\n", "expected a package line"},
		{"a trailing slash", "package A/\n", "after / in a package name"},
		{"CRLF line endings", "package A\r\nfrom B import x\r\n", "end of the line"},
		{"import after export", "package A\nexport run\n\nfrom B import work\n", "header keyword"},
		{"a dangling from", "package A\nfrom\n", "header keyword"},
		{"export after exposes", "package A\nexposes ()\nexport\n", "header keyword"},
		{"two export clauses", "package A\nexport a\nexport b\n", "header keyword"},
		{"exposes with no space", "package A\nexposes()\n", "header keyword"},
		{"a binding named from where imports may still start", "package A\nfrom = 1\n", "package name after from"},
		{"import with no space", "package A\nfrom B import(x)\n", "a space and an imported name after import"},
		{"import with no names", "package A\nfrom B import\n", "a space and an imported name after import"},
		{"from with no import", "package A\nfrom B x\n", "expected import after the package name"},
		{"an unclosed import list", "package A\nfrom B import (\nx = 1\n", "',' or ')'"},
		{"empty import parens", "package A\nfrom B import ()\n", "an imported name"},
		{"a rename with no name", "package A\nfrom B import x as\n", "after as"},
		{"renaming across kinds", "package A\nfrom B import x as Y\n", "a lowercase, backticked or operator name after as"},
		{"<- alone is not an operator", "package A\nfrom B import operator <-\n", "operator character"},
		{"= alone is not an operator", "package A\nfrom B import operator =\n", "operator character"},
		{"a bad escape", "package A\nfrom B import `\\q`\n", "escape"},
		{"a surrogate escape", "package A\nfrom B import `\\ud800`\n", "scalar"},
		{"an unterminated backticked name", "package A\nfrom B import `x\n", "unterminated"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			h, err := Parse([]byte(tc.src))
			if err == nil {
				t.Fatalf("Parse(%q) = %+v, want an error", tc.src, *h)
			}
			if !strings.Contains(err.Error(), tc.message) {
				t.Errorf("Parse(%q) error %q does not mention %q", tc.src, err, tc.message)
			}
		})
	}
}

func TestSummarizeMatchesHeadersCommand(t *testing.T) {
	h := &Header{
		Package: "A",
		Imports: []Import{
			{Package: "C", Names: []Name{{"z", "z"}}},
			{Package: "B", Names: []Name{{"y", "y"}, {"x", "w"}}},
			{Package: "C", Names: []Name{{"z", "z"}, {"a", "a"}}},
		},
		Exposes: []string{"C", "B", "C"},
	}
	got := Summarize("a.bosatsu", h)
	want := File{
		Path:    "a.bosatsu",
		Package: "A",
		Imports: []ImportSummary{
			{Package: "B", Names: []NameSummary{{"x", "w"}, {"y", "y"}}},
			{Package: "C", Names: []NameSummary{{"a", "a"}, {"z", "z"}}},
		},
		Exposes: []string{"B", "C"},
	}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("Summarize = %+v, want %+v", got, want)
	}
	// java.lang.String order puts U+1F600, whose UTF-16 form starts with a
	// surrogate, before U+FFFD; Go's byte order puts it after.
	if !less("\U0001F600", "\uFFFD") || less("\uFFFD", "\U0001F600") {
		t.Errorf("less does not follow UTF-16 order")
	}
}
