package bosatsu

import (
	"flag"
	"testing"

	"github.com/bazelbuild/bazel-gazelle/config"
)

func TestClassifyKeepsWhatGazelleCannotRead(t *testing.T) {
	present := map[string]bool{"A.bosatsu": true}
	generated := map[string]bool{"Gen.bosatsu": true}
	for src, want := range map[string]srcKind{
		"A.bosatsu":             readSrc,
		"Gen.bosatsu":           keptSrc, // a genrule output in the same BUILD file
		"gen_srcs":              keptSrc, // a target named without a colon
		":gen_srcs":             keptSrc,
		"//other:Other.bosatsu": keptSrc,
		"sub/B.bosatsu":         keptSrc, // a file in a subdirectory is not read
		"Gone.bosatsu":          goneSrc,
	} {
		if got := classify(src, present, generated); got != want {
			t.Errorf("classify(%q) = %v, want %v", src, got, want)
		}
	}
}

func TestIndexesEverything(t *testing.T) {
	for _, tc := range []struct {
		name                      string
		indexLibraries, indexLazy bool
		args                      []string
		want                      bool
	}{
		{"-index=all naming a directory", true, false, []string{"-r=false", "app"}, true},
		{"-index=lazy with no directories", true, true, nil, true},
		{"-index=lazy naming a directory", true, true, []string{"app"}, false},
		{"-index=lazy without recursing", true, true, []string{"-r=false"}, false},
		{"-index=none", false, false, nil, false},
	} {
		fs := flag.NewFlagSet("gazelle", flag.ContinueOnError)
		fs.String("r", "true", "stands in for Gazelle's -r")
		if err := fs.Parse(tc.args); err != nil {
			t.Fatal(err)
		}
		c := &config.Config{IndexLibraries: tc.indexLibraries, IndexLazy: tc.indexLazy}
		if got := indexesEverything(fs, c); got != tc.want {
			t.Errorf("%s: indexesEverything = %v, want %v", tc.name, got, tc.want)
		}
	}
}
