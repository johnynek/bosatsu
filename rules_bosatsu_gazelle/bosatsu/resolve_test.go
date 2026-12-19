package bosatsu

import (
	"reflect"
	"testing"
)

func TestImportsAndExposuresAreIndependent(t *testing.T) {
	info := &groupImports{
		own: map[string]bool{"A": true, "Own": true},
		imports: []edge{
			{"A", "Private"}, {"A", predef}, {"Own", "Shared"}, {"A", "Own"}, {"A", "Shared"},
		},
		exposes: []edge{
			{"A", "Shared"}, {"A", "Inferred"}, {"A", predef}, {"A", "Own"},
		},
	}
	got := info.requiredPackages(info.imports, "imports")
	want := []required{{"Private", "A imports Private"}, {"Shared", "Own imports Shared"}}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("imports = %+v, want %+v", got, want)
	}
	got = info.requiredPackages(info.exposes, "exposes")
	want = []required{{"Inferred", "A exposes Inferred"}, {"Shared", "A exposes Shared"}}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("exposes = %+v, want %+v", got, want)
	}
}

func TestSameTarget(t *testing.T) {
	cases := []struct {
		value, rel, name string
		want             bool
	}{
		{":math", "lib", "math", true},
		{"//lib:math", "lib", "math", true},
		{"//lib", "lib", "lib", true},
		{"//other:math", "lib", "math", false},
		{"@repo//lib:math", "lib", "math", false},
		{"not a label", "lib", "math", false},
	}
	for _, tc := range cases {
		if got := sameTarget(tc.value, tc.rel, tc.name); got != tc.want {
			t.Errorf("sameTarget(%q, %q, %q) = %v, want %v", tc.value, tc.rel, tc.name, got, tc.want)
		}
	}
}

func TestGroupEdgesReportACycleOnce(t *testing.T) {
	g := &groupEdges{byFrom: map[string][]groupEdge{}}
	ab := groupEdge{from: "//a", to: "//b", why: "A imports B"}
	bc := groupEdge{from: "//b", to: "//c", why: "B imports C"}
	ca := groupEdge{from: "//c", to: "//a", why: "C imports A2"}
	for _, e := range []groupEdge{ab, bc, {from: "//a", to: "//c", why: "A imports C"}} {
		if cycle := g.add(e); cycle != nil {
			t.Fatalf("add(%+v) reported the cycle %+v in an acyclic graph", e, cycle)
		}
	}
	got := g.add(ca)
	// The shortest way back from //a to //c is the direct edge.
	want := []groupEdge{ca, {from: "//a", to: "//c", why: "A imports C"}}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("add(%+v) = %+v, want %+v", ca, got, want)
	}
	if cycle := g.add(groupEdge{from: "//d", to: "//d", why: "D imports D"}); len(cycle) != 1 {
		t.Errorf("a self edge gave the cycle %+v", cycle)
	}
}
