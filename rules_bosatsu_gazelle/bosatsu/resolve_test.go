package bosatsu

import (
	"reflect"
	"testing"
)

func TestRequiredPackagesFollowsExposures(t *testing.T) {
	l := &bosatsuLang{headers: newHeaderCache()}
	// X imports Private but does not expose it, so only exposes reach the
	// result. Y exposes X back, so the walk must stop at a visited package.
	l.headers.exposes = map[string][]string{
		"X":   {"Y"},
		"Y":   {"Leaf", "X"},
		"Lib": {"Own"},
	}
	info := &groupImports{
		own: map[string]bool{"A": true, "Own": true},
		imports: []edge{
			{from: "A", to: "X"},
			{from: "A", to: predef},
			{from: "Own", to: "Lib"},
			{from: "A", to: "Own"},
		},
	}
	got := l.requiredPackages(info)
	want := []required{
		{pkg: "Leaf", why: []string{"A imports X", "X exposes Y", "Y exposes Leaf"}},
		{pkg: "Lib", why: []string{"Own imports Lib"}},
		{pkg: "X", why: []string{"A imports X"}},
		{pkg: "Y", why: []string{"A imports X", "X exposes Y"}},
	}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("requiredPackages = %+v, want %+v", got, want)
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
