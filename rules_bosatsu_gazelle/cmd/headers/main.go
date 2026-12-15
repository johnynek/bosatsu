// Command headers writes the JSON that the compiler's `tool headers` writes,
// using the Go header reader. The Bazel harness runs both over the same
// files to keep the reader in step with the compiler.
//
//	headers --src FILE [--src FILE ...] --out FILE
package main

import (
	"bytes"
	"encoding/json"
	"flag"
	"fmt"
	"os"
	"strings"

	"github.com/johnynek/bosatsu/rules_bosatsu_gazelle/headers"
)

type sources []string

func (s *sources) String() string     { return strings.Join(*s, ",") }
func (s *sources) Set(v string) error { *s = append(*s, v); return nil }

func main() {
	var srcs sources
	flag.Var(&srcs, "src", "explicit Bosatsu source file (repeatable)")
	out := flag.String("out", "", "package-header JSON output")
	flag.Parse()
	if len(srcs) == 0 || *out == "" || flag.NArg() != 0 {
		fmt.Fprintln(os.Stderr, "usage: headers --src FILE [--src FILE ...] --out FILE")
		os.Exit(2)
	}

	// Distinct sorts as the jar does, by java.lang.String order.
	paths := headers.Distinct(srcs)
	index := headers.Index{SchemaVersion: 1, Packages: []headers.File{}}
	failed := false
	for _, path := range paths {
		src, err := os.ReadFile(path)
		if err != nil {
			fmt.Fprintf(os.Stderr, "%s: %v\n", path, err)
			failed = true
			continue
		}
		h, err := headers.Parse(src)
		if err != nil {
			fmt.Fprintf(os.Stderr, "%s:%v\n", path, err)
			failed = true
			continue
		}
		index.Packages = append(index.Packages, headers.Summarize(path, h))
	}
	if failed {
		os.Exit(1)
	}
	var data bytes.Buffer
	encoder := json.NewEncoder(&data)
	encoder.SetEscapeHTML(false)
	encoder.SetIndent("", "  ")
	err := encoder.Encode(index)
	if err == nil {
		err = os.WriteFile(*out, data.Bytes(), 0o644)
	}
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}
