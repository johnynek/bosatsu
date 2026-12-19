package bosatsu

import (
	"log"
	"slices"
	"strings"

	"github.com/bazelbuild/bazel-gazelle/config"
	"github.com/bazelbuild/bazel-gazelle/rule"
)

const (
	testDirective   = "bosatsu_test"
	binaryDirective = "bosatsu_binary"
)

type binarySpec struct {
	name        string
	mainPackage string
}

// dirConfig holds one directory's directives. Unlike most Gazelle settings
// they are not inherited: a test or binary belongs to the directory whose
// BUILD file asks for it.
type dirConfig struct {
	protos   []string
	tests    []string
	binaries []binarySpec
}

func getDirConfig(c *config.Config) *dirConfig {
	if cfg, found := c.Exts[languageName].(*dirConfig); found {
		return cfg
	}
	return &dirConfig{}
}

func (*bosatsuLang) KnownDirectives() []string {
	return []string{testDirective, binaryDirective, protobufKind}
}

func (*bosatsuLang) Configure(c *config.Config, rel string, f *rule.File) {
	cfg := &dirConfig{}
	c.Exts[languageName] = cfg
	if f == nil {
		return
	}
	for _, d := range f.Directives {
		fields := strings.Fields(d.Value)
		switch d.Key {
		case protobufKind:
			if len(fields) != 1 {
				log.Printf("//%s: # gazelle:%s takes one proto_library name, got %q", rel, d.Key, d.Value)
				continue
			}
			if !slices.Contains(cfg.protos, fields[0]) {
				cfg.protos = append(cfg.protos, fields[0])
			}
		case testDirective:
			if len(fields) != 1 {
				log.Printf("//%s: # gazelle:%s takes one bosatsu_packages name, got %q", rel, d.Key, d.Value)
				continue
			}
			// A repeated directive asks for the same target again.
			if !slices.Contains(cfg.tests, fields[0]) {
				cfg.tests = append(cfg.tests, fields[0])
			}
		case binaryDirective:
			if len(fields) != 2 {
				log.Printf("//%s: # gazelle:%s takes a target name and a main package, got %q", rel, d.Key, d.Value)
				continue
			}
			spec := binarySpec{name: fields[0], mainPackage: fields[1]}
			if !slices.Contains(cfg.binaries, spec) {
				cfg.binaries = append(cfg.binaries, spec)
			}
		}
	}
}
