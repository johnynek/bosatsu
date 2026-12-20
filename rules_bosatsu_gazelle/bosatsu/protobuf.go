package bosatsu

import (
	"log"
	"path"
	"regexp"
	"strings"

	"github.com/bazelbuild/bazel-gazelle/label"
	"github.com/bazelbuild/bazel-gazelle/language"
	"github.com/bazelbuild/bazel-gazelle/resolve"
	"github.com/bazelbuild/bazel-gazelle/rule"
)

// Only the proto import path is shared with ProtoNaming.filePackage. Gazelle
// need not read a schema, follow proto deps, or generate any Bosatsu source.
var (
	wordBoundary = regexp.MustCompile("([a-z0-9])([A-Z])")
	word         = regexp.MustCompile("[A-Za-z0-9]+")
)

func protoPackage(importPath string) string {
	parts := strings.Split(strings.TrimSuffix(importPath, ".proto"), "/")
	for i, part := range parts {
		tokens := word.FindAllString(wordBoundary.ReplaceAllString(part, "$1 $2"), -1)
		var name strings.Builder
		if len(tokens) == 0 {
			name.WriteString("Value")
		} else if tokens[0][0] >= '0' && tokens[0][0] <= '9' {
			name.WriteByte('T')
		}
		for _, token := range tokens {
			name.WriteString(strings.ToUpper(token[:1]))
			name.WriteString(strings.ToLower(token[1:]))
		}
		parts[i] = name.String()
	}
	return "Proto/" + strings.Join(parts, "/")
}

// Match proto_library's order: strip a repository-absolute or package-relative
// prefix first, then add import_prefix. The default strip_import_prefix is "/".
func protoImportPath(rel string, proto *rule.Rule, src string) (string, bool) {
	file, err := label.Parse(src)
	if err != nil {
		return "", false
	}
	file = file.Abs("", rel)
	if file.Repo != "" || !strings.HasSuffix(file.Name, ".proto") {
		return "", false
	}
	name := path.Join(file.Pkg, file.Name)
	strip := proto.AttrString("strip_import_prefix")
	if proto.Attr("strip_import_prefix") != nil {
		if strip == "" {
			return "", false
		}
		if !strings.HasPrefix(strip, "/") {
			strip = path.Join(rel, strip)
		}
		strip = strings.Trim(strip, "/")
		if strip != "" {
			var ok bool
			if name, ok = strings.CutPrefix(name, strip+"/"); !ok {
				return "", false
			}
		}
	}
	prefix := proto.AttrString("import_prefix")
	if proto.Attr("import_prefix") != nil && prefix == "" {
		return "", false
	}
	return path.Join(prefix, name), true
}

func protobufImports(r *rule.Rule, f *rule.File) []resolve.ImportSpec {
	deps := r.AttrStrings("deps")
	if len(deps) != 1 {
		return nil
	}
	dep, err := label.Parse(deps[0])
	if err != nil || !sameTarget(deps[0], f.Pkg, dep.Name) {
		return nil
	}
	proto := existingRule(f, dep.Name)
	if proto == nil || proto.Kind() != "proto_library" {
		return nil
	}
	var specs []resolve.ImportSpec
	for _, src := range proto.AttrStrings("srcs") {
		if name, ok := protoImportPath(f.Pkg, proto, src); ok {
			specs = append(specs, resolve.ImportSpec{Lang: languageName, Imp: protoPackage(name)})
		}
	}
	return specs
}

func generateProtobuf(args language.GenerateArgs, res *language.GenerateResult, name string) {
	proto := nameHolder(args.File, args.OtherGen, name)
	if proto == nil || proto.Kind() != "proto_library" {
		log.Printf("//%s: # gazelle:%s %s: no such proto_library here", args.Rel, protobufKind, name)
		return
	}
	for _, r := range args.File.Rules {
		deps := r.AttrStrings("deps")
		if r.Kind() == protobufKind && len(deps) == 1 && sameTarget(deps[0], args.Rel, name) {
			return
		}
	}
	wrapper := strings.TrimSuffix(name, "_proto") + "_bosatsu_proto"
	if conflict := nameHolder(args.File, res.Gen, wrapper); conflict != nil {
		log.Printf("//%s: # gazelle:%s %s: %s is already a %s", args.Rel, protobufKind, name, wrapper, conflict.Kind())
		return
	}
	r := rule.NewRule(protobufKind, wrapper)
	r.SetAttr("deps", []string{":" + name})
	r.SetAttr("visibility", []string{"//visibility:public"})
	res.Gen = append(res.Gen, r)
	res.Imports = append(res.Imports, nil)
}
