package bosatsu

import (
	"testing"

	"github.com/bazelbuild/bazel-gazelle/rule"
)

func TestProtoPackage(t *testing.T) {
	for file, want := range map[string]string{
		"book.proto":                 "Proto/Book",
		"demo/v1/user_profile.proto": "Proto/Demo/V1/UserProfile",
		"3d/httpServer/API-v1.proto": "Proto/T3d/HttpServer/ApiV1",
		"___/n2Data.proto":           "Proto/Value/N2Data",
	} {
		if got := protoPackage(file); got != want {
			t.Errorf("protoPackage(%q) = %q, want %q", file, got, want)
		}
	}
}

func TestProtoImportPath(t *testing.T) {
	proto := rule.NewRule("proto_library", "task_proto")
	check := func(src, want string) {
		t.Helper()
		if got, ok := protoImportPath("api", proto, src); got != want || ok != (want != "") {
			t.Errorf("protoImportPath(%q) = %q, %v, want %q", src, got, ok, want)
		}
	}
	check("task.proto", "api/task.proto")
	check("//api:task.proto", "api/task.proto")
	check(":generated", "")
	proto.SetAttr("strip_import_prefix", "schemas")
	proto.SetAttr("import_prefix", "v1")
	check("schemas/task.proto", "v1/task.proto")
	check("task.proto", "")
	proto.SetAttr("strip_import_prefix", "/api")
	check(":task.proto", "v1/task.proto")
}
