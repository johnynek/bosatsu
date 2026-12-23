.PHONY: install bench test_external

OS := $(shell uname)
ROOTDIR ?= $(shell git rev-parse --show-toplevel)
VERSION ?= $(shell $(ROOTDIR)/bosatsuj version -g)
CC ?= cc
PKG_CONFIG ?= pkg-config
PROFILE ?= release
CPPFLAGS ?=
LIBS ?=
VENDORED_DEPS ?= 0

ifeq ($(PROFILE),debug)
	CFLAGS ?= -O0 -g3
	LDFLAGS ?=
	RUNTIME_DEBUG_CPPFLAGS := -DBSTS_RUNTIME_DEBUG_CHECKS=1
else ifeq ($(PROFILE),release)
	CFLAGS ?= -O3 -flto
	LDFLAGS ?= -flto
	RUNTIME_DEBUG_CPPFLAGS :=
else
$(error PROFILE must be one of: release, debug)
endif

ifeq ($(VENDORED_DEPS),1)
GC_CFLAGS :=
GC_LIBS :=
LIBUV_CFLAGS :=
LIBUV_LIBS :=
else
# Prefer pkg-config for portability.
GC_CFLAGS := $(shell $(PKG_CONFIG) --cflags bdw-gc 2>/dev/null)
GC_LIBS := $(shell $(PKG_CONFIG) --libs bdw-gc 2>/dev/null)
LIBUV_CFLAGS := $(shell $(PKG_CONFIG) --cflags libuv 2>/dev/null)
LIBUV_LIBS := $(shell $(PKG_CONFIG) --libs libuv 2>/dev/null)

# Fallbacks for environments without pkg-config metadata.
ifeq ($(strip $(GC_CFLAGS)$(GC_LIBS)),)
ifeq ($(OS),Darwin)
ifneq ($(wildcard /opt/homebrew/opt/bdw-gc/include/gc.h),)
GC_CFLAGS += -I/opt/homebrew/opt/bdw-gc/include
GC_LIBS += -L/opt/homebrew/opt/bdw-gc/lib -lgc
else ifneq ($(wildcard /usr/local/opt/bdw-gc/include/gc.h),)
GC_CFLAGS += -I/usr/local/opt/bdw-gc/include
GC_LIBS += -L/usr/local/opt/bdw-gc/lib -lgc
else ifneq ($(wildcard /opt/local/include/gc.h),)
GC_CFLAGS += -I/opt/local/include
GC_LIBS += -L/opt/local/lib -lgc
else
GC_LIBS += -lgc
endif
else ifeq ($(OS),Linux)
GC_LIBS += -lgc
endif
endif

# Fallbacks for environments without pkg-config metadata.
ifeq ($(strip $(LIBUV_CFLAGS)$(LIBUV_LIBS)),)
ifeq ($(OS),Darwin)
ifneq ($(wildcard /opt/homebrew/opt/libuv/include/uv.h),)
LIBUV_CFLAGS += -I/opt/homebrew/opt/libuv/include
LIBUV_LIBS += -L/opt/homebrew/opt/libuv/lib -luv
else ifneq ($(wildcard /usr/local/opt/libuv/include/uv.h),)
LIBUV_CFLAGS += -I/usr/local/opt/libuv/include
LIBUV_LIBS += -L/usr/local/opt/libuv/lib -luv
else ifneq ($(wildcard /opt/local/include/uv.h),)
LIBUV_CFLAGS += -I/opt/local/include
LIBUV_LIBS += -L/opt/local/lib -luv
else
LIBUV_LIBS += -luv
endif
else ifeq ($(OS),Linux)
LIBUV_LIBS += -luv
endif
endif
endif

ALL_CPPFLAGS := $(CPPFLAGS) $(RUNTIME_DEBUG_CPPFLAGS) $(GC_CFLAGS) $(LIBUV_CFLAGS)
# The Prog runtime registers an IO worker with Boehm even when callers
# supply their vendored include and library paths manually.
ifeq ($(filter -DGC_THREADS -DGC_THREADS=%,$(ALL_CPPFLAGS)),)
ALL_CPPFLAGS += -DGC_THREADS
endif
ALL_LIBS := $(GC_LIBS) $(LIBUV_LIBS) $(LIBS) -lm

all: bosatsu_runtime.o test_out test_external bosatsu_ext_Bosatsu_l_Predef.o bosatsu_ext_Bosatsu_l_Prog.o bosatsu_ext_Bosatsu_l_IO_l_Core.o bosatsu_ext_Bosatsu_l_Bytes.o bosatsu_ext_Bosatsu_l_Array.o bosatsu_ext_Bosatsu_l_Num_l_Float64.o bosatsu_ext_Bosatsu_l_Num_l_Int64.o bosatsu_ext_Bosatsu_l_Lazy.o bosatsu_ext_Bosatsu_l_Eval.o

bosatsu_generated.h: typegen.py
	python3 typegen.py impls > bosatsu_generated.h

bosatsu_decls_generated.h: typegen.py
	python3 typegen.py headers > bosatsu_decls_generated.h

bosatsu_runtime.o: bosatsu_runtime.h bosatsu_runtime.c bosatsu_utf8_internal.h bosatsu_decls_generated.h bosatsu_generated.h
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_runtime.c

# this has test code for the runtime and selected predef/prog/io externs
test_exe: test.c bosatsu_utf8_internal.h bosatsu_ext_Bosatsu_l_Proto_l_Wire.h bosatsu_runtime.o bosatsu_ext_Bosatsu_l_Predef.o bosatsu_ext_Bosatsu_l_Array.o bosatsu_ext_Bosatsu_l_Num_l_Float64.o bosatsu_ext_Bosatsu_l_Num_l_Int64.o bosatsu_ext_Bosatsu_l_Prog.o bosatsu_ext_Bosatsu_l_IO_l_Core.o bosatsu_ext_Bosatsu_l_Bytes.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -o test_exe test.c bosatsu_runtime.o bosatsu_ext_Bosatsu_l_Predef.o bosatsu_ext_Bosatsu_l_Array.o bosatsu_ext_Bosatsu_l_Num_l_Float64.o bosatsu_ext_Bosatsu_l_Num_l_Int64.o bosatsu_ext_Bosatsu_l_Prog.o bosatsu_ext_Bosatsu_l_IO_l_Core.o bosatsu_ext_Bosatsu_l_Bytes.o $(LDFLAGS) $(ALL_LIBS)

test_out: test_exe
	./test_exe > output.log 2>&1 || { cat output.log; rm -f output.log; false; }
	touch test_out

bench_exe: bench.c bosatsu_runtime.o bosatsu_ext_Bosatsu_l_Predef.o bosatsu_ext_Bosatsu_l_Prog.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -o bench_exe bench.c bosatsu_runtime.o bosatsu_ext_Bosatsu_l_Predef.o bosatsu_ext_Bosatsu_l_Prog.o $(LDFLAGS) $(ALL_LIBS)

bench: bench_exe
	./bench_exe

bosatsu_ext_Bosatsu_l_Predef.o: bosatsu_ext_Bosatsu_l_Predef.c bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Predef.c

bosatsu_ext_Bosatsu_l_Prog.o: bosatsu_ext_Bosatsu_l_Prog.c bosatsu_ext_Bosatsu_l_Prog.h bosatsu_ext_Bosatsu_l_Prog_l_Concurrent.h bosatsu_ext_Bosatsu_l_Prog_internal.h bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Prog.c

bosatsu_ext_Bosatsu_l_IO_l_Core.o: bosatsu_ext_Bosatsu_l_IO_l_Core.c bosatsu_ext_Bosatsu_l_Prog_internal.h bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_IO_l_Core.c

bosatsu_ext_Bosatsu_l_Bytes.o: bosatsu_ext_Bosatsu_l_Bytes.c bosatsu_ext_Bosatsu_l_Bytes.h bosatsu_array_internal.h bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Bytes.c

bosatsu_ext_Bosatsu_l_Array.o: bosatsu_ext_Bosatsu_l_Array.c bosatsu_ext_Bosatsu_l_Array.h bosatsu_array_internal.h bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Array.c

bosatsu_ext_Bosatsu_l_Num_l_Float64.o: bosatsu_ext_Bosatsu_l_Num_l_Float64.c bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Num_l_Float64.c

bosatsu_ext_Bosatsu_l_Num_l_Int64.o: bosatsu_ext_Bosatsu_l_Num_l_Int64.c bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Num_l_Int64.c

bosatsu_ext_Bosatsu_l_Lazy.o: bosatsu_ext_Bosatsu_l_Lazy.c bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Lazy.c

bosatsu_ext_Bosatsu_l_Eval.o: bosatsu_ext_Bosatsu_l_Eval.c bosatsu_runtime.o
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror -c bosatsu_ext_Bosatsu_l_Eval.c

# Recreate the archive so renamed objects do not survive an incremental build.
bosatsu_platform.a: bosatsu_ext_Bosatsu_l_Predef.o bosatsu_ext_Bosatsu_l_Prog.o bosatsu_ext_Bosatsu_l_IO_l_Core.o bosatsu_ext_Bosatsu_l_Bytes.o bosatsu_ext_Bosatsu_l_Array.o bosatsu_ext_Bosatsu_l_Num_l_Float64.o bosatsu_ext_Bosatsu_l_Num_l_Int64.o bosatsu_ext_Bosatsu_l_Lazy.o bosatsu_ext_Bosatsu_l_Eval.o bosatsu_runtime.o Makefile
	rm -f $@.tmp
	ar rcs $@.tmp $(filter %.o,$^)
	mv -f $@.tmp $@

boehm_example: boehm_example.c
	$(CC) $(ALL_CPPFLAGS) $(CFLAGS) boehm_example.c $(LDFLAGS) $(ALL_LIBS) -o boehm_example

IO_HEADERS := $(wildcard bosatsu_ext_Bosatsu_l_IO_l_*.h)

PUBLIC_HEADERS := bosatsu_decls_generated.h \
	bosatsu_ext_Bosatsu_l_Predef.h \
	bosatsu_ext_Bosatsu_l_Prog.h \
	bosatsu_ext_Bosatsu_l_Prog_l_Concurrent.h \
	$(IO_HEADERS) \
	bosatsu_ext_Bosatsu_l_Proto_l_Wire.h \
	bosatsu_ext_Bosatsu_l_Bytes.h \
	bosatsu_ext_Bosatsu_l_Array.h \
	bosatsu_ext_Bosatsu_l_Num_l_Float64.h \
	bosatsu_ext_Bosatsu_l_Num_l_Int64.h \
	bosatsu_ext_Bosatsu_l_Lazy.h \
	bosatsu_ext_Bosatsu_l_Eval.h \
	bosatsu_runtime.h

install: bosatsu_platform.a $(PUBLIC_HEADERS)
	python3 install.py --root $(ROOTDIR) $(addprefix --include ,$(PUBLIC_HEADERS)) --lib bosatsu_platform.a --version $(VERSION) --cc="$(CC)" --cflags="$(CFLAGS)" --cppflags="$(ALL_CPPFLAGS)" --ldflags="$(LDFLAGS)" --libs="$(ALL_LIBS)" --pkg-config="$(PKG_CONFIG)" --profile="$(PROFILE)"

# Compile outside the source tree so a private header cannot satisfy a
# missing installed dependency. Exercise the same install target users run.
test_external: test_external.c bosatsu_platform.a $(PUBLIC_HEADERS)
	set -eu; root=$$(mktemp -d); trap 'rm -rf "$$root"' EXIT; \
	$(MAKE) install ROOTDIR="$$root" VERSION=test; \
	prefix="$$root/.bosatsuc/test"; \
	test ! -e "$$prefix/include/bosatsu_generated.h"; \
	cp test_external.c "$$root/"; \
	$(CC) -I"$$prefix/include" $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror \
	  "$$root/test_external.c" "$$prefix/lib/bosatsu_platform.a" \
	  $(LDFLAGS) $(ALL_LIBS) -o "$$root/test_external"; \
	"$$root/test_external"; \
	$(CC) -I"$$prefix/include" $(ALL_CPPFLAGS) $(CFLAGS) -Wall -Werror \
	  -std=c11 -pedantic-errors -D_DEFAULT_SOURCE -DBSTS_BOX_PURE_FUNCTIONS \
	  "$$root/test_external.c" "$$prefix/lib/bosatsu_platform.a" \
	  $(LDFLAGS) $(ALL_LIBS) -o "$$root/test_boxed"; \
	"$$root/test_boxed"
