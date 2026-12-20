.PHONY: all seed clean
OPT ?= -O2 --single-module
COIL ?= $(if $(COIL_CLOJURE_COIL),$(COIL_CLOJURE_COIL),$(if $(wildcard build/toolchain/bin/coil),$(abspath build/toolchain/bin/coil),coil))
all: build/clj
sources := $(shell find src -name '*.coil') Coil.toml
build/darwin-arm64.o: src/ffi/darwin-arm64.S
	@mkdir -p build
	/usr/bin/clang -c $< -o $@
build/image-arm64.o: src/compiler/image-arm64.S
	@mkdir -p build
	/usr/bin/clang -c $< -o $@
members := $(sort $(wildcard runtime/compat/*.coil))
build/jvm-members.o: $(members) $(wildcard sdk/*.coil) tools/coil-module
	@mkdir -p build
	COIL_CLOJURE_COIL="$(COIL)" tools/coil-module --builtins $@ $(members)
objects := build/darwin-arm64.o build/image-arm64.o build/jvm-members.o
build/libclj.a: $(sources) $(objects)
	@mkdir -p build
	"$(COIL)" build src/launcher.coil --release --lib $(OPT) -o $@
	/usr/bin/ar rcs $@ $(objects)
build/stage0: build/libclj.a bootstrap/host.ir bootstrap/character.bin tools/link-image
	tools/link-image $@ stage0
kernel := build/kernel.code build/kernel.compact build/kernel.host build/kernel.characters build/kernel.symbols
# stage0 writes the whole set in one invocation, ending with kernel.data.
# Repair a missing sibling exactly once, even with parallel make on macOS.
ifneq ($(words $(wildcard $(kernel))),$(words $(kernel)))
.PHONY: build/kernel.data
endif
build/kernel.data: build/stage0 bootstrap/jolt.ir
	./build/stage0 --emit-kernel build/kernel
$(kernel): | build/kernel.data ;
build/clj: $(kernel) build/kernel.data build/libclj.a tools/link-image
	tools/link-image $@ cli
seed:
	@mkdir -p build
	tools/export-seed
clean:
	rm -rf build

build/corpus: $(sources) tests/corpus.coil $(objects)
	@mkdir -p build
	"$(COIL)" build tests/corpus.coil --release $(OPT) -licucore -lz -lcompression $(foreach obj,$(objects),--link-flag $(obj)) -o $@
JOLT_ROOT ?= ../jolt
.PHONY: corpus
corpus: build/corpus
	JOLT_ROOT="$(JOLT_ROOT)" tools/corpus $(ARGS)

.PHONY: test-aot
test-aot: build/clj
	tests/aot/run

.PHONY: test-host
test-host: build/clj
	COIL_CLOJURE_COIL="$(COIL)" tests/host/run

.PHONY: test-jvm
test-jvm: build/clj
	tests/jvm/run

# Only the compiler and its dependencies belong in this executable.
# Application sources and macro namespaces come from the caller's src/.
build/cljsc: build/clj tests/cljs/deps.edn $(shell find stdlib tools/cljs -type f)
	@set -eu; dir=$$(mktemp -d "$(abspath build)/cljsc.XXXXXXXX"); \
	trap 'rm -rf "$$dir"' EXIT; cp tests/cljs/deps.edn "$$dir"; \
	cp -R tools/cljs "$$dir/src"; cd "$$dir"; \
	unset CLASSPATH JOLT_PATH JOLT_PWD; \
	JOLT_NO_USER_DEPS=1 COIL_CLOJURE_HOME="$(CURDIR)" "$(abspath build/clj)" build -m coil.cljs -o "$(abspath $@)"

.PHONY: test-cljs bench-cljs
test-cljs: build/cljsc
	tests/cljs/run
bench-cljs: build/cljsc
	tools/bench-cljs

.PHONY: bench
bench: build/clj
	JOLT_ROOT="$(JOLT_ROOT)" tools/bench $(ARGS)
