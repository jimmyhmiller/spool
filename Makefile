.PHONY: all seed clean FORCE
OPT ?= --backend native -O2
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
# macOS make compares timestamps to the second. Compare the compiler and
# flags of each successful build directly, including rapid option changes.
compiler := $(shell command -v "$(COIL)")
config = printf '%s\n' "$(compiler)" "$(OPT)"
changed = $(shell $(config) | cmp -s - $(1).config || echo FORCE)
build/jvm-members.o: $(members) $(wildcard sdk/*.coil) tools/coil-module $(compiler) $(call changed,build/jvm-members.o)
	@mkdir -p build
	COIL_CLOJURE_COIL="$(COIL)" COIL_CLOJURE_OPT="$(OPT)" tools/coil-module --builtins $@ $(members)
	@$(config) > $@.config
objects := build/darwin-arm64.o build/image-arm64.o build/jvm-members.o
build/libclj.a: $(sources) $(objects) $(compiler) $(call changed,build/libclj.a)
	@mkdir -p build
	"$(COIL)" build src/launcher.coil --release --lib $(OPT) -o $@
	/usr/bin/ar rcs $@ $(objects)
	@$(config) > $@.config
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

build/corpus: $(sources) tests/corpus.coil $(objects) $(compiler) $(call changed,build/corpus)
	@mkdir -p build
	"$(COIL)" build tests/corpus.coil --release $(OPT) -licucore -lz -lcompression $(foreach obj,$(objects),--link-flag $(obj)) -o $@
	@$(config) > $@.config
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
build/cljsc build/cljsc-jit: cljs-entry = coil.cljs
build/cljsc build/cljsc-jit: cljs-source = tools/cljs
build/cljsc build/cljsc-jit: $(shell find tools/cljs -type f)
build/cljsc-bench-jit: cljs-entry = coil.cljs-bench
build/cljsc-bench-jit: cljs-source = tools/cljs-bench
build/cljsc-bench-jit: $(shell find tools/cljs-bench -type f)
build/cljsc-jit build/cljsc-bench-jit: java-option = --jit-java
build/cljsc build/cljsc-jit build/cljsc-bench-jit: build/clj tests/cljs/deps.edn $(shell find stdlib -type f)
	@set -eu; dir=$$(mktemp -d "$(abspath build)/cljsc.XXXXXXXX"); \
	trap 'rm -rf "$$dir"' EXIT; cp tests/cljs/deps.edn "$$dir"; \
	cp -R $(cljs-source) "$$dir/src"; cd "$$dir"; \
	unset CLASSPATH JOLT_PATH JOLT_PWD; \
	JOLT_NO_USER_DEPS=1 COIL_CLOJURE_HOME="$(CURDIR)" "$(abspath build/clj)" build $(java-option) -m $(cljs-entry) -o "$(abspath $@)"

.PHONY: test-cljs bench-cljs bench-cljs-warm
test-cljs: build/cljsc
	tests/cljs/run
bench-cljs: build/cljsc
	tools/bench-cljs
bench-cljs-warm: build/cljsc-bench-jit
	tools/bench-cljs --warm

.PHONY: bench
bench: build/clj
	JOLT_ROOT="$(JOLT_ROOT)" tools/bench $(ARGS)
