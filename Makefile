.PHONY: all seed clean FORCE
OPT ?= --backend native -O2
COIL ?= $(if $(SPOOL_COIL),$(SPOOL_COIL),$(if $(wildcard build/toolchain/bin/coil),$(abspath build/toolchain/bin/coil),coil))
all: build/spool
sources := $(shell find src -name '*.coil') src/jvm/java.rules Coil.toml
# The machine code of the system that this runs on. See tools/icu-names for
# icu.o.
ifeq ($(shell uname -s),Darwin)
CC := /usr/bin/clang
native := build/darwin-arm64.o build/image-arm64.o
ffi-object := build/darwin-arm64.o
libraries := -licucore -lz -lcompression
else
ifneq ($(shell uname -sm),Linux x86_64)
$(error Spool runs on macOS with Apple Silicon and on Linux with x86-64, not on $(shell uname -sm))
endif
CC := $(or $(shell command -v clang),$(shell command -v cc))
native := build/linux-x64.o
ffi-object := build/linux-x64.o
libraries := --link-flag $(CURDIR)/build/icu.o -lz -lm
all build/stage0 build/spool-core build/spool build/corpus: build/icu.o
endif
export CC
build/%.o: src/ffi/%.S
	@mkdir -p build
	$(CC) -c $< -o $@
build/%.o: src/compiler/%.S
	@mkdir -p build
	$(CC) -c $< -o $@
members := $(sort $(wildcard runtime/compat/*.coil))
# macOS make compares timestamps to the second. Compare the compiler and
# flags of each successful build directly, including rapid option changes.
compiler := $(shell command -v "$(COIL)")
STOGIR ?= $(SPOOL_STOGIR)
build-coil := "$(COIL)"
ifneq ($(strip $(STOGIR)),)
backend-id := $(shell tools/stogir-local "$(STOGIR)" --id)
ifeq ($(backend-id),)
$(error Cannot identify STOGIR=$(STOGIR))
endif
build-coil := tools/stogir-local "$(STOGIR)" "$(abspath $(compiler))"
sources += tools/stogir-local
endif
config = printf '%s\n' "$(compiler)" "$(OPT)" "$(backend-id)"
changed = $(shell $(config) | cmp -s - $(1).config || echo FORCE)
build/jvm-members.o: $(members) $(wildcard sdk/*.coil) tools/coil-module $(compiler) $(call changed,build/jvm-members.o)
	@mkdir -p build
	SPOOL_COIL="$(COIL)" SPOOL_OPT="$(OPT)" tools/coil-module --builtins $@ $(members)
	@$(config) > $@.config
objects := $(native) build/jvm-members.o
build/libclj.a: $(sources) $(objects) $(compiler) $(call changed,build/libclj.a)
	@mkdir -p build
	$(build-coil) build src/launcher.coil --release --lib $(OPT) -o "$(abspath $@)"
	ar rcs $@ $(objects)
	@$(config) > $@.config
build/icu.o: tools/icu-names build/libclj.a
	tools/icu-names build/libclj.a $@
build/stage0: build/libclj.a bootstrap/host.ir bootstrap/character.bin tools/link-image
	tools/link-image $@ stage0
kernel := build/kernel.code build/kernel.compact build/kernel.host build/kernel.characters build/kernel.symbols
# stage0 writes the whole set in one invocation, ending with kernel.data.
# Repair a missing sibling exactly once, even with parallel make on macOS.
ifneq ($(words $(wildcard $(kernel))),$(words $(kernel)))
.PHONY: build/kernel.data
endif
build/kernel.data: build/stage0 bootstrap/spool.ir
	./build/stage0 --emit-kernel build/kernel
$(kernel): | build/kernel.data ;
# The program without its tools, which compiles them.
build/spool-core: $(kernel) build/kernel.data build/libclj.a tools/link-image
	tools/link-image $@ cli
tool-sources := $(shell find stdlib compatibility -name '*.clj' -o -name '*.cljc')
# Libraries that many programs load, which the tools do not need: java.time.
included := spool.time.fields spool.time.format spool.uncaught
build/tools.names: build/spool-core $(tool-sources)
	SPOOL_HOME="$(CURDIR)" SPOOL_NO_USER_DEPS=1 ./build/spool-core build -m spool.command $(addprefix --include ,$(included)) --units build/tools
build/spool: build/tools.names
	tools/link-image $@ cli "$(abspath build/tools)"
# clojure.core and the compiler, from core/ and stdlib/, compiled by Spool
# itself. A macro or a part of the compiler takes effect in the round after it.
seed: build/spool-core
	./build/spool-core tools/seed.clj build/seed.ir
	cp build/seed.ir bootstrap/spool.ir
	$(MAKE) -s build/spool-core
	./build/spool-core tools/seed.clj build/seed.ir
	cp build/seed.ir bootstrap/spool.ir
	$(MAKE) -s build/spool-core
	./build/spool-core tools/seed.clj build/seed.ir
	cmp build/seed.ir bootstrap/spool.ir
	$(MAKE) -s build/spool
clean:
	rm -rf build

build/corpus: $(sources) tests/corpus.coil $(objects) $(compiler) $(call changed,build/corpus)
	@mkdir -p build
	$(build-coil) build tests/corpus.coil --release $(OPT) $(libraries) $(foreach obj,$(objects),--link-flag "$(abspath $(obj))") -o "$(abspath $@)"
	@$(config) > $@.config
JOLT_ROOT ?= ../jolt
.PHONY: corpus
corpus: build/corpus
	JOLT_ROOT="$(JOLT_ROOT)" tools/corpus $(ARGS)

.PHONY: test-aot
test-aot: build/spool
	tests/aot/run

# core.async's own tests, from a clone of its repository.
.PHONY: test-core-async
test-core-async: build/spool
	tests/core-async/run

.PHONY: test-host
test-host: build/spool
	SPOOL_COIL="$(COIL)" tests/host/run

build/heap-test: src/rt/heap.coil src/rt/scheduler.coil tests/heap.coil $(ffi-object) $(compiler) $(call changed,build/heap-test)
	$(build-coil) build tests/heap.coil --release $(OPT) --link-flag "$(abspath $(ffi-object))" -o "$(abspath $@)"
	@$(config) > $@.config
.PHONY: test-heap test-jvm
test-heap: build/heap-test
	./build/heap-test
test-jvm: build/spool test-heap
	tests/jvm/run
	tests/jvm/adaptive/run
	python3 tests/jvm/diagnostics.py

.PHONY: bench-jvm
bench-jvm: build/spool
	tools/bench-jvm $(ARGS)

# Only the compiler and its dependencies belong in this executable.
# Application sources and macro namespaces come from the caller's src/.
build/cljsc build/cljsc-jit: cljs-entry = spool.cljs
build/cljsc build/cljsc-jit: cljs-source = tools/cljs
build/cljsc build/cljsc-jit: $(shell find tools/cljs -type f)
build/cljsc-bench-jit: cljs-entry = spool.cljs-bench
build/cljsc-bench-jit: cljs-source = tools/cljs-bench
build/cljsc-bench-jit: $(shell find tools/cljs-bench -type f)
build/cljsc-jit build/cljsc-bench-jit: java-option = --jit-java
build/cljsc build/cljsc-jit build/cljsc-bench-jit: build/spool tests/cljs/deps.edn $(shell find stdlib -type f)
	@set -eu; dir=$$(mktemp -d "$(abspath build)/cljsc.XXXXXXXX"); \
	trap 'rm -rf "$$dir"' EXIT; cp tests/cljs/deps.edn "$$dir"; \
	cp -R $(cljs-source) "$$dir/src"; cd "$$dir"; \
	unset CLASSPATH SPOOL_PATH SPOOL_PWD; \
	SPOOL_NO_USER_DEPS=1 SPOOL_HOME="$(CURDIR)" "$(abspath build/spool)" build $(java-option) -m $(cljs-entry) -o "$(abspath $@)"

.PHONY: test-cljs bench-cljs bench-cljs-warm
test-cljs: build/cljsc
	tests/cljs/run
bench-cljs: build/cljsc
	tools/bench-cljs
bench-cljs-warm: build/cljsc-bench-jit
	tools/bench-cljs --warm

.PHONY: bench
bench: build/spool
	JOLT_ROOT="$(JOLT_ROOT)" tools/bench $(ARGS)

# The tests of Clojure itself, on Spool. See tests/conformance/run.
.PHONY: conformance
conformance: build/spool
	tests/conformance/run spool suite
	tests/conformance/run spool clojure
