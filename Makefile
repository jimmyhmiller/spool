.PHONY: all seed clean
OPT ?= -O3 --single-module
all: build/clj
sources := $(shell find src -name '*.coil') Coil.toml
build/darwin-arm64.o: src/ffi/darwin-arm64.S
	@mkdir -p build
	/usr/bin/clang -c $< -o $@
build/libclj.a: $(sources) build/darwin-arm64.o
	@mkdir -p build
	coil build src/launcher.coil --release --lib $(OPT) -o $@
	/usr/bin/ar rcs $@ build/darwin-arm64.o
build/stage0: build/libclj.a bootstrap/host.ir bootstrap/character.bin tools/link-image
	tools/link-image $@ stage0
build/kernel.data: build/stage0 bootstrap/jolt.ir
	./build/stage0 --emit-kernel build/kernel
build/kernel.code: build/kernel.data
	@test -f $@ || ./build/stage0 --emit-kernel build/kernel
build/clj: build/kernel.code build/kernel.data build/libclj.a tools/link-image
	tools/link-image $@ cli
seed:
	@mkdir -p build
	tools/export-seed
clean:
	rm -rf build

build/corpus: $(sources) tests/corpus.coil build/darwin-arm64.o
	@mkdir -p build
	coil build tests/corpus.coil --release $(OPT) -licucore -lz --link-flag build/darwin-arm64.o -o $@
JOLT_ROOT ?= ../jolt
.PHONY: corpus
corpus: build/corpus
	JOLT_ROOT="$(JOLT_ROOT)" tools/corpus $(ARGS)

.PHONY: test-aot
test-aot: build/clj
	tests/aot/run

.PHONY: bench
bench: build/clj
	JOLT_ROOT="$(JOLT_ROOT)" tools/bench $(ARGS)
