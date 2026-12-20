.PHONY: all seed clean
OPT ?= -O3 --single-module
all: build/clj
sources := $(shell find src -name '*.coil') Coil.toml
build/libclj.a: $(sources)
	@mkdir -p build
	coil build src/launcher.coil --release --lib $(OPT) -o $@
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

build/corpus: $(sources) tests/corpus.coil
	@mkdir -p build
	coil build tests/corpus.coil --release $(OPT) -licucore -lz -lffi -o $@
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
