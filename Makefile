.PHONY: all seed clean
OPT ?= -O1
all: build/clj
sources := $(shell find src -name '*.coil') Coil.toml
build/clj: $(sources)
	@mkdir -p build
	coil build src/main.coil --release $(OPT) -licucore -o $@
seed:
	@mkdir -p build
	tools/export-seed
clean:
	rm -rf build

build/corpus: $(sources) tests/corpus.coil
	@mkdir -p build
	coil build tests/corpus.coil --release $(OPT) -licucore -o $@
JOLT_ROOT ?= ../jolt
.PHONY: corpus
corpus: build/corpus
	build/corpus $(JOLT_ROOT)/test/chez/corpus.edn $(ARGS)
