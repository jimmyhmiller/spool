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
