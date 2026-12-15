SHEN_JIT ?= shen-jit
EXE := $(if $(filter Windows_NT,$(OS)),.exe)
BIN := build/shen-compose$(EXE)

.PHONY: all test
all: $(BIN)

$(BIN): Makefile shen-compose.shenmod $(wildcard src/*.shen)
	mkdir -p build
	"$(SHEN_JIT)" build shen-compose.shenmod --closed -o "$@"

test: $(BIN)
	"$(SHEN_JIT)" script tests/test-composition.shen
	python3 tests/cli.py "$(BIN)"
