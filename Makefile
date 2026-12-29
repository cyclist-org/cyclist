ROOT := $(shell pwd)
DEFS := $(ROOT)/examples/sl.defs

export ROOT DEFS

all:
	dune build

clean:
	dune clean

# Reformat all OCaml and dune sources in place.
fmt:
	-dune fmt

# Fail if anything is unformatted, without touching the tree (for CI).
fmt-check:
	dune build @fmt

# Build the API documentation into _build/default/_doc/_html.
doc:
	dune build @doc

# Install the repo's git hooks (once per clone).
hooks:
	git config core.hooksPath .githooks

# Compare the proofs of the benchmark cases in tests/proof-trace with their
# expected outputs; accept changes with `dune promote`. Limit to one family
# with e.g. `dune test tests/proof-trace/sl`.
check-trace:
	dune test tests/proof-trace

# Remake the choice of cases for check-trace. This runs every benchmark case,
# so it takes a while, and its result depends on the speed of the host.
proof-trace-select:
	python3 tests/proof-trace/choose-cases.py
	-dune test tests/proof-trace --auto-promote
	-dune fmt

.PHONY: all clean fmt fmt-check doc hooks check-trace proof-trace-select

%-tests:
	$(MAKE) -w -C benchmarks $*
