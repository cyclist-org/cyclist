TARGETS := $(patsubst %/,%,$(wildcard */))
# Normally exported by the top-level Makefile.
ROOT := $(or $(ROOT),$(realpath $(CURDIR)/..))
DEFS := $(or $(DEFS),$(ROOT)/examples/sl.defs)
export ROOT DEFS

.PHONY: $(TARGETS)

sl-%:
	$(MAKE) -w -C sl $*

$(TARGETS): %:
	$(MAKE) -w -C $@ all
