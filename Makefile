SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
JSON_DIR ?= ../chez-json
HTML5LIB ?= ../html5lib-tests
WPT ?= ../wpt
CORPUS ?=
OBJ := build/obj
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test bench conformance entities clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss

# One process per test file. A file fails when it exits non-zero or writes
# to standard error.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

conformance: build
	$(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS):$(JSON_DIR)/src::$(OBJ)/json' \
	  --compile-imported-libraries --optimize-level 2 \
	  --program tests/conformance.sps $(HTML5LIB) $(WPT)

# Level 3 removes Chez's safety checks, so its figures show what they cost.
bench:
	$(CAP) $(SCHEME) -q --script bench/bench.ss $(SCHEME) $(CORPUS)

entities:
	$(CAP) $(SCHEME) -q --libdirs '$(JSON_DIR)/src::$(OBJ)/json' --compile-imported-libraries \
	  --script gen-entities.ss $(ENTITIES) \
	  $$(shasum -a 256 $(ENTITIES) | cut -d' ' -f1) src/html/entities.sls

clean:
	rm -rf build
