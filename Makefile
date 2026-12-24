# Host tooling for the tr7-ada Ada compiler.
#
# The compiler/interpreter itself is pure Scheme and runs on TR7. GNAT is used
# only by the differential test suite.

TR7_DIR := third_party/tr7
TR7_BUILD_DIR := build/tr7-src
TR7_GUARD_PATCH := patches/tr7-continuation-guards.patch
BUILD   := build
TR7I    := $(BUILD)/tr7i

.PHONY: all host check-host test acats acats-guile acats-ada83 acats-ada83-guile guile-smoke clean distclean

all: host

host: $(TR7I)

$(TR7I): $(TR7_DIR)/tr7.c $(TR7_DIR)/tr7.h $(TR7_DIR)/Makefile $(TR7_GUARD_PATCH)
	@mkdir -p $(BUILD)
	rm -rf $(TR7_BUILD_DIR)
	cp -a $(TR7_DIR) $(TR7_BUILD_DIR)
	patch -d $(TR7_BUILD_DIR) -p1 < $(TR7_GUARD_PATCH)
	$(MAKE) -C $(TR7_BUILD_DIR) tr7i
	cp $(TR7_BUILD_DIR)/tr7i $@

check-host: host
	$(TR7I) -c '(display "tr7 host OK") (newline)'

# The test runners read these from the environment (also exported by make when
# set on the command line, e.g. `make test JOBS=4 TIMEOUT=60`):
#   JOBS=N             parallel workers (default: nproc capped at 8)
#   TIMEOUT=seconds    per-test limit (120 for test, 300 for ACATS, 10 for
#                      guile-smoke single tests; 0 disables)
#   PACKAGE_TIMEOUT=seconds  guile-smoke limit for package tests (default 20)
#   WARMUP_TIMEOUT=seconds   guile-smoke module cache warm-up limit (default 180)
#   CHECK_OUTPUT=0     guile-smoke: skip the default TR7 stdout comparison
test: host
	tools/run-tests.sh

guile-smoke:
	tools/run-guile-smoke.sh

acats: host
	tools/run-acats.sh

acats-guile:
	tools/run-acats.sh --guile

# Legacy Ada 83 ACATS subset (tests/acats/ada83.txt).
ADA83_TESTS := $(shell awk '!/^[[:space:]]*#/ && NF { print $$1 }' tests/acats/ada83.txt 2>/dev/null)

acats-ada83: host
	tools/run-acats.sh $(ADA83_TESTS)

acats-ada83-guile:
	tools/run-acats.sh --guile $(ADA83_TESTS)

clean:
	rm -rf $(BUILD)
	@if [ -f $(TR7_DIR)/Makefile ]; then $(MAKE) -C $(TR7_DIR) clean; fi

distclean: clean
