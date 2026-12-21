# Host tooling for the tr7-ada Ada compiler.
#
# The compiler/interpreter itself is pure Scheme and runs on TR7. GNAT is used
# only by the differential test suite.

TR7_DIR := third_party/tr7
BUILD   := build
TR7I    := $(BUILD)/tr7i

.PHONY: all host check-host test acats acats-guile guile-smoke clean distclean

all: host

host: $(TR7I)

$(TR7I): $(TR7_DIR)/tr7.c $(TR7_DIR)/tr7.h $(TR7_DIR)/Makefile
	@mkdir -p $(BUILD)
	$(MAKE) -C $(TR7_DIR) tr7i
	cp $(TR7_DIR)/tr7i $@

check-host: host
	$(TR7I) -c '(display "tr7 host OK") (newline)'

# The test runners read JOBS from the environment (also exported by make when
# set on the command line) and default to a capped nproc-based worker count.
test: host
	tools/run-tests.sh

guile-smoke:
	tools/run-guile-smoke.sh

acats: host
	tools/run-acats.sh

acats-guile:
	tools/run-acats.sh --guile

clean:
	rm -rf $(BUILD)
	@if [ -f $(TR7_DIR)/Makefile ]; then $(MAKE) -C $(TR7_DIR) clean; fi

distclean: clean
