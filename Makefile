# Host tooling for the tr7-ada compiler.
#
# The compiler itself is written in R7RS Scheme and runs on TR7.
# This Makefile builds the TR7 host interpreter and provides smoke tests.

TR7_DIR := third_party/tr7
BUILD   := build
TR7I    := $(BUILD)/tr7i

.PHONY: all host check-host clean distclean

all: host

host: $(TR7I)

$(TR7I): $(TR7_DIR)/tr7.c $(TR7_DIR)/tr7.h
	@mkdir -p $(BUILD)
	$(MAKE) -C $(TR7_DIR) tr7i
	cp $(TR7_DIR)/tr7i $@

check-host: host
	$(TR7I) -c '(display "tr7 host OK") (newline)'

clean:
	rm -rf $(BUILD)
	@if [ -f $(TR7_DIR)/Makefile ]; then $(MAKE) -C $(TR7_DIR) clean; fi

distclean: clean
