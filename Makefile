.POSIX:
SHELL = /bin/sh
JANET = janet
JPM = jpm

TESTS = test/test-phase1.janet \
        test/test-phase2.janet \
        test/test-phase3.janet \
        test/test-bzip2.janet \
        test/test-phase4.janet \
        test/test-phase5.janet \
        test/test-phase6.janet \
        test/test-zip.janet \
        test/test-png.janet \
        test/test-dynamic-huffman.janet \
        test/test-adversarial.janet \
        test/test-security.janet

BENCH_SIZES = 1000 5000 10000 50000

# Default: run tests
all: test

# --- Dependencies ---

deps:
	@command -v $(JANET) >/dev/null 2>&1 || \
		{ echo "error: janet not found. Install from https://janet-lang.org"; exit 1; }
	@echo "janet $$($(JANET) -v) found at $$(command -v $(JANET))"

install-jpm: deps
	@command -v $(JPM) >/dev/null 2>&1 || \
		{ echo "installing jpm..."; \
		  $(JANET) -e '(bundle-install "https://github.com/janet-lang/jpm.git")'; }
	@echo "jpm ready"

# --- Build ---

build: deps
	@echo "marble is pure Janet — no compilation needed"
	@echo "verifying module loads..."
	@$(JANET) -e '(import ./marble) (print "  marble/init: ok")'
	@$(JANET) -e '(import ./marble/gzip) (print "  marble/gzip: ok")'
	@$(JANET) -e '(import ./marble/bzip2) (print "  marble/bzip2: ok")'
	@$(JANET) -e '(import ./marble/xz) (print "  marble/xz: ok")'
	@$(JANET) -e '(import ./marble/zstd) (print "  marble/zstd: ok")'
	@$(JANET) -e '(import ./marble/tar) (print "  marble/tar: ok")'

install: install-jpm
	$(JPM) install

# --- Test ---

test: deps
	@pass=0; fail=0; \
	for t in $(TESTS); do \
		printf "%-35s " "$$t"; \
		if output=$$($(JANET) "$$t" 2>&1); then \
			echo "$$output" | tail -1; \
			pass=$$((pass + 1)); \
		else \
			echo "FAIL"; \
			echo "$$output" | tail -3; \
			fail=$$((fail + 1)); \
		fi; \
	done; \
	echo ""; \
	echo "$$pass passed, $$fail failed"; \
	[ $$fail -eq 0 ]

# Run a single test: make test-one T=test/test-phase1.janet
test-one: deps
	$(JANET) $(T)

# --- Benchmark ---

bench: deps
	@$(JANET) bin/marble.janet benchmark -s 5000

bench-all: deps
	@for s in $(BENCH_SIZES); do \
		echo "========== $$s bytes =========="; \
		$(JANET) bin/marble.janet benchmark -s $$s; \
		echo ""; \
	done

bench-format: deps
	@$(JANET) bin/marble.janet benchmark -s 5000 -f $(F)

# Interop: verify marble output against system tools for all formats
bench-interop: deps
	@$(JANET) test/interop.janet

# --- Utilities ---

clean:
	rm -rf build/ *.jimage
	rm -f /tmp/marble_bench_data /tmp/marble_bench_data.*
	rm -f /tmp/marble_interop*

loc:
	@echo "--- Source ---"
	@wc -l marble/*.janet marble/checksum/*.janet | tail -1
	@echo "--- Tests ---"
	@wc -l test/*.janet | tail -1
	@echo "--- Total ---"
	@wc -l marble/*.janet marble/checksum/*.janet test/*.janet bin/marble.janet | tail -1

tree:
	@find marble bin test project.janet Makefile -name '*.janet' -o -name Makefile -o -name project.janet | sort | head -40

help:
	@echo "marble — pure Janet compression library"
	@echo ""
	@echo "targets:"
	@echo "  make              run all tests (default)"
	@echo "  make build        verify all modules load"
	@echo "  make test         run all 7 test suites"
	@echo "  make test-one T=  run a single test file"
	@echo "  make bench        benchmark all formats at 5KB"
	@echo "  make bench-all    benchmark at 1/5/10/50 KB"
	@echo "  make bench-format F=gzip  benchmark one format"
	@echo "  make bench-interop  test all formats against system tools"
	@echo "  make deps         check janet is installed"
	@echo "  make install-jpm  install jpm if missing"
	@echo "  make install      install marble via jpm"
	@echo "  make loc          count lines of code"
	@echo "  make tree         show project file tree"
	@echo "  make clean        remove build artifacts"

.PHONY: all deps install-jpm build install test test-one \
        bench bench-all bench-format bench-interop \
        clean loc tree help
