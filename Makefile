all: check tangle weave lint
.PHONY: all

TANGLER ?= build/tangler

build/tangler:
	$(MAKE) build/ldoc
	cp build/ldoc $@

tangler: test
	cp build/ldoc build/tangler
.PHONY: tangler

check: | $(TANGLER)
	$(TANGLER) check
.PHONY: check

documents = $(shell find * -name build -prune -o -type f -name '*.ldoc' -print)

tangle: $(documents) ldoc.toml | $(TANGLER)
	$(TANGLER) tangle
	touch tangle

weave: | $(TANGLER)
	$(TANGLER) weave
.PHONY: weave

lint: tangle
	git ls-files -- ':!*.ldoc' ':!experiments' ':!.gitmodules' ':!LICENSE' ':!cases' ':!bench/kinds' ':!rust/Cargo.lock' | $(TANGLER) lint
.PHONY: lint

clean:
	rm -rf build tangle
.PHONY: clean

CINCH ?= cinch

cinch_files = $(shell find src -name '*.cinch')

build: tangle
	$(MAKE) build/ldoc
.PHONY: build

build/ldoc: package.toml $(cinch_files)
	mkdir -p build
	CINCH_BASE_ARTIFACT=0 $(CINCH) build --opt-level 3 src/main.cinch -o $@

dev: tangle
	$(MAKE) build/dev/ldoc
.PHONY: dev

build/dev/ldoc: package.toml $(cinch_files)
	mkdir -p build/dev
	NIX_HARDENING_ENABLE= CINCH_BASE_ARTIFACT=0 $(CINCH) build --opt-level 0 \
	  --no-specialise-arguments --max-simplifier-iterations 1 src/main.cinch -o $@

tuned: tangle
	CINCH=$(CINCH) bb tools/tuned.bb build/tuned/ldoc
.PHONY: tuned

STATIC_GLIBC = $(shell nix build --inputs-from $(CINCH_FLAKE) nixpkgs\#glibc.static --no-link --print-out-paths)

release: test
	STATIC_GLIBC=$(STATIC_GLIBC) CINCH=$(CINCH) bb tools/release.bb
.PHONY: release

test: build
	CINCH=$(CINCH) bb tests/run.bb
.PHONY: test

bench: tangle
	mkdir -p build
	CINCH_BASE_ARTIFACT=0 $(CINCH) build --opt-level 3 bench/speed.cinch -o build/speed
	build/speed $(FILE)
.PHONY: bench

CARGO ?= cargo

rust: tangle
	$(CARGO) build --release --manifest-path rust/Cargo.toml --target-dir build/rust
.PHONY: rust

rust-test: rust
	LDOC=build/rust/release/ldoc bb tests/run.bb _test.bb
.PHONY: rust-test

benchmark: build rust
	bb bench/versions.bb
	bb bench/report.bb build/benchmark/results.json build/benchmark/report.html
.PHONY: benchmark

gitconfig:
	git config diff.orderfile .git-orderfile
.PHONY: gitconfig
