org_files = \
	index.org \
	ldoc-design.org \
	ldoc-design-cinch.org \
	ldoc-syntax.org \
	ldoc-grammar.org \
	ldoc-code.org \
	ldoc-source.org \
	ldoc-parser.org \
	ldoc-format.org \
	ldoc-project.org \
	ldoc-model.org \
	ldoc-index.org \
	ldoc-links.org \
	ldoc-chunks.org \
	ldoc-expand.org \
	ldoc-store.org \
	ldoc-map.org \
	ldoc-numbers.org \
	ldoc-dump.org \
	ldoc-random.org

obj_files = $(org_files:%.org=%.lobj)

archive_file = hello-world.larc

all: tangle weave lint
.PHONY: all

$(obj_files) &: $(org_files)
	lilac compile $?
	touch $(obj_files)

$(archive_file): $(obj_files)
	lilac archive $^ --out-file $@

tangle: $(archive_file)
	lilac tangle $< --out-dir .
	touch tangle

weave: $(archive_file)
	lilac weave $< --out-dir site --write-css --write-js
	touch weave

lint: $(archive_file)
	lilac lint $<
	touch lint

clean:
	rm -rf \
		$(archive_file) \
		$(obj_files)
.PHONY: clean

CINCH ?= cinch

cinch_files = $(shell find src -name '*.cinch')

build: tangle
	$(MAKE) build/ldoc
.PHONY: build

build/ldoc: package.toml $(cinch_files)
	mkdir -p build
	CINCH_BASE_ARTIFACT=0 $(CINCH) build --opt-level 3 src/main.cinch -o $@

test: build
	CINCH=$(CINCH) bb tests/run.bb
.PHONY: test

bench: tangle
	mkdir -p build
	CINCH_BASE_ARTIFACT=0 $(CINCH) build --opt-level 3 bench/speed.cinch -o build/speed
	build/speed $(FILE)
.PHONY: bench

gitconfig:
	git config diff.orderfile .git-orderfile
.PHONY: gitconfig
