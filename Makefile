.DELETE_ON_ERROR:

define INSTALL_HELP
To install Lilac, run either:
	- 'make install' (Cabal)
	- 'make install-release' (Nix)
depending on how you want to install it.
endef
export INSTALL_HELP

all: build test weave
	@echo "$$INSTALL_HELP" | sed 's/^\t/  /'
.PHONY: all

LILAC ?= lilac

org_files := $(shell find . -maxdepth 1 -type f -name "*.org" && find ./design ./living -type f -name "*.org")

obj_files = $(org_files:%.org=%.lobj)

$(obj_files) &: $(org_files)
	$(LILAC) compile $?
	touch $(obj_files) #

archive_file := lilac.larc
citation_files := bib.json csl-styles/ieee.csl #

obj_list := .objects

ifneq ($(file <$(obj_list)),$(sort $(obj_files))) #
.PHONY: $(obj_list)
endif
$(obj_list):
	@echo '$(sort $(obj_files))' > $@

$(archive_file): $(obj_files) $(obj_list)
	$(LILAC) archive $(obj_files) --out-file $@
	touch $@ #

CABAL_FLAGS ?=

test: tangle
	lilac-git-version
	cabal test $(CABAL_FLAGS) --test-show-details=direct --test-option=--format=progress
	touch test

BENCH_AGAINST ?=
BENCH_CABAL_FLAGS := --enable-optimization --builddir=dist-newstyle/bench

bench: tangle
	lilac-git-version
	cabal build exe:lilac $(BENCH_CABAL_FLAGS)
	./bench.sh $(BENCH_AGAINST) "$$(cabal list-bin exe:lilac $(BENCH_CABAL_FLAGS))"
.PHONY: bench

lint: $(archive_file) tangle weave #
	$(LILAC) lint $(archive_file)
	pre-commit run --all-files
	touch lint #

tangle: $(archive_file)
	$(LILAC) tangle $(archive_file) --out-dir .
	touch tangle

image_sources = $(wildcard image/*.pikchr)
image_svgs = $(image_sources:.pikchr=.svg)

%.svg: %.pikchr
	@echo "Compiling Pikchr diagram: $<"
	pikchr --svg-only $< > $@

#
vendored := \
	vendor/source-fonts \
	vendor/mathjax \
	vendor/mathjax-newcm-font

vendor/source-fonts:
	./vendor-source-fonts.sh

vendor/mathjax vendor/mathjax-newcm-font &:
	./vendor-mathjax.sh

PAGES_BRANCH := gh-pages
PAGES_DOMAIN := lilac.funloop.org
PAGES_REMOTE ?= $(shell git remote get-url $$(git config branch.main.remote) || git remote get-url origin)
PAGES_GIT_NAME  ?= $(or $(shell git config user.name),pages-publisher)
PAGES_GIT_EMAIL ?= $(or $(shell git config user.email),pages-publisher@localhost)

woven_pages = $(patsubst ./%.org,%.html,$(org_files))
stale_pages = $(filter-out $(woven_pages),$(patsubst site/%,%,$(shell find site -name '*.html' -not -path 'site/js/*' -not -path 'site/vendor/*' 2>/dev/null)))

publish: $(archive_file) weave $(vendored)
	@test -d site/.git || { echo >&2 "site/.git is missing; run: git -C site init -b $(PAGES_BRANCH)"; exit 1; } #
	@cmp -s site/js/lilac.js lilac.js.injectme || { echo >&2 "site/js/lilac.js is not the production build; run: make prod-cljs"; exit 1; } #
	rm -rf site/vendor
	cp -r vendor site
	touch site/.nojekyll
	echo $(PAGES_DOMAIN) > site/CNAME
	cd site && \
		git add -A && \
		git rm -r -q --cached --ignore-unmatch -- js/cljs-dev js/cljs-prod $(stale_pages) && \
		{ git diff --cached --quiet || \
			git -c user.name="$(PAGES_GIT_NAME)" -c user.email="$(PAGES_GIT_EMAIL)" \
			commit -q -m "update"; } && \
		git push -f "$(PAGES_REMOTE)" $(PAGES_BRANCH)
	touch publish

weave: $(image_svgs) $(archive_file) tangle $(citation_files) $(vendored)
	rm -rf site/image site/vendor
	$(LILAC) weave $(archive_file) --out-dir site --write-css #
	cp -r image vendor site
	touch weave

dev-cljs: tangle
	clojure -M -m figwheel.main --build lilac --repl
.PHONY: dev-cljs

prod-cljs: tangle
	clojure -M -m figwheel.main --build-once lilac-prod

	cp -f site/js/lilac.js lilac.js.injectme
.PHONY: prod-cljs

build: tangle lilac.cabal
	lilac-git-version
	cabal build
	touch build

install: tangle lilac.cabal
	lilac-git-version
	cabal install --overwrite-policy=always
	touch install

LILAC_GIT_REV = $(shell git rev-parse HEAD)$(shell git diff-index --quiet HEAD -- || echo -dirty)

build-release: tangle lilac.cabal
	nix-build ./nix/release.nix \
		--argstr rev $(LILAC_GIT_REV)
	touch build-release

install-release: tangle build-release
	nix-env -i ./result
	touch install-release

push-release: build-release
	cachix push funloop ./result

update-nix: tangle
	niv init
	niv update nixpkgs --branch nixos-26.11

clean:
	rm -rf \
		$(archive_file) \
		$(obj_files) \
		$(obj_list)
.PHONY: clean

gitconfig:
	git config diff.orderfile .git-orderfile
.PHONY: gitconfig
