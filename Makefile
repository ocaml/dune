.DEFAULT_GOAL := help

PREFIX_ARG := $(if $(PREFIX),--prefix $(PREFIX),)
LIBDIR_ARG := $(if $(LIBDIR),--libdir $(LIBDIR),)
DESTDIR_ARG := $(if $(DESTDIR),--destdir $(DESTDIR),)
INSTALL_ARGS := $(PREFIX_ARG) $(LIBDIR_ARG) $(DESTDIR_ARG)
BIN := ./_boot/dune.exe

# Dependencies recommended for developing dune locally,
# but not wanted in CI
DEV_DEPS := \
core_bench \
patdiff

TEST_OCAMLVERSION := 5.5.2
# When updating this version, don't forget to also bump the number in the docs.

-include Makefile.dev

.PHONY: help
help:
	@cat doc/make-help.txt

.PHONY: bootstrap
bootstrap:
	rm -rf _boot
	$(MAKE) -B $(BIN)

.PHONY: test-bootstrap
test-bootstrap:
	rm -rf _test_boot
	@ocaml boot/bootstrap.ml --boot-dir _test_boot

.PHONY: test-bootstrap-script
test-bootstrap-script:
	@ocamlc -i boot/bootstrap.ml

.PHONY: release
release: $(BIN)
	@$(BIN) build dune.install -p dune --profile dune-bootstrap

$(BIN):
	@ocaml boot/bootstrap.ml

dev: $(BIN)
	$(BIN) build @install

watch: $(BIN)
	$(BIN) build @install --watch

all: $(BIN)
	$(BIN) build

.PHONY: install
install:
	$(BIN) install $(INSTALL_ARGS) dune

.PHONY: uninstall
uninstall:
	$(BIN) uninstall $(INSTALL_ARGS) dune

.PHONY: reinstall
reinstall: uninstall install

.PHONY: install-ocamlformat
install-ocamlformat:
	opam install -y ocamlformat.$$(awk -F = '$$1 == "version" {print $$2}' .ocamlformat)

.PHONY: dev-deps
dev-deps:
	opam install -y . --deps-only --with-dev-setup

.PHONY: dev-switch
dev-switch:
	opam update
# Ensuring that either a dev switch already exists or a new one is created
	if test -d _opam ; then \
		opam install -y --update-invariant ocaml.$(TEST_OCAMLVERSION); \
	else \
		opam switch create -y . $(TEST_OCAMLVERSION) --no-install ; \
	fi
	opam pin add -y . -n --with-version=dev
	opam install -y . --deps-only --with-test --with-dev-setup
	$(MAKE) install-ocamlformat
	opam install -y $(DEV_DEPS)

.PHONY: index
index: $(BIN)
	$(BIN) build @ocaml-index

.PHONY: test
test: $(BIN)
	$(BIN) runtest

.PHONY: test-dune-monitor
test-dune-monitor: $(BIN)
	$(BIN) build @runtest-dune-monitor

test-core: $(BIN)
	$(BIN) build @runtest-core

test-windows: $(BIN)
	$(BIN) build @runtest-windows

test-js: $(BIN)
	$(BIN) build @runtest-js

test-wasm: $(BIN)
	DUNE_WASM_TEST=enable $(BIN) build @runtest-wasm

.PHONY: test-rocq
test-rocq: $(BIN)
	DUNE_ROCQ_TEST=enable $(BIN) build @runtest-rocq

.PHONY: test-rocq-native
test-rocq-native: $(BIN)
	DUNE_ROCQ_TEST=enable DUNE_ROCQ_NATIVE_TEST=enable $(BIN) build @runtest-rocq-native

test-melange: $(BIN)
	$(BIN) build @runtest-melange

test-odoc: $(BIN)
	$(BIN) build @runtest-odoc

test-menhir: $(BIN)
	$(BIN) build @runtest-menhir

test-ctypes: $(BIN)
	$(BIN) build @runtest-ctypes

test-utop: $(BIN)
	$(BIN) build @runtest-utop

test-mdx: $(BIN)
	$(BIN) build @runtest-mdx

test-cinaps: $(BIN)
	$(BIN) build @runtest-cinaps

test-opam: $(BIN)
	$(BIN) build @runtest-opam

test-all: $(BIN)
	DUNE_ROCQ_TEST=enable $(BIN) build @runtest @runtest-js @runtest-rocq @runtest-melange

test-ox: $(BIN)
	$(BIN) build @runtest-oxcaml

.PHONY: check
check: $(BIN)
	@$(BIN) build @check

.PHONY: start
start: $(BIN)
	@[ -e start/dune ] || $(BIN) init start-file
	@$(BIN) build @start/build -w

.PHONY: fmt
fmt: $(BIN)
	@$(BIN) fmt

.PHONY: fmt-preview
fmt-preview: $(BIN)
	@$(BIN) fmt --preview

.PHONY: promote
promote: $(BIN)
	@$(BIN) promote

.PHONY: clean
clean:
	rm -rf _boot _build

distclean: clean
	rm -f src/dune_rules/setup.ml

.PHONY: doc
doc:
	python3 -m unittest discover -s doc/exts -p 'test_*.py'
	sphinx-build -W doc doc/_build

# livedoc-deps: you may need to [pip3 install sphinx-autobuild] and [pip3 install -r doc/requirements.txt]
livedoc:
	cd doc && sphinx-autobuild . _build --port 8888 -q --re-ignore '\.#.*'

# If the first argument is "run"...
ifeq (dune,$(firstword $(MAKECMDGOALS)))
  # use the rest as arguments for "run"
  RUN_ARGS := $(wordlist 2,$(words $(MAKECMDGOALS)),$(MAKECMDGOALS))
  # ...and turn them into do-nothing targets
  $(eval $(RUN_ARGS):;@:)
endif

.PHONY: bench
bench: $(BIN)
	@$(BIN) exec -- ./bench/bench.exe $(BIN)

.PHONY: dune
dune: $(BIN)
	$(BIN) $(RUN_ARGS)

# Use this target to make sure that we always run the in source dune when making
# the release
.PHONY: opam-release
opam-release: dev
	$(BIN) exec -- $(MAKE) dune-release

# Resume an interrupted publication from a single step, e.g. with
# 'make opam-release-opam-submit', still under the in source dune.
opam-release-%: dev
	$(BIN) exec -- $(MAKE) dune-release-$*

# Set DUNE_RELEASE_YES_FLAG=true to force dune-release to run with the --yes flag
# Avoiding the need for interaction
DUNE_RELEASE_YES_FLAG := $(if $(filter true,$(DUNE_RELEASE_YES)),--yes)

# An alpha is submitted to opam as a draft pull request, so that it cannot be
# merged while its reverse dependency CI is still being triaged. Removes
# a manual step after every alpha.
DUNE_RELEASE_DRAFT_FLAG := $(if $(filter prerelease,$(RELEASE_KIND)),--draft)

# Publishing is a sequence of steps that is not transactional: a failure part
# way through leaves the earlier steps done. Each step is therefore also a
# target of its own, so that an interrupted release can be resumed from the
# step that failed rather than requiring a restart of entire process.
.PHONY: dune-release
dune-release:
	$(MAKE) dune-release-tag
	$(MAKE) dune-release-distrib
	$(MAKE) dune-release-publish
	$(MAKE) dune-release-opam-pkg
	$(MAKE) dune-release-opam-submit

.PHONY: dune-release-tag
dune-release-tag:
	dune-release tag $(DUNE_RELEASE_YES_FLAG)

.PHONY: dune-release-distrib
dune-release-distrib:
	dune-release distrib --skip-build --skip-lint --skip-tests

.PHONY: dune-release-publish
dune-release-publish:
# See https://github.com/ocamllabs/dune-release/issues/206
	DUNE_RELEASE_DELEGATE=github-dune-release-delegate dune-release publish --verbose $(if $(filter prerelease,$(RELEASE_KIND)),--prerelease) $(DUNE_RELEASE_YES_FLAG)

.PHONY: dune-release-opam-pkg
dune-release-opam-pkg:
	dune-release opam pkg $(DUNE_RELEASE_YES_FLAG)
	$(MAKE) dune-release-opam-pkg-monitor

# dune-monitor is released from the same tag and archive as Dune, but has its
# own version. It uses unstable parts of Dune's libraries, so restrict it to the
# series being released. dune-release escapes '~' as '_' in tags, but not in
# file names.
DUNE_MONITOR_OPAM := opam/dune-monitor.opam

.PHONY: dune-release-opam-pkg-monitor
dune-release-opam-pkg-monitor:
	set -e; \
	tag=$$(git describe --exact-match); \
	tag=$$(echo "$$tag" | tr _ '~'); \
	version=$$(sed -n 's/^version: "\(.*\)"$$/\1/p' $(DUNE_MONITOR_OPAM)); \
	rm -rf "_build/dune-monitor.$$tag"; \
	dune-release opam pkg -p dune-monitor \
	  --pkg-version "$$version" --tag "$$tag" $(DUNE_RELEASE_YES_FLAG); \
	major=$${tag%%.*}; minor=$${tag#*.}; minor=$${minor%%.*}; \
	bound="$$major.$$((minor + 1))~"; \
	opam=_build/dune-monitor.$$version/opam; \
	sed "s/\"dune-rpc-lwt\" {\(.*\)}/\"dune-rpc-lwt\" {\1 \& < \"$$bound\"}/" \
	  "$$opam" > "$$opam.tmp"; \
	mv "$$opam.tmp" "$$opam"; \
	grep -q "\"dune-rpc-lwt\" {.* < \"$$bound\"}" "$$opam"

.PHONY: dune-release-opam-submit
dune-release-opam-submit:
# dune-release submits every package in opam/ with the version of Dune. Listing
# the others with -p instead would make the pull request title too long, so hide
# dune-monitor.
	set -e; \
	trap 'exit 1' INT TERM; \
	trap 'mv _build/dune-monitor.opam $(DUNE_MONITOR_OPAM)' EXIT; \
	mv $(DUNE_MONITOR_OPAM) _build/dune-monitor.opam; \
	dune-release opam submit $(DUNE_RELEASE_DRAFT_FLAG) $(DUNE_RELEASE_YES_FLAG)

.PHONY: docker-build-image
docker-build-image:
	docker build -f docker/dev.Dockerfile -t dune .

.PHONY: docker-compose
docker-compose:
	docker compose -f docker/dev.yml run dune bash
