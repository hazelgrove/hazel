HTML_DIR="$(shell pwd)/_build/default/src/web/www"
SERVER="http://localhost:8000/"

.PHONY: all deps change-deps setup-instructor setup-student dev dev-helper dev-student fmt rei watch watch-release release release-student echo-html-dir serve serve2 hot repl test test-quick test-perf watch-test coverage generate-coverage-html coverage-web coverage-web-report coverage-web-diff ci ci-quick ci-test-quick ci-test-perf ci-coverage ci-check ci-extended lint-css update-css-defaults dead-code dead-code-json dead-code-summary clean install-hooks deps-wasm

all: dev

install-hooks:
	@if [ "$$(git config --get core.hooksPath)" != "scripts/git-hooks" ]; then \
		git config core.hooksPath scripts/git-hooks; \
		echo "Installed git hooks (core.hooksPath -> scripts/git-hooks)."; \
	fi

# The OCaml dependencies come from opam.ocaml.org plus two repositories that
# scripts/opam-repos.sh selects for the current switch: Jane Street's (for the
# v0.18 preview packages) and opam-overlay/ in this repository. LC_ALL=C:
# incremental's build runs sed over non-UTF-8 sources, which macOS sed rejects
# in a UTF-8 locale.
deps: install-hooks
	scripts/opam-repos.sh
	opam update
	LC_ALL=C opam install ./hazel.opam.locked --deps-only --with-test --with-doc
	npm install

# Optional: wasm_of_ocaml, for `dune build @src/web/www/wasm-worker` (the
# evaluator worker as Wasm, which the page uses with `?wasm` in its URL) and
# bench/speed. binaryen-bin builds Binaryen into the switch and needs cmake and
# ninja on PATH; --assume-depexts stops opam asking for a system binaryen.
# binaryen-bin goes first: conf-binaryen looks for wasm-opt, and fails if both
# are built in the same opam run. If binaryen-bin fails to build, see INSTALL.md
# for using a prebuilt Binaryen instead.
deps-wasm:
	opam install --assume-depexts binaryen-bin
	opam install --assume-depexts wasm_of_ocaml-compiler

# Also repins .github/opam-repositories.yml when the lock file differs from HEAD,
# so CI can solve what was locked here. Set SKIP_OPAM_REPO_BUMP to keep the pins.
change-deps:
	scripts/opam-repos.sh
	opam update
	opam install dune  # a new switch has only the compiler; no-op otherwise
	dune build hazel.opam
	LC_ALL=C opam install ./hazel.opam --deps-only --with-test --with-doc
	opam lock .
	sed -i'.old' '/host-/d' hazel.opam.locked  # remove host- lines which are arch-specific. Not using -i '' because of portability issues https://stackoverflow.com/questions/4247068/sed-command-with-i-option-failing-on-mac-but-works-on-linux
	@if [ -z "$$SKIP_OPAM_REPO_BUMP" ] && ! git diff --quiet HEAD -- hazel.opam.locked; then \
		scripts/bump-opam-repositories.sh; \
	fi

setup-instructor:
	cp src/web/exercises/settings/ExerciseSettings_instructor.re src/web/exercises/settings/ExerciseSettings.re
	cp src/web/exercises/settings/TutorialSettings_instructor.re src/web/exercises/settings/TutorialSettings.re

setup-student:
	cp src/web/exercises/settings/ExerciseSettings_student.re src/web/exercises/settings/ExerciseSettings.re
	cp src/web/exercises/settings/TutorialSettings_student.re src/web/exercises/settings/TutorialSettings.re

dev-helper:
	dune fmt --auto-promote || true
	dune build @ocaml-index @src/fmt --auto-promote src --profile dev

dev: setup-instructor dev-helper

dev-student: setup-student dev-helper

fmt:
	dune fmt --auto-promote

# Generate a starter interface for a module, from the signature the compiler
# already inferred: make rei FILE=src/util/Tree.re
# A .rei is what makes warning 32 (unused value) work for that module -- see
# scripts/gen_rei.sh for what to trim by hand afterwards.
rei:
	@test -n "$(FILE)" || (echo "usage: make rei FILE=src/util/Tree.re" && exit 1)
	@scripts/gen_rei.sh $(FILE)

watch: setup-instructor
	dune build @ocaml-index @src/fmt --auto-promote src --profile dev --watch

watch-release: setup-instructor
	dune build @src/fmt --auto-promote src --profile release --watch

release: setup-instructor
	dune build @src/fmt --auto-promote src --profile release

release-student: setup-student
	dune build @src/fmt --auto-promote src --profile dev # Uses dev profile for performance reasons. It may be worth it to retest since the ocaml upgrade

echo-html-dir:
	@echo $(HTML_DIR)

serve:
	cd $(HTML_DIR); python3 -m http.server 8000 --bind 0.0.0.0

hot:
	npx vite

serve2:
	cd $(HTML_DIR); python3 -m http.server 8001 --bind 0.0.0.0

repl:
	dune utop src/haz3lcore

test:
	dune fmt --auto-promote || true
	dune build @ocaml-index @src/fmt @test/fmt @runtest --auto-promote --profile dev

test-quick:
	dune build @ocaml-index @src/fmt @test/fmt @test-quick --auto-promote --profile dev

# The performance tests that count work, and so block merges: the evaluator's
# budgets and the scaling check (docs/performance.md). No other test target runs
# them.
test-perf:
	dune build @test-perf --profile dev

watch-test:
	dune build @ocaml-index @fmt @runtest @default --profile dev --auto-promote --watch

coverage:
	dune build @src/fmt @test/fmt --auto-promote src test --profile dev
	$(RERUN) dune runtest --instrument-with bisect_ppx
	bisect-ppx-report summary

# Report definitions that nothing references, using the .ocaml-index files dune
# already builds. See scripts/find_dead_code.py for the predicate and its limits.
# Analyses whichever ExerciseSettings/TutorialSettings variant is currently in
# place; deliberately does not run setup-instructor, which would flip a student
# checkout. Do not point this at a bisect_ppx-instrumented build.
lint-css:
	python3 scripts/lint_css_roles.py

# Rewrites style/theme-generated.css from the Colors slide's light scheme, so a
# default is byte-identical to the value the theme will set. Read the diff: an
# unexplained line in it is the bug.
update-css-defaults:
	UPDATE_CSS_DEFAULTS=1 ./run_tests test 'ColorConfiguration' -q

dead-code:
	dune build @ocaml-index --profile dev
	python3 scripts/find_dead_code.py --no-build

dead-code-json:
	dune build @ocaml-index --profile dev
	python3 scripts/find_dead_code.py --no-build --format=json

dead-code-summary:
	dune build @ocaml-index --profile dev
	python3 scripts/find_dead_code.py --no-build --format=markdown

# Put before a dune command, makes the tests run although dune has their result
# (test/dune).
RERUN = HAZEL_TEST_RERUN="$$(date +%s)-$$$$"

# The CI entry points. Unlike `test` / `test-quick`, none of these
# --auto-promote: a violation in CI should be reported, not rewritten into a
# checkout that is thrown away.

# No `dune build --profile dev` first: dev is the lax profile (`-warn-error -A`,
# see the (env) stanzas in src/*/dune), so it caught nothing the release build
# misses, and runtest builds its own dependencies.
ci:
	$(RERUN) dune build @runtest @test-perf

# All of Fast checks. In one dune run, so that a failure of either half does not
# hide the other. As in the first half below, the quick tests may be answered from
# dune's cache, and --force reruns test-perf.
ci-quick:
	dune build @test-quick @test-perf --profile dev --force

# The two halves, which Fast checks runs as a step each. test-quick is alcotest's
# -q filter, which skips the Slow-tagged QCheck tests that dominate the suite's
# runtime. A result that dune has is as good: put HAZEL_TEST_RERUN=<new value>
# before make to run them anyway.
ci-test-quick:
	dune build @test-quick --profile dev

ci-test-perf:
	dune build @test-perf --profile dev

# CI's Coverage job: the quick tests again, instrumented. They run even if dune
# has their result, as a kept result leaves no counts.
ci-coverage:
	$(RERUN) dune build @test-quick --profile dev --instrument-with bisect_ppx

# The strict-warning gate (issue #2456): release promotes warnings to errors,
# and @check reaches test/ -- which no release build covers -- by type-checking
# without linking, so it costs no second js_of_ocaml build of the test bundle.
# First, that every stanza uses ppx_fuse_fun: a missing one builds and passes
# the tests but breaks deep self tail calls under js_of_ocaml.
ci-check:
	scripts/check_ppx_fuse_fun.sh
	dune build @check --profile release

# The nightly extended run (.github/workflows/extended-tests.yml). QCHECK_LONG
# puts qcheck-core in long mode, where it multiplies every ~count, max_gen and
# max_fail by QCHECK_LONG_FACTOR -- which the caller sets, so with it unset this
# is just `ci` without the performance tests. No bisect_ppx: coverage is the
# per-push `ci-coverage` run's job, and instrumenting only makes a multi-hour
# run slower. It runs even if dune has a result for this seed and factor.
ci-extended:
	QCHECK_LONG=1 $(RERUN) dune runtest

generate-coverage-html:
	bisect-ppx-report html

# Browser-session coverage (docs/browser-coverage.md): an instrumented dev build
# with a download-coverage button on the sidebar rail; serve it with `make serve`.
coverage-web: setup-instructor
	HAZEL_WEB_COVERAGE=1 dune build @src/fmt --auto-promote src --profile dev --instrument-with bisect_ppx

# COVERAGE_DIR is the folder the session's .coverage files were saved to.
coverage-web-report:
	$(if $(COVERAGE_DIR),,$(error set COVERAGE_DIR to the folder of downloaded .coverage files))
	bisect-ppx-report html --coverage-path $(COVERAGE_DIR) -o _coverage-web
	bisect-ppx-report summary --coverage-path $(COVERAGE_DIR)

# Of the lines this branch changed under src/ (vs BASE), which did the session
# never run? For reviewing behavioral PRs; see docs/browser-coverage.md.
BASE ?= origin/dev
coverage-web-diff:
	$(if $(COVERAGE_DIR),,$(error set COVERAGE_DIR to the folder of downloaded .coverage files))
	mkdir -p _coverage-web
	bisect-ppx-report cobertura --coverage-path $(COVERAGE_DIR) _coverage-web/cobertura.xml
	python3 scripts/coverage_diff.py _coverage-web/cobertura.xml $(BASE)

clean:
	dune clean
