project_name = sirocco

DUNE = opam exec -- dune
DUNE_FLAGS = --no-print-directory --root=.
opam_file = $(project_name).opam

.PHONY: help
help: ## Print this help message
	@echo "";
	@echo "List of available make commands";
	@echo "";
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "  \033[36m%-15s\033[0m %s\n", $$1, $$2}';
	@echo "";

.PHONY: init
init: setup-githooks create-switch install ## Create a local dev enviroment

.PHONY: init
setup-githooks: ## Setup githooks
	git config core.hooksPath .githooks

.PHONY: create-switch
create-switch: ## Create opam switch
	opam switch create . 5.2.0+ox --repos=ox=git+https://github.com/oxcaml/opam-repository.git,default --no-install -y

.PHONY: install
install: # Install dependencies
	opam install . --deps-only --with-test --with-doc --with-dev-setup -y

.PHONY: pin
pin: # pin dependencies
	echo "No pinned dependencies"

.PHONY: clean
clean: ## Clean artifacts
	$(DUNE) clean

.PHONY: format
format: ## Format the codebase with ocamlformat
	$(DUNE) build $(DUNE_FLAGS) @fmt --auto-promote

.PHONY: format-check
format-check: ## Checks if format is correct
	$(DUNE) build $(DUNE_FLAGS) @fmt

.PHONY: subst
subst: ## Run dune substitute
	$(DUNE) subst

.PHONY: build
build: ## Build the project, including non installable libraries and executables
	$(DUNE) build $(DUNE_FLAGS) @all

.PHONY: build-watch
build-watch: ## Build in watch mode
	$(DUNE) build $(DUNE_FLAGS) -w @all

.PHONY: dev
dev: build-watch

.PHONY: build-prod
build-prod: ## Build for production (--profile=prod)
	$(DUNE) build $(DUNE_FLAGS) --profile=prod @all

.PHONY: exec
exec: ## Run sirocco on a JS file (FILE=path/to/file.js)
	$(DUNE) exec $(DUNE_FLAGS) ./bin/sirocco.exe -- $(FILE)

.PHONY: run-watch
exec-watch: ## Run sirocco in watch mode
	$(DUNE) exec $(DUNE_FLAGS) ./bin/sirocco.exe --watch -- $(FILE)

.PHONY: test
test: ## Run the tests
	$(DUNE) build $(DUNE_FLAGS) @runtest

.PHONY: test-watch
test-watch: ## Run the tests in watch mode
	$(DUNE) build $(DUNE_FLAGS) @runtest -w

.PHONY: test-promote
test-promote: ## Runs the tests and updates snapshots
	$(DUNE) build $(DUNE_FLAGS) @runtest --auto-promote

.PHONY: bench
bench: ## Run the JSC backend benchmarks
	$(DUNE) exec $(DUNE_FLAGS) ./bench/bench.exe

.PHONY: bench-compare
bench-compare: build-prod ## Run the JSC benchmarks comparison (Sirocco vs Bun vs Node)
	./bench/compare.sh

.PHONY: bench-engine
bench-engine: ## Run engine bytecode benchmarks with statistical analysis
	$(DUNE) exec $(DUNE_FLAGS) ./bench/engine_bench.exe

.PHONY: bench-engine-json
bench-engine-json: ## Run engine benchmarks and output JSON
	$(DUNE) exec $(DUNE_FLAGS) ./bench/engine_bench.exe -- --json

.PHONY: bench-engine-save-baseline
bench-engine-save-baseline: ## Save a targeted engine baseline under the locked protocol
	bash "scripts/bench-engine-protocol.sh" save-baseline

.PHONY: bench-engine-compare
bench-engine-compare: ## Compare against the targeted baseline under the locked protocol
	bash "scripts/bench-engine-protocol.sh" compare-baseline

.PHONY: bench-engine-report
bench-engine-report: ## Run engine benchmarks with JSON + Markdown reports
	bash "scripts/bench-engine-protocol.sh" full-report

.PHONY: bench-engine-targeted
bench-engine-targeted: ## Run the locked targeted engine benchmark set
	bash "scripts/bench-engine-protocol.sh" targeted

.PHONY: bench-engine-targeted-report
bench-engine-targeted-report: ## Run targeted engine benchmarks with reports
	bash "scripts/bench-engine-protocol.sh" targeted-report

.PHONY: bench-engines-compare
bench-engines-compare: build-prod ## Compare engine vs JSC vs Bun vs Node on engine benchmarks
	bash "scripts/bench-engine-protocol.sh" compare-targeted
