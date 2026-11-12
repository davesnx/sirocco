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
	$(DUNE) clean --root .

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
bench: ## Run the tests
	$(DUNE) exec $(DUNE_FLAGS) ./bench/bench.exe

.PHONY: bench-compare
bench-compare: build-prod ## Run the benchmarks comparison
	./bench/compare.sh
