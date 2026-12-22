# Midgard monorepo developer front door.
# Run `make help` for all everyday build, test, lint, and devnet commands.

SHELL := /usr/bin/env bash
.DEFAULT_GOAL := help

PNPM := node scripts/pnpm.mjs
PROFILE ?= preprod-testing
PKG ?=
FILE ?=
SEL ?=
BASE ?=
RUN_DIR ?=
FAMILIES ?=
FURTHER_NODES ?=
NODE ?=

.PHONY: help doctor setup hooks shell pg-start pg-stop pg-status \
        build build-ts build-contracts build-native clean clean-all \
        test test-unit test-pkg test-emulator test-aiken test-tx-prep test-devnet \
        lint lint-fix fmt fmt-check typecheck check check-diff check-module-size \
        devnet-run-dir devnet-up devnet-down devnet-status devnet-join-node \
        devnet-journey devnet-fault-journey \
        spec spec-clean validation-one-step-cross-language refresh-graphify-graph

help:
	@echo "Midgard Developer Commands (make <target> [VAR=value])"
	@echo ""
	@echo "Setup & Environment:"
	@echo "  make doctor          Check toolchain, git hooks, and local prerequisites"
	@echo "  make setup           Install demo deps, build blueprint and prerequisites"
	@echo "  make hooks           Install versioned .githooks into this repository"
	@echo "  make shell           Enter the pinned Nix development shell (demo/flake.nix)"
	@echo "  make pg-start        Start (or reuse) local test Postgres on 127.0.0.1:5433"
	@echo "  make pg-stop         Stop local test Postgres started by start-test-postgres.sh"
	@echo "  make pg-status       Check status of local test Postgres"
	@echo ""
	@echo "Build:"
	@echo "  make build           Build everything: contracts (PROFILE=$(PROFILE)), native binaries, and TS packages"
	@echo "  make build-ts        Check deployment profiles and build all TS packages only"
	@echo "  make build-contracts Build onchain/aiken/plutus.json (PROFILE=$(PROFILE))"
	@echo "  make build-native    Build Rust MPF owner & Go L1 transport native binaries"
	@echo "  make clean           Clean all package build outputs (keeps node_modules)"
	@echo "  make clean-all       Clean build outputs and demo/node_modules"
	@echo ""
	@echo "Test:"
	@echo "  make test            Run every workspace package's tests, one package at a time"
	@echo "  make test-unit       Run fast non-DB unit test packages (core, sdk, validation, mg-node, user-cli)"
	@echo "  make test-pkg PKG=<dir-or-name> [FILE=<path>]  Run one package's tests (auto-starts test Postgres)"
	@echo "  make test-emulator   Run emulator transaction-preparation tests"
	@echo "  make test-aiken [SEL=<match>]  Run Aiken on-chain tests via pinned scripts/aiken"
	@echo "  make test-tx-prep    Run local transaction-preparation acceptance suites (sdk, node, emulator)"
	@echo "  make test-devnet     Run isolated-chain devnet asset and lifecycle self-tests"
	@echo ""
	@echo "Lint, Format & Preflight:"
	@echo "  make lint            Run workspace ESLint (--max-warnings=0)"
	@echo "  make lint-fix        Run workspace ESLint with --fix"
	@echo "  make fmt             Format TypeScript/Markdown (Prettier) and Aiken (aiken fmt)"
	@echo "  make fmt-check       Verify Prettier and Aiken formatting without modifying files"
	@echo "  make typecheck       Typecheck all TypeScript workspace packages"
	@echo "  make check-module-size Verify demo/module-size-exceptions.json line ceilings"
	@echo "  make check           Run full local preflight suite (scripts/preflight.mjs --full-local)"
	@echo "  make check-diff [BASE=<ref>]  Run diff-selected preflight checks"
	@echo ""
	@echo "Local Devnet Stack:"
	@echo "  make devnet-up RUN_DIR=<path> [FURTHER_NODES=<n>]  Start local isolated Cardano + Midgard devnet stack"
	@echo "  make devnet-status RUN_DIR=<path>    Show status of local devnet stack"
	@echo "  make devnet-join-node RUN_DIR=<path> NODE=<k>  Start a further operator's node and register its operator"
	@echo "  make devnet-journey RUN_DIR=<path>   Run deposits, L2 transfers and withdrawals to payout"
	@echo "  make devnet-fault-journey RUN_DIR=<path> [FAMILIES=<list>]  Commit a fault and check the watcher removes it (needs FURTHER_NODES=1 and node 2 joined)"
	@echo "  make devnet-down RUN_DIR=<path>      Stop local devnet stack"
	@echo ""
	@echo "Specification & Cross-Language Verification:"
	@echo "  make spec                              Build technical-spec/midgard.pdf via Nix"
	@echo "  make spec-clean                        Clean latexmk outputs in technical-spec"
	@echo "  make validation-one-step-cross-language Verify TS-generated one-step evidence on Aiken"
	@echo "  make refresh-graphify-graph            Refresh external Graphify graph"

# --- Setup & Environment -----------------------------------------------------

doctor:
	node scripts/doctor.mjs

setup:
	node scripts/contrib.mjs worktree setup

hooks:
	bash .githooks/install

shell:
	cd demo && nix develop

pg-start:
	bash scripts/start-test-postgres.sh start

pg-stop:
	bash scripts/start-test-postgres.sh stop

pg-status:
	bash scripts/start-test-postgres.sh status

# --- Build -------------------------------------------------------------------

build: build-contracts build-native build-ts

build-ts:
	$(PNPM) --dir demo run build

build-contracts:
	node demo/scripts/deployment-profiles.mjs build $(PROFILE)

build-native:
	$(PNPM) --dir demo --filter @al-ft/midgard-mpf-native run native:build
	$(PNPM) --dir demo --filter @al-ft/l1-node-transport run native:build

clean:
	$(PNPM) --dir demo run clean

clean-all:
	$(PNPM) --dir demo run clean:all

# --- Test --------------------------------------------------------------------

test:
	$(PNPM) --dir demo run test

test-unit:
	$(PNPM) --dir demo --filter @al-ft/midgard-core run test
	$(PNPM) --dir demo --filter @al-ft/midgard-da run test
	$(PNPM) --dir demo --filter @al-ft/midgard-validation run test
	$(PNPM) --dir demo --filter @al-ft/lucid-midgard run test
	$(PNPM) --dir demo --filter @al-ft/midgard-sdk run test
	$(PNPM) --dir demo --filter @al-ft/mg-node run test
	$(PNPM) --dir demo --filter @al-ft/midgard-user-cli run test
	$(PNPM) --dir demo --filter @al-ft/midgard-app run test

test-pkg:
	@if [ -z "$(PKG)" ]; then \
		echo "Usage: make test-pkg PKG=<package-dir-or-name> [FILE=<test-file>]" >&2; \
		exit 2; \
	fi
	@if [ -d "demo/$(PKG)" ]; then \
		if [ -n "$(FILE)" ]; then \
			$(PNPM) --dir "demo/$(PKG)" run test -- "$(FILE)"; \
		else \
			$(PNPM) --dir "demo/$(PKG)" run test; \
		fi; \
	else \
		if [ -n "$(FILE)" ]; then \
			$(PNPM) --dir demo --filter "$(PKG)" run test -- "$(FILE)"; \
		else \
			$(PNPM) --dir demo --filter "$(PKG)" run test; \
		fi; \
	fi

test-emulator:
	$(PNPM) --dir demo run test:tx-prep:emulator

test-aiken:
	@if [ -n "$(SEL)" ]; then \
		cd onchain/aiken && node scripts/guard-focused-selector.mjs "$(SEL)"; \
	else \
		cd onchain/aiken && ../../scripts/aiken check; \
	fi

test-tx-prep:
	$(PNPM) --dir demo run test:tx-prep:local

test-devnet:
	node --test demo/midgard-node-tools/devnet/isolated-chain/tests/assets.test.mjs demo/midgard-node-tools/devnet/isolated-chain/tests/lifecycle-scripts.test.mjs

# --- Lint, Format & Preflight ------------------------------------------------

lint:
	$(PNPM) --dir demo run lint

lint-fix:
	$(PNPM) --dir demo run lint:fix

fmt:
	$(PNPM) --dir demo run format
	node scripts/preflight/aiken-fmt-check.mjs --write --all

fmt-check:
	$(PNPM) --dir demo run format-check
	node scripts/preflight/aiken-fmt-check.mjs --all

typecheck:
	$(PNPM) --dir demo run typecheck

check-module-size:
	node demo/scripts/check-module-size-exceptions.mjs

check:
	node scripts/preflight.mjs --full-local $(if $(BASE),--base "$(BASE)",)

check-diff:
	node scripts/preflight.mjs $(if $(BASE),--base "$(BASE)",)

# --- Local Devnet Stack ------------------------------------------------------

DEVNET_STACK := node demo/midgard-node-tools/dist/devnet-stack.js

devnet-run-dir:
	@test -n "$(RUN_DIR)" || { echo "RUN_DIR=<absolute run directory> is required" >&2; exit 2; }

devnet-up: devnet-run-dir
	$(PNPM) --dir demo --filter midgard-node-tools run build
	$(DEVNET_STACK) up --run-dir "$(RUN_DIR)" $(if $(FURTHER_NODES),--further-nodes $(FURTHER_NODES),)

devnet-status: devnet-run-dir
	$(DEVNET_STACK) status --run-dir "$(RUN_DIR)"

devnet-down: devnet-run-dir
	$(DEVNET_STACK) down --run-dir "$(RUN_DIR)"

devnet-join-node: devnet-run-dir
	@test -n "$(NODE)" || { echo "NODE=<node number> is required" >&2; exit 2; }
	$(DEVNET_STACK) join-node --run-dir "$(RUN_DIR)" --node $(NODE)

devnet-journey: devnet-run-dir
	$(DEVNET_STACK) journey --run-dir "$(RUN_DIR)"

devnet-fault-journey: devnet-run-dir
	$(DEVNET_STACK) fault-journey --run-dir "$(RUN_DIR)" $(if $(FAMILIES),--families "$(FAMILIES)",)

# --- Specification & Cross-Language Verification -----------------------------

refresh-graphify-graph:
	.githooks/post-commit --foreground

spec:
	$(MAKE) -C technical-spec nix-build

spec-clean:
	$(MAKE) -C technical-spec nix-clean

validation-one-step-cross-language:
	$(PNPM) --dir demo --filter @al-ft/midgard-sdk run build
	$(PNPM) --dir demo --filter @al-ft/midgard-validation run build
	cd demo/midgard-validation && node scripts/generate-validation-one-step-aiken-fixture.mjs
	cd onchain/aiken && node scripts/guard-focused-selector.mjs midgard/validation_one_step_cross_language
