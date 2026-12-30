# Makefile — thin wrapper: every cargo command runs in the flake's dev shell.
CRATE := CHANGEME

# Inside this project's dev shell (or direnv), which sets RUST_NIX_SHELL to
# the crate name, run directly; otherwise go through `nix develop --command`
# so the pinned toolchain and C libraries are there. Not IN_NIX_SHELL: any
# nix shell sets it. NIX_FLAGS lets it work where flakes aren't enabled.
NIX_FLAGS := --extra-experimental-features nix-command --extra-experimental-features flakes

ifeq ($(RUST_NIX_SHELL),$(CRATE))
  NIX :=
else
  NIX := nix $(NIX_FLAGS) develop --command
endif

.DEFAULT_GOAL := help

help:
	@echo "Usage: make <target> [ARGS=...]"
	@echo ""
	@echo "  run      Run $(CRATE) in dev mode (cargo run -- \$$(ARGS))"
	@echo "  build    Build a release binary (cargo build --release)"
	@echo "  test     Run the test suite (cargo test)"
	@echo "  lint     Run clippy (all targets, deny warnings) + rustfmt check"
	@echo "  fmt      Auto-format source with rustfmt"
	@echo "  clean    Remove build artefacts"
	@echo "  update   Update flake inputs, then semver-compatible crates"

run:
	$(NIX) cargo run -- $(ARGS)

build:
	$(NIX) cargo build --release

test:
	$(NIX) cargo test

# --all-targets so tests/ is linted too: plain `cargo clippy` skips it.
lint:
	$(NIX) sh -c 'cargo clippy --all-targets -- -D warnings && cargo fmt --check'

fmt:
	$(NIX) cargo fmt

clean:
	$(NIX) cargo clean

update:
	nix $(NIX_FLAGS) flake update
	$(NIX) cargo update

.PHONY: help run build test lint fmt clean update
