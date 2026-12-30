# CHANGEME

CHANGEME: what it does, in one or two sentences.

## Commands

Always through the Makefile (or `nix develop --command cargo …`), never bare `cargo`: outside the dev shell there is no C toolchain. Claude builds with `CARGO_TARGET_DIR=/tmp/claude-target/CHANGEME` and `nix build --no-link`, never in `./target` or `./result`.

- `make run ARGS=…`, `make test`, `make lint`, `make fmt`
- `nix build --no-link`: the package as `nixos-rebuild` builds it

## Architecture

CHANGEME: modules and how data flows between them.

## Rules

CHANGEME: what this project does differently.
