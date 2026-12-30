---
name: rust-nix-project
description: Conventions for Rust projects built with a Nix flake - flake.nix with the toolchain pinned from Cargo.toml's rust-version, a Makefile wrapping `nix develop`, .envrc, Cargo.toml, version bumps, and installing them on NixOS from ~/.dotfiles. Use when creating a new Rust project, editing a project's flake.nix/Makefile/Cargo.toml, bumping a version, upgrading Rust or nixpkgs, making a build lighter, or debugging `nix build`/`nixos-rebuild` of one of these projects.
---

# Rust + Nix flake projects

Templates are in `templates/` beside this file. In an existing project, its own files and `CLAUDE.md` win over this skill where they differ. Where the projects live and how they are installed: **This setup**, at the end.

## Layout

```
Cargo.toml   Cargo.lock (committed: the flake builds from it)
flake.nix    flake.lock
Makefile     .envrc   .gitignore
CLAUDE.md    CHANGELOG.md
src/         tests/   (integration tests, one file per topic, when the project uses them)
```

## New project

There is no `cargo` outside the dev shell, and a flake only sees files git tracks. In this order:

1. `git init`, then copy the templates: `flake.nix`, `Makefile`, `Cargo.toml`, `envrc` → `.envrc`, `gitignore` → `.gitignore`, `CLAUDE.template.md` → `CLAUDE.md`, `CHANGELOG.md`. Replace every `CHANGEME`. Write `src/main.rs` by hand.
2. Set `nixpkgs.url` to the release `~/.dotfiles/flake.nix` uses, and `rust-version` to the latest stable rust-overlay knows.
3. `git add -A`: until then `nix` doesn't see the files (`path '…/Cargo.lock' does not exist`, or a source missing in the build).
4. `nix develop --command cargo generate-lockfile`, `git add Cargo.lock`, then `make lint test` and `nix build --no-link`.

Later, the same rule: a new file in `src/` that isn't `git add`ed builds with `cargo` but is missing from `nix build`.

## Building: always through Nix

Outside the dev shell there is no C toolchain (`linker 'cc' not found`). Build, test and lint with the Makefile or `nix develop --command cargo …`, never bare `cargo`. No `nix` → nothing can be verified: say so.

- **Claude builds outside the project folder.** The user may be building in the same checkout at the same time, so Claude never touches `./target` or `./result`: two builds sharing them block on cargo's lock and throw away each other's incremental cache.
  - Cargo: prefix every command with `CARGO_TARGET_DIR=/tmp/claude-target/<name>`, e.g. `CARGO_TARGET_DIR=/tmp/claude-target/mot make lint test`. `nix develop --command` keeps the environment, so this works through the Makefile. The directory stays across sessions on purpose: it is the incremental cache.
  - Nix: `nix build --no-link` (or `-o /tmp/claude-target/<name>/result` when the binary is needed), never the default `./result`.
  - Makefile targets that read `./target` or `./result` themselves (deploy targets) are the user's to run.
- `make run [ARGS=…]`, `make build`, `make test`, `make lint` (clippy `--all-targets -D warnings`, then `fmt --check`), `make fmt`, `make clean`, `make update`.
- `nix build` builds the package exactly as `nixos-rebuild` will: run it after touching `flake.nix`, `Cargo.lock`, a C dependency, or adding a file outside `src/`.
- Cross builds (`.#<target>` packages) are not run by Claude: they run out of memory here. Check with the host build and say what's left for the user.

## flake.nix

See `templates/flake.nix`. The rules behind it:

- **The Rust version lives only in `Cargo.toml`'s `rust-version`**; the flake reads it (`builtins.fromTOML`) and pads `x.y` to `x.y.0` for rust-overlay. Name, version and description come from `Cargo.toml` too.
- **Inputs**: `nixpkgs` on the NixOS release `~/.dotfiles` uses (`nixos-YY.MM`), `rust-overlay` with `inputs.nixpkgs.follows = "nixpkgs"`, `flake-utils`.
- **Lightweight toolchains** (disk space on small hosts):
  - `rustMinimal = pkgs.rust-bin.stable.${v}.minimal`: rustc, cargo, rust-std. Never `.default`, which adds rust-docs (hundreds of MB).
  - The package is built with `rustPlatform = pkgs.makeRustPlatform { cargo = rustMinimal; rustc = rustMinimal; }` and `rustPlatform.buildRustPackage`. **Never `pkgs.rustPlatform`** with the overlay toolchain in `nativeBuildInputs`: that downloads two compilers.
  - The package's `nativeBuildInputs` never holds a toolchain; only host tools (`pkg-config`, `makeWrapper` if `postInstall` wraps).
  - The dev shell adds `rustToolchain = rustMinimal.override { extensions = [ "rust-src" "rust-analyzer" "clippy" "rustfmt" ]; }` in front of the shared `nativeBuildInputs`.
  - A cross target gets its own `rustMinimal.override { targets = [ … ]; }` for its `makeRustPlatform`.
  - Check: `nix derivation show .#default | grep -oE '/nix/store/[a-z0-9]+-(rust|rustc|cargo)-[a-z0-9.-]+' | sort -u` lists one `rust-minimal-<v>` and nothing else. Every project on the same Rust version shares that store path.
- **`src` is a `lib.fileset` of what cargo compiles**: `Cargo.toml`, `Cargo.lock`, `src/`, `build.rs` if any. Never `./.` or `self`: then a commit touching only `CHANGELOG.md`, `CLAUDE.md` or `tests/` changes the source hash and every host recompiles the whole crate graph. Add any other path the build reads (`include_str!`/`include_bytes!` outside `src/`, `[[bench]]`/`[[example]]` declared in `Cargo.toml`, assets); a missing one fails `nix build` with "No such file", not `cargo`.
- **`cargoLock.lockFile = ./Cargo.lock`**, no `cargoHash`.
- **`doCheck = false`, always**: tests run with `make test`. Left on, every host that installs the package compiles and runs the test binaries during `nixos-rebuild`.
- **C libraries in `buildInputs`**, each with a comment saying which crate needs it. Common ones: rustls → `aws-lc-sys` → `aws-lc` (nixpkgs' rust setup sets `AWS_LC_SYS_USE_SYSTEM=1`; check `nix build` doesn't compile aws-lc from source). rusqlite links the system `sqlite`, even with `bundled`. A GUI (winit/egui/slint) `dlopen`s xkbcommon/GL, which rpath can't fix: `wrapProgram … --set LD_LIBRARY_PATH` in `postInstall`, and `LD_LIBRARY_PATH` in the dev shell.
- **Tools only the program runs at runtime** (chromium, ffmpeg, …) go in the dev shell, or in the wrapper's `PATH` if the installed program needs them, not in `buildInputs`.
- **The dev shell sets `RUST_NIX_SHELL = crateName`** (the Makefile's guard) and `RUST_SRC_PATH = "${rustToolchain}/lib/rustlib/src/rust/library"`. Not `IN_NIX_SHELL`: every `nix-shell`/`nix develop` sets that one, including another project's.

## Makefile

See `templates/Makefile`: `NIX := nix $(NIX_FLAGS) develop --command` unless `$(RUST_NIX_SHELL)` equals `$(CRATE)`, so every target works inside this project's shell (or direnv) and outside any shell, and a shell of another project doesn't count. `NIX_FLAGS` enables `nix-command flakes`, so it works on a non-NixOS host without them in `nix.conf`. `help` is the default goal and lists every target. A target that is its own `nix build` (a cross package) or a plain script doesn't go through `$(NIX)`.

## Cargo.toml

See `templates/Cargo.toml`: `edition = "2024"`, `rust-version = "x.y.z"`, `publish = false`, a `description` (the flake's `meta`). Release profile: `strip = "debuginfo"` only. No `codegen-units = 1` or `lto`: on a 2–4 core host they make the build several times slower for a binary that is barely smaller or faster. A package built on a big machine for a weak target sets them in its own derivation instead: `CARGO_PROFILE_RELEASE_LTO = "true"; CARGO_PROFILE_RELEASE_CODEGEN_UNITS = "1";`.

Comment why each dependency is there when it isn't obvious.

## Bumping the version

1. `version` in `Cargo.toml`: a patch bump unless told otherwise. Check `git diff --cached` first: a staged, uncommitted bump already counts.
2. Sync **the project's own entry in `Cargo.lock`** (`[[package]] name = "<crate>"` → `version`) to the same value; it tends to lag behind.
3. `CHANGELOG.md`: turn `## Unreleased` into `## [x.y.z] — YYYY-MM-DD` and open a new empty `## Unreleased`.
4. Commit only when asked.

## Upgrading Rust or nixpkgs

- Rust: change `rust-version` in `Cargo.toml` only, then `nix flake update rust-overlay` if the version isn't known yet (`attribute '1.x.y' missing`). `make lint test` (new clippy lints), `nix build --no-link`.
- nixpkgs: bump the `nixos-YY.MM` branch in the project and `~/.dotfiles` together (the dotfiles input follows its own nixpkgs anyway), then `make update`. Library renames show up as eval errors in `buildInputs`.

## This setup

- Projects live in `/data/dev/<name>`, each with a bare repo at `a.silvus.fr:/data/git/<name>`.
- `~/.dotfiles/flake.nix` takes each project as an input with `inputs.nixpkgs.follows = "nixpkgs"`, and a module `nixos/modules/<name>.nix` puts `<name>.packages.${pkgs.stdenv.hostPlatform.system}.default` in `environment.systemPackages`.
- Nothing is in a binary cache: `nixos-rebuild switch` compiles every crate on the host. To ship a change: push the project, then `nix flake update <name>` in `~/.dotfiles` and rebuild. A host short on disk: `sudo nix-collect-garbage -d` first, or build elsewhere with `nixos-rebuild --build-host`.
- Each project's `CLAUDE.md` has a **Commands** section repeating "always through the Makefile / Nix", the architecture, and its own rules (its deploy and cross targets among them). See `templates/CLAUDE.template.md` (not named `CLAUDE.md`, which Claude Code would load as instructions when reading this folder).
