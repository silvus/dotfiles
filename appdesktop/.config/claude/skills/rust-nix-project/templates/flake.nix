{
  # Name, version, description and Rust version all come from Cargo.toml.
  description = "CHANGEME";

  inputs = {
    # Same release as ~/.dotfiles, which makes this input follow its nixpkgs.
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

    # The exact Rust version declared in Cargo.toml's rust-version.
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      self,
      nixpkgs,
      rust-overlay,
      flake-utils,
      ...
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        cargoToml = builtins.fromTOML (builtins.readFile ./Cargo.toml);
        crateName = cargoToml.package.name;
        crateVersion = cargoToml.package.version;
        rustVersion = cargoToml.package.rust-version;

        pkgs = import nixpkgs {
          inherit system;
          overlays = [ (import rust-overlay) ];
        };

        # rust-overlay wants "1.100.0"; Cargo.toml may only say "1.100".
        rustVersionFull =
          if builtins.match "^[0-9]+\\.[0-9]+$" rustVersion != null then "${rustVersion}.0" else rustVersion;

        # `minimal` (rustc, cargo, rust-std) rather than `default`, which adds
        # rust-docs: several hundred MB nobody reads offline.
        rustMinimal = pkgs.rust-bin.stable.${rustVersionFull}.minimal;

        # The package is built with the pinned minimal toolchain alone, so
        # `nix build` / `nixos-rebuild` don't fetch nixpkgs' rustc as well.
        rustPlatform = pkgs.makeRustPlatform {
          cargo = rustMinimal;
          rustc = rustMinimal;
        };

        # The dev shell's toolchain: minimal plus the tools for working on it.
        rustToolchain = rustMinimal.override {
          extensions = [
            "rust-src" # required by rust-analyzer
            "rust-analyzer"
            "clippy"
            "rustfmt"
          ];
        };

        # Host tools. The compiler comes from `rustPlatform`, not from here.
        nativeBuildInputs = with pkgs; [
          pkg-config # lets build scripts find the C libraries below
        ];

        # C libraries linked into the binary, each with the crate needing it.
        buildInputs = with pkgs; [
          # rustls → aws-lc-sys: nixpkgs' rust setup sets AWS_LC_SYS_USE_SYSTEM=1.
          # aws-lc
          # rusqlite: linked to the system SQLite, even with `bundled`.
          # sqlite
        ];
      in
      {
        # `nix build` → ./result/bin/<name>; what ~/.dotfiles installs.
        packages.default = rustPlatform.buildRustPackage {
          pname = crateName;
          version = crateVersion;

          # Only what cargo compiles: a commit touching docs or tests/ doesn't
          # rebuild on every host. Add build.rs, include_str! files, assets…
          src = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [
              ./Cargo.toml
              ./Cargo.lock
              ./src
              (pkgs.lib.fileset.maybeMissing ./build.rs)
            ];
          };
          cargoLock.lockFile = ./Cargo.lock;

          inherit nativeBuildInputs buildInputs;

          # Tests run with `make test`; not again on every host that installs it.
          doCheck = false;

          meta = {
            description = cargoToml.package.description or "";
            mainProgram = crateName;
          };
        };

        apps.default = flake-utils.lib.mkApp {
          drv = self.packages.${system}.default;
          name = crateName;
        };

        # `nix develop` (or direnv's `use flake`)
        devShells.default = pkgs.mkShell {
          inherit buildInputs;
          nativeBuildInputs = [ rustToolchain ] ++ nativeBuildInputs;

          # The Makefile's guard: set by this project's shell only, unlike
          # IN_NIX_SHELL, which any nix-shell / nix develop sets.
          RUST_NIX_SHELL = crateName;
          RUST_SRC_PATH = "${rustToolchain}/lib/rustlib/src/rust/library";
          RUST_BACKTRACE = "1";

          shellHook = ''
            echo "${crateName} v${crateVersion} — $(rustc --version)"
          '';
        };
      }
    );
}
