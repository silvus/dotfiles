{
  description = "Silvus's NixOS Configuration";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixos-unstable";

    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Private projects: share our nixpkgs instead of each fetching its own copy
    mdorg = {
      url = "git+ssh://silvus@a.silvus.fr:/data/git/mdorg";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    movies = {
      url = "git+ssh://silvus@a.silvus.fr:/data/git/movies";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    mot = {
      url = "git+ssh://silvus@a.silvus.fr:/data/git/mot";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Private per-host config
    devops.url = "git+ssh://silvus@a.silvus.fr:/data/git/devops";

    # Claude and others (keeps its own nixpkgs to match the numtide binary cache)
    llm-agents.url = "github:numtide/llm-agents.nix";

    # Parametric 3D CAD (desktop app + MCP CLI)
    # Pinned to a release tag: bump the tag, then `nix flake update solidcraft`
    solidcraft = {
      url = "github:tangency-labs/solidcraft/v0.57.0";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };

    # Floor plans as code (CLI + MCP server), npm monorepo built in nixos/modules/archlang
    # Pinned to a release tag: bump the tag, then `nix flake update archlang` (and npmDepsHash)
    archlang = {
      url = "github:ChanMeng666/archlang/v1.74.1";
      flake = false;
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-unstable,
      home-manager,
      mdorg,
      movies,
      mot,
      devops,
      llm-agents,
      solidcraft,
      archlang,
    }:
    let
      # Arch for this flake's own outputs (pkgs, devShells, apps, home-manager)
      system = "x86_64-linux";

      pkgs = import nixpkgs {
        inherit system;
        config.allowUnfree = true;
      };

      overlay-unstable = final: prev: {
        unstable = import nixpkgs-unstable {
          inherit system;
          config.allowUnfree = true;
        };
      };

      # hostSystem is the target arch for this specific host (e.g. "aarch64-linux"
      # for a Raspberry Pi), independent of the flake's own `system` above.
      mkHost =
        hostname: hostSystem:
        nixpkgs.lib.nixosSystem {
          system = hostSystem;

          specialArgs = {
            inherit
              hostname
              mdorg
              movies
              mot
              llm-agents
              solidcraft
              archlang
              ;
          };
          modules = [
            {
              nixpkgs.overlays = [ overlay-unstable ];
            }

            ./nixos/hosts/${hostname}/configuration.nix

            # Import private modules from the devops repo: shared, then per-host if any
            devops.nixosModules.default
            (devops.nixosModules.${hostname} or { })

            # Import local custom module
            (if builtins.pathExists ./custom/local.nix then ./custom/local.nix else { })

            {
              networking.hostName = nixpkgs.lib.mkDefault hostname;
            }
          ];
        };

    in
    {

      # NixOs
      # Second argument to mkHost is that host's arch (hostSystem), set per-host
      # so hosts on a different arch (e.g. a Raspberry Pi) can be added here.
      nixosConfigurations = {
        nixos-vm = mkHost "nixos-vm" "x86_64-linux";
        claudius = mkHost "claudius" "x86_64-linux";
        noctus = mkHost "noctus" "x86_64-linux";
        gladius = mkHost "gladius" "x86_64-linux";
        auxilius = mkHost "auxilius" "x86_64-linux";
        virtus = mkHost "virtus" "x86_64-linux";
        servius = mkHost "servius" "x86_64-linux";
        arcus = mkHost "arcus" "x86_64-linux";
      };

      # Home manager on Debian
      homeConfigurations.silvus = home-manager.lib.homeManagerConfiguration {
        pkgs = import nixpkgs {
          inherit system;
          config.allowUnfree = true;
        };
        modules = [
          ./nixos/hosts/debian/home.nix
        ];
      };

      # Home manager on Ubuntu (environment close to noctus)
      homeConfigurations.ubuntu = home-manager.lib.homeManagerConfiguration {
        pkgs = import nixpkgs {
          inherit system;
          config.allowUnfree = true;
          overlays = [ overlay-unstable ];
        };
        extraSpecialArgs = {
          inherit mdorg mot;
        };
        modules = [
          ./nixos/hosts/ubuntu/home.nix

          # Local home-manager module (username, machine specific packages...)
          (if builtins.pathExists ./custom/home.nix then ./custom/home.nix else { })
        ];
      };

      # Debius container environment (installed by bin/debius)
      packages.${system}.debius = import ./nixos/hosts/debius/env.nix {
        inherit pkgs llm-agents archlang;
      };

      # Run this with `nix develop`
      devShells.${system}.default = nixpkgs.legacyPackages.${system}.mkShell {
        buildInputs = with nixpkgs.legacyPackages.${system}; [
          nixos-rebuild
          git
          vim
          nixfmt
          nil
        ];

        # Runs automatically when you enter the shell
        # shellHook = ''
        #   echo "Available commands:"
        #   echo "  nixos-rebuild switch --flake .#\$(hostname) --sudo"
        #   echo "  nixos-rebuild test --flake .#\$(hostname) --sudo"
        #   echo "  nixfmt *.nix **/*.nix"
        # '';
      };

      # Run this with `nix run github:silvus/dotfiles` (hostname must be defined)
      apps.${system}.default = {
        type = "app";
        program = toString (
          pkgs.writeShellScript "switch-system" ''
            set -euo pipefail

            exec ${pkgs.nixos-rebuild}/bin/nixos-rebuild switch \
              --flake ${self}#$(hostname) \
              --sudo
          ''
        );
      };
    };

}
