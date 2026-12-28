# ArchLang - Floor plans as code: CLI + MCP server (see .mcp.json)
# Standalone flake with its own lock, so the dotfiles upgrades don't rebuild it.
# Built on first use by bin/archlang.
{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";

    # Pinned to a release tag: bump the tag and npmDepsHash (package.nix), then
    # `nix flake update archlang --flake path:/home/silvus/.dotfiles/nixos/modules/archlang`
    archlang = {
      url = "github:ChanMeng666/archlang/v1.74.1";
      flake = false;
    };
  };

  outputs =
    { nixpkgs, archlang, ... }:
    let
      system = "x86_64-linux";
    in
    {
      packages.${system}.default = nixpkgs.legacyPackages.${system}.callPackage ./package.nix {
        src = archlang;
      };
    };
}
