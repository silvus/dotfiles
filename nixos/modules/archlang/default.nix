# ArchLang - Floor plans as code: CLI + MCP server (see .mcp.json)
{ pkgs, archlang, ... }:

{
  environment.systemPackages = [
    (pkgs.callPackage ./package.nix { src = archlang; })
  ];
}
