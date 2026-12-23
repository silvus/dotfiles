# Debius - Debian Incus container
# Not a NixOS host: only the user environment installed into silvus's Nix
# profile inside the container.

{ pkgs, llm-agents, archlang }:

pkgs.buildEnv {
  name = "debius-env";
  paths = with pkgs; [
    llm-agents.packages.${stdenv.hostPlatform.system}.claude-code
    # llm-agents.packages.${stdenv.hostPlatform.system}.codex

    # Same nix as the other hosts (Debian's one is older), for `nix develop`
    nix
    ripgrep
    fd
    jq
    # To test TUI from a non-interactive shell
    tmux
    # Claude Code voice mode records with sox (through the host's PulseAudio socket)
    sox
    # ArchLang CLI + MCP server (archlang-mcp, see .mcp.json)
    (callPackage ../../modules/archlang/package.nix { src = archlang; })
  ];
}
