# Global instructions

- Always answer in English, unless I explicitly ask for another language.
- Keep answers brief and get straight to the point.

## Code

- Comments, `CLAUDE.md` files and test comments describe the code as it is: no "previously", "no longer", "used to", "was moved from", or bug stories. The history goes in `CHANGELOG.md`, in the same change as the code.
- `CHANGELOG.md` opens with a line saying it holds the project's history; newest first, `## Unreleased` on top, then `## [x.y.z] — YYYY-MM-DD`, each with `### Added/Changed/Fixed/Removed`.
- A project's lint and tests pass before a change is called done. What can't be built or tested here is reported as unverified, not as working.
- A project's `CLAUDE.md` wins over these rules where they differ.
- A TUI is tested in `tmux` (`new-session -d -x 120 -y 40`, `send-keys`, `capture-pane -p`), never in a shell without a pty.
- NixOS has no global compiler or dev libraries: build through the project's `Makefile` or `nix develop --command …`, and don't patch `PATH` around it.

## Dotfiles (`~/.dotfiles`)

- `~/.dotfiles` is a git repository; its files are symlinked into `$HOME`. Always edit the source file in `~/.dotfiles`, and never replace a symlink with a regular file.
- Never read, print or commit anything from `~/.dotfiles/secrets`.
- Never commit or push git without my explicit approval.
