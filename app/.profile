# ~/.profile: login shell environment (POSIX sh: read by dash, bash, and imported by config.fish)

# Helpers
# -----------------------------------------------------------------------------
_has() { command -v "$1" >/dev/null 2>&1; }

# Prepend a directory to PATH if it exists and isn't already there
# (no duplicates when the file is sourced again by nested shells)
_path_prepend() {
	[ -d "$1" ] || return 0
	case ":$PATH:" in
		*":$1:"*) ;;
		*) PATH="$1:$PATH" ;;
	esac
}


# Custom paths (can be overridden in $SILVUSDOTFILES_CUSTOM/env.sh)
# -----------------------------------------------------------------------------
# Resolve the ~/.profile symlink (-> <dotfiles>/app/.profile), ~/.dotfiles if it's a copy
SILVUSDOTFILES="$(dirname "$(dirname "$(readlink -f "$HOME/.profile")")")"
[ -f "$SILVUSDOTFILES/app/.profile" ] || SILVUSDOTFILES="$HOME/.dotfiles"
export SILVUSDOTFILES
export SILVUSDOTFILES_CUSTOM="$SILVUSDOTFILES/custom"
# Projects root folder
export SILVUSPROJECT="/data/dev"
# Doc
export SILVUSDOC="/data/doc"
# Auto start X on tty1
# export CUSTOM_AUTO_START_X=1


# XDG
# -----------------------------------------------------------------------------
export XDG_CONFIG_HOME="${XDG_CONFIG_HOME:-$HOME/.config}"
export XDG_DATA_HOME="${XDG_DATA_HOME:-$HOME/.local/share}"
export XDG_CACHE_HOME="${XDG_CACHE_HOME:-$HOME/.cache}"
export XDG_STATE_HOME="${XDG_STATE_HOME:-$HOME/.local/state}"

export ELINKS_CONFDIR="$XDG_CONFIG_HOME/elinks"
export GNUPGHOME="$XDG_CONFIG_HOME/gnupg"
export GPODDER_HOME="$XDG_DATA_HOME/gpodder"
export RUFF_CACHE_DIR="$XDG_CACHE_HOME/ruff"
export CARGO_HOME="$XDG_DATA_HOME/cargo"
export RUSTUP_HOME="$XDG_DATA_HOME/rustup"
export CLAUDE_CONFIG_DIR="$XDG_CONFIG_HOME/claude"
# Claude Code fullscreen renderer (alternate screen) to survive tmux pane resizes
export CLAUDE_CODE_NO_FLICKER=1


# Locales
# -----------------------------------------------------------------------------
# Shared with the systemd user session: app/.config/environment.d/locale.conf
# fr_FR values are skipped when that locale isn't installed (servers, containers)
_locale_conf="$SILVUSDOTFILES/app/.config/environment.d/locale.conf"
if [ -r "$_locale_conf" ]; then
	_has_fr=0
	_has locale && locale -a 2>/dev/null | grep -qi '^fr_FR' && _has_fr=1
	while IFS='=' read -r _key _value || [ -n "$_key" ]; do
		case "$_key" in '' | \#*) continue ;; esac
		case "$_value" in fr_FR*) [ "$_has_fr" = 1 ] || continue ;; esac
		export "$_key=$_value"
	done <"$_locale_conf"
	unset _has_fr _key _value
else
	export LANGUAGE=en
	export LANG=en_US.UTF-8
fi
unset _locale_conf


# Nix (non-NixOS) and Home Manager
# -----------------------------------------------------------------------------
[ -f "$HOME/.nix-profile/etc/profile.d/nix.sh" ] && . "$HOME/.nix-profile/etc/profile.d/nix.sh"
[ -f "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh" ] && . "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh"


# Environment specific configuration
# -----------------------------------------------------------------------------
[ -f "$SILVUSDOTFILES_CUSTOM/env.sh" ] && . "$SILVUSDOTFILES_CUSTOM/env.sh"


# PATH (after env.sh so its overrides apply; last prepended = first searched)
# -----------------------------------------------------------------------------
_path_prepend "$HOME/.nix-profile/bin"
_path_prepend "$CARGO_HOME/bin"
_path_prepend "$XDG_CONFIG_HOME/composer/vendor/bin"
_path_prepend "$HOME/bin"
_path_prepend "$SILVUSDOTFILES/bin"
_path_prepend "$SILVUSPROJECT/bin"
_path_prepend "$HOME/.local/bin"
_path_prepend "$SILVUSDOC/.bin"
export PATH


# Default programs (after PATH, so Nix and custom binaries are found)
# -----------------------------------------------------------------------------
# Editor
for _prog in hx nvim vim vi nano; do
	if _has "$_prog"; then
		export EDITOR="$(command -v "$_prog")"
		break
	fi
done

# Browser: terminal browser over SSH or when no graphical one is installed
unset BROWSER
if [ -z "$SSH_CONNECTION" ]; then
	for _prog in firefox chromium; do
		_has "$_prog" && { export BROWSER="$(command -v "$_prog")"; break; }
	done
fi
if [ -z "$BROWSER" ]; then
	for _prog in elinks links w3m; do
		_has "$_prog" && { export BROWSER="$(command -v "$_prog")"; break; }
	done
fi
unset _prog

# Man
if _has most; then
	export MANPAGER="most"
else
	# Don't clear the screen after quitting a manual page
	export MANPAGER="less -X"
fi

# Fzf: all files, hidden included, except VCS folders
if _has fd; then
	export FZF_DEFAULT_COMMAND="fd --type f --hidden --follow --exclude .git --exclude .svn"
elif _has fdfind; then
	export FZF_DEFAULT_COMMAND="fdfind --type f --hidden --follow --exclude .git --exclude .svn"
else
	export FZF_DEFAULT_COMMAND="find . -type f -not -path '*/.git/*' -not -path '*/.svn/*' -print -o -type l -print 2>/dev/null | sed s/^..//"
fi
export FZF_CTRL_T_COMMAND=


# Auto start X on tty1 (if startx is installed and CUSTOM_AUTO_START_X=1)
# -----------------------------------------------------------------------------
# if _has startx && [ -z "$DISPLAY" ] && [ "$(tty)" = /dev/tty1 ] && [ "$CUSTOM_AUTO_START_X" = 1 ]; then
	# exec startx
# fi

# Cleanup
unset -f _has _path_prepend


# Bashrc (login bash doesn't read it by itself)
# -----------------------------------------------------------------------------
if [ -n "$BASH_VERSION" ] && [ -f "$HOME/.bashrc" ]; then
	. "$HOME/.bashrc"
fi
