#!/usr/bin/env bash

FORCE=0
for i; do
    if [ "$i" == '--force' ]; then
        FORCE=1
    fi
done

WORKDIR="$(pwd)"
OS_MAC=$(uname -s | grep Darwin)
OS_WIN=$(uname -rs | grep -e CYGWIN -e Microsoft)

set -u
set -e
set -x

function ensure_link {
    test $FORCE -eq 1 && remove "$HOME/$2"
    test -L "$HOME/$2" || create_link "$WORKDIR/$1" "$HOME/$2"
}

function create_link {
    ln -s "$1" "$2"
}

# Like ensure_link, but the source is an absolute path outside this repo.
function ensure_link_abs {
    test $FORCE -eq 1 && remove "$HOME/$2"
    test -L "$HOME/$2" || create_link "$1" "$HOME/$2"
}

function ensure_dir {
    test $FORCE -eq 1 && remove "$HOME/$1"
    test -d "$HOME/$1" || create_dir "$HOME/$1"
}

function remove {
    rm -rf "$1"
}

function create_dir {
    mkdir -p $1
}

# Like ensure_link, but the link lives inside this repo, and an existing link
# with a different target is re-pointed.  Needed on machines that receive this
# repo through unison, which does not carry symlinks.
function ensure_repo_link {
    mkdir -p "$(dirname "$WORKDIR/$2")"
    test "$(readlink "$WORKDIR/$2")" = "$1" || ln -sfn "$1" "$WORKDIR/$2"
}

function locate_fzf_prefix {
    local brew_prefix="${HOMEBREW_PREFIX:-}"
    if [ -z "$brew_prefix" ] && command -v brew >/dev/null 2>&1; then
        brew_prefix=$(brew --prefix)
    fi
    if [ -n "$brew_prefix" ] && test -d "$brew_prefix/opt/fzf"; then
        echo "$brew_prefix/opt/fzf"
    elif test -d "$HOME/.fzf/plugin"; then
        echo "$HOME/.fzf"
    fi
}

# Vim loads fzf's plugin through .vim/fzf-runtime, whose bin/fzf is the
# bin/fzf wrapper (see the FZF section of .vim/vimrc).  The plugin and
# fzf-tmux links point into this machine's fzf installation.
function ensure_fzf_runtime_links {
    local prefix
    prefix=$(locate_fzf_prefix)
    ensure_repo_link "../../../bin/fzf" ".vim/fzf-runtime/bin/fzf"
    if [ -z "$prefix" ]; then
        echo "fzf installation not found; .vim/fzf-runtime not updated" >&2
        return 0
    fi
    ensure_repo_link "$prefix/plugin/fzf.vim" ".vim/fzf-runtime/plugin/fzf.vim"
    ensure_repo_link "$prefix/bin/fzf-tmux"   ".vim/fzf-runtime/bin/fzf-tmux"
}

                     ensure_dir ".gnupg"

                     ensure_link "bin"                    "bin"
                     ensure_link ".abclrc"                ".abclrc"
                     ensure_link ".agignore"              ".agignore"
                     ensure_link ".bash_profile"          ".bash_profile"
                     ensure_link ".bashrc"                ".bashrc"
                     ensure_link ".bunfig.toml"           ".bunfig.toml"
                     ensure_dir  ".config"

# ~/.config/claude and ~/.config/claude-<profile> are prepared by
# ~/Workspace/claude-code-scripts/bin/prepare-config-dir.sh, which bin/claudew
# (a symlink into that checkout) runs before every launch: CLAUDE.md,
# settings.json and skills are linked from there, not from this repo.

test -n "$OS_MAC" && ensure_link ".config/karabiner"      ".config/karabiner"
                     ensure_link ".config/alacritty"      ".config/alacritty"
                     ensure_link ".config/home-manager"   ".config/home-manager"
                     ensure_link ".config/git"            ".config/git"

# ~/.config/opencode/*.json and ~/.pi/agent/*.json are linked from
# ~/Workspace/claude-code-scripts/user-settings by that checkout's
# bin/install-opencode-pi-links.sh, not from this repo.

                     ensure_link ".config/nix"            ".config/nix"
                     ensure_link ".config/nvim"           ".config/nvim"
                     ensure_link ".config/tridactyl"      ".config/tridactyl"
                     ensure_link ".cgrc"                  ".cgrc"
                     ensure_link ".ctags"                 ".ctags"
                     ensure_link ".eclrc"                 ".eclrc"
                     ensure_link ".gitconfig"             ".gitconfig"
                     ensure_link ".hammerspoon"           ".hammerspoon"
                     ensure_link ".hgignore"              ".hgignore"
                     ensure_link ".hgrc"                  ".hgrc"
                     ensure_link ".ignore"                ".ignore"
                     ensure_link ".inputrc"               ".inputrc"
                     ensure_link ".lisp"                  ".lisp"
test -n "$OS_WIN" && ensure_link ".minttyrc"              ".minttyrc"
                     ensure_link ".mutt"                  ".mutt"
                     ensure_link ".npmrc"                 ".npmrc"
                     ensure_link ".newsboat"              ".newsboat"
                     ensure_link ".node"                  ".node"
                     ensure_link ".pypirc"                ".pypirc"
                     ensure_link ".pythonrc.py"           ".pythonrc.py"
                     ensure_link ".projections.json"      ".projections.json"
                     ensure_link ".sbclrc"                ".sbclrc"
                     ensure_link ".tmuxinator"            ".tmuxinator"
                     ensure_link ".tmux-plugins"          ".tmux-plugins"
                     ensure_link ".tmux.conf"             ".tmux.conf"
                     ensure_link ".tmux-login.conf"       ".tmux-login.conf"
                     ensure_link ".termux"                ".termux"
                     ensure_link ".vim"                   ".vim"
                     ensure_link ".vimfx"                 ".vimfx"
                     ensure_link ".w3m"                   ".w3m"
                     ensure_link ".gnupg/gpg.conf"        ".gnupg/gpg.conf"
                     ensure_link "ccl-init.lisp"          "ccl-init.lisp"

ensure_fzf_runtime_links

vim -c 'helptags ALL | quit'
