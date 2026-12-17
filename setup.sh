#!/usr/bin/env bash
# Set up this machine: install mise, the tools in mise.toml, and link
# mise.toml as the global mise config.
set -euo pipefail

cd "$(dirname "$0")"

export PATH="$HOME/.local/bin:$PATH"
command -v mise >/dev/null || curl -fsSL https://mise.run | sh

# init submodules that are not checked out yet; leave the others alone
# TODO(mise-migration): evaluate [bootstrap.repos] for this
for submodule in $(git submodule status | awk '/^-/ {print $2}'); do
    git submodule update --init --recursive -- "$submodule"
done

mise trust --quiet mise.toml
mise install --locked
mise dotfiles apply --yes

# TODO(mise-migration): move to [bootstrap.packages]
if [[ "$(uname)" == "Darwin" ]] && command -v brew >/dev/null && [ "${CI:-}" != "true" ]; then
    command -v kitty >/dev/null || brew install kitty
    command -v aerospace >/dev/null || brew install --cask nikitabobko/tap/aerospace
    [ -d "/Applications/HazeOver.app" ] || brew install --cask hazeover
fi
