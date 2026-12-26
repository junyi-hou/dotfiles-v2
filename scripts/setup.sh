#!/usr/bin/env bash
# Install mise and the tools in mise.toml. `make install` links mise.toml as
# the global mise config.
set -euo pipefail

cd "$(dirname "$0")/.."

export PATH="$HOME/.local/bin:$PATH"
command -v mise >/dev/null || curl -fsSL https://mise.run | sh

git submodule update --init --recursive

mise trust --quiet mise.toml
mise install --locked

if [[ "$(uname)" == "Darwin" ]] && [ "${CI:-}" != "true" ]; then
    mise bootstrap packages apply --yes
fi
