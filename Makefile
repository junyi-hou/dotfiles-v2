.PHONY: setup install uninstall build test test-emacs

# install mise, the tools, and the dotfiles
setup:
	@bash ./scripts/setup.sh
	@PATH="$$HOME/.local/bin:$$PATH" mise exec -- $(MAKE) install

# the macOS preferences are in [bootstrap.settings.macos] in mise.toml
install:
	@python -m scripts.uninstall --quiet --state-file /tmp/dotfiles_state.json
	@python -m scripts.install --state-file /tmp/dotfiles_state.json
	@uv run --no-project --with tomlkit python -m scripts.merge
	@if [ "$$(uname -s)" = "Darwin" ]; then mise bootstrap --only macos-defaults --yes; fi

uninstall:
	@uv run --no-project --with tomlkit python -m scripts.unmerge
	@python -m scripts.uninstall

test:
	@uvx --with tomlkit pytest ./test

test-emacs:
	@bash ./modules/emacs.d/run-tests.sh

# TODO(mise-migration): replace with a mise task
build:
	@case "$$(uname -s)" in \
		Darwin) bash ./scripts/install-emacs-macos.sh ;; \
		Linux)  bash ./scripts/install-emacs-linux.sh ;; \
		*) echo "Unsupported OS: $$(uname -s)"; exit 1 ;; \
	esac

