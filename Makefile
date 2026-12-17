.PHONY: install uninstall build java test test-emacs

# TODO(mise-migration): kept for the dotfiles cutover (`make uninstall`, then
# `mise dotfiles apply`); decide whether to keep or remove it after the cutover

# TODO(mise-migration): replace with [dotfiles] entries and [bootstrap.macos]
install:
	@python -m scripts.uninstall --quiet --state-file /tmp/dotfiles_state.json
	@python -m scripts.install --state-file /tmp/dotfiles_state.json
	@if [ "$$(uname -s)" = "Darwin" ]; then bash ./scripts/macos-defaults.sh; fi

# TODO(mise-migration): replace with `mise dotfiles unapply`
uninstall:
	@python -m scripts.uninstall

test:
	@uvx pytest ./test

test-emacs:
	@bash ./modules/emacs.d/run-tests.sh

# TODO(mise-migration): replace with a mise task
build:
	@case "$$(uname -s)" in \
		Darwin) bash ./scripts/install-emacs-macos.sh ;; \
		Linux)  bash ./scripts/install-emacs-linux.sh ;; \
		*) echo "Unsupported OS: $$(uname -s)"; exit 1 ;; \
	esac

# TODO(mise-migration): replace with the mise java tool
java:
	@python -m scripts.install_java

