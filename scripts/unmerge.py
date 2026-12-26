"""Undo the managed changes to merged dotfiles."""

from .merge import run


if __name__ == "__main__":
    run(uninstall=True)
