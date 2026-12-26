#!/usr/bin/env python3

import argparse
import json
import logging

from pathlib import Path
from typing import cast
from dataclasses import dataclass, field

from ._lib import MERGE_FILES, logger, git_root, move, get_backup_path, get_target_path, remove_file


AVAILABLE_MODULES: list[str] = [m.name for m in (git_root(__file__) / "modules").iterdir()]

INSTALL_FOLDER_MARKER = ".install-folder"


def should_install_folder(module: Path) -> bool:
    return module.is_dir() and (module / INSTALL_FOLDER_MARKER).exists()


def uninstall(module: str | Path, *, dry_run: bool = True, state: dict[str, float] | None = None) -> None:
    """
    """
    module_root = git_root(__file__) / "modules"

    if isinstance(module, str):
        module = module_root / module

    if not module.exists():
        logger.debug(f"{module} does not exist, skipping.")
        return

    # catch unexpected
    if not (module.is_dir() or module.is_file()):
        raise ValueError(f"{module} is neither file nor directory.")

    relative_path = module.relative_to(module_root)
    if relative_path in MERGE_FILES:
        return
    install_path = get_target_path(relative_path)
    # A parent of the destination may itself link to the source directory.
    # In that case removing the destination would delete the repository entry.
    if install_path.parent.resolve() / install_path.name == module.parent.resolve() / module.name:
        logger.debug(f"{install_path} is the source entry, skipping.")
        return
    backup_path = get_backup_path(install_path)
    install_folder = should_install_folder(module)

    logger.debug(f"Uninstalling {relative_path} ...")

    if module.is_symlink() or module.is_file() or install_folder:
        # If this module installs as one filesystem entry, the target must be
        # the symlink we created.
        # make sure that install_path is what we have installed!
        if install_path.is_symlink() and install_path.resolve() == module.resolve():
            if state is not None:
                state[str(relative_path)] = install_path.lstat().st_mtime
            remove_file(install_path, dry_run)
            logger.info(f"Module {relative_path} uninstalled!")
        else:
            logger.debug(f"{relative_path} was not installed by us, leave it there...")

    elif module.is_dir():
        # go into install_path
        logger.debug(f"Recursively uninstalling {relative_path} ...")
        for child in module.iterdir():
            uninstall(child, dry_run=dry_run, state=state)

        # if module is dir, install_path must be dir
        if install_path.is_dir() and next(install_path.iterdir(), None) is None:
            logger.debug(f"{install_path} is empty, removing...")
            install_path.rmdir()

    # restore backup file
    if backup_path.exists():
        logger.debug(f"Backup file found, restoring {relative_path} ...")
        move(backup_path, install_path, dry_run)


def remove_project_root_symlink(dry_run: bool = True) -> None:
    """
    Remove the ~/dotfiles-v2 symlink if it exists and points to the project.
    """
    root = git_root(__file__)
    dotfiles_v2 = Path.home() / "dotfiles-v2"
    if dotfiles_v2.is_symlink() and dotfiles_v2.resolve() == root:
        remove_file(dotfiles_v2, dry_run=dry_run)
        logger.info(f"Removed {dotfiles_v2}")


def main() -> int:

    @dataclass
    class Arguments:
        dry_run: bool
        verbose: bool
        quiet: bool
        state_file: str | None
        modules: list[str] = field(default_factory=list)

    parser = argparse.ArgumentParser()
    _ = parser.add_argument(
        "--modules", "-m",
        nargs="+",
        choices=AVAILABLE_MODULES,
        default=AVAILABLE_MODULES,
        help="modules to install into $HOME.",
    )
    _ = parser.add_argument(
        "--dry_run", "-d",
        action="store_true",
        help="echo the command, instead of running it."
    )
    _ = parser.add_argument(
        "--verbose", "-v",
        action="store_true",
        help="show debug level log messages."
    )
    _ = parser.add_argument(
        "--quiet", "-q",
        action="store_true",
        help="suppress info-level output.",
    )
    _ = parser.add_argument(
        "--state-file", "-s",
        default=None,
        help="write uninstalled file paths and their symlink mtimes to this JSON file.",
    )

    args, _ = parser.parse_known_args()
    args = cast(Arguments, cast(object, args))

    # Automatically enable verbose mode when dry_run is enabled
    if args.dry_run:
        args.verbose = True

    if args.verbose:
        logger.setLevel(logging.DEBUG)
    elif args.quiet:
        logger.setLevel(logging.WARNING)

    state: dict[str, float] | None = {} if args.state_file else None

    # Remove ~/dotfiles-v2 symlink
    remove_project_root_symlink(dry_run=args.dry_run)

    for module in args.modules:
        uninstall(module, dry_run=args.dry_run, state=state)

    if state is not None and args.state_file:
        Path(args.state_file).write_text(json.dumps(state))

    logger.info("Uninstallation Finishes!")

    return 0


if __name__ == "__main__":
    main()
