"""Merge selected dotfiles and record only the values needed to undo the merge."""

import json
from pathlib import Path
from tempfile import NamedTemporaryFile

import tomlkit

from ._lib import MERGE_FILES, get_backup_path, get_target_path, git_root


def write(path, text):
    if not path.is_symlink() and path.exists() and path.read_text() == text:
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    with NamedTemporaryFile("w", dir=path.parent, delete=False) as tmp:
        tmp.write(text)
    Path(tmp.name).replace(path)


def snapshot(backup, existed, installed, original):
    state = {
        "dotfiles-merge": 1,
        "existed": existed,
        "installed": installed,
        "original": original,
    }
    write(backup, json.dumps(state))


def apply(current, desired, *, hooks=False):
    original = {}
    for key, value in desired.items():
        if isinstance(value, dict) and isinstance(current.get(key), dict):
            original[key] = apply(current[key], value, hooks=key == "hooks")
        elif hooks and isinstance(value, list) and isinstance(current.get(key), list):
            original[key] = current[key].copy()
            for entry in value:
                if entry not in current[key]:
                    current[key].append(entry)
        else:
            if key in current:
                original[key] = current[key]
            current[key] = value
    return original


def restore(current, installed, original, *, hooks=False):
    for key, value in installed.items():
        if key not in current:
            continue
        if isinstance(value, dict) and isinstance(current[key], dict):
            previous = original.get(key)
            restore(current[key], value, previous if isinstance(previous, dict) else {}, hooks=key == "hooks")
            if current[key] or isinstance(original.get(key), dict):
                continue
        elif hooks and isinstance(value, list) and isinstance(current[key], list):
            previous = original.get(key, [])
            for entry in value:
                if entry not in previous and entry in current[key]:
                    current[key].remove(entry)
            if current[key] or key in original:
                continue
        elif current[key] != value or type(current[key]) is not type(value):
            continue
        if key in original:
            current[key] = original[key]
        else:
            del current[key]


def merge(source: Path, target: Path, *, uninstall=False):
    backup = get_backup_path(target)
    if backup.is_symlink():
        raise ValueError(f"Refusing to use a symlink as a backup: {backup}")
    if uninstall and not backup.exists():
        return
    # Replace only the file-level link created by the old installer.
    own_link = target.is_symlink() and target.resolve() == source.resolve()
    if target.parent.is_symlink() or target.parent.resolve() / target.name == source.resolve() or (
        target.is_symlink() and (uninstall or not own_link)
    ):
        raise ValueError(f"Refusing to merge through a symlink: {target}")

    codec = tomlkit if target.suffix == ".toml" else json
    existed = target.exists() and not own_link
    current = codec.loads(target.read_text()) if existed else {}
    if backup.exists():
        try:
            state = json.loads(backup.read_text())
        except (UnicodeDecodeError, json.JSONDecodeError):
            state = None
        if not isinstance(state, dict) or state.get("dotfiles-merge") != 1:
            raise ValueError(f"Existing backup is not a merge backup: {backup}")
        existed = state["existed"]
        restore(current, codec.loads(state["installed"]), codec.loads(state["original"]))

    if not uninstall:
        installed = source.read_text()
        original = apply(current, codec.loads(installed))
        snapshot(backup, existed, installed, codec.dumps(original))

    if uninstall and not existed and not current:
        target.unlink(missing_ok=True)
    elif not uninstall or target.exists():
        write(target, json.dumps(current, indent=2) + "\n" if codec is json else tomlkit.dumps(current))
    if uninstall:
        backup.unlink()


def run(*, uninstall=False):
    root = git_root(__file__) / "modules"
    for path in MERGE_FILES:
        merge(root / path, get_target_path(path), uninstall=uninstall)


if __name__ == "__main__":
    run()
