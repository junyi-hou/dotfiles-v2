import json
import subprocess

import pytest
import tomlkit

from scripts.merge import merge


def test_repeated_merge_preserves_original_and_unmanaged_keys(tmp_path):
    source = tmp_path / "source.json"
    target = tmp_path / ".claude.json"
    before = {"github": {"url": None, "other": True}, "session": 42}
    target.write_text(json.dumps(before))
    source.write_text('{"github":{"url":"one","headers":{"key":"token"}}}')
    merge(source, target)
    assert not target.is_symlink()
    backup = tmp_path / ".claude.json.backup"
    assert "session" not in backup.read_text()
    assert backup.stat().st_mode & 0o077 == 0
    source.write_text('{"github":{"url":"two"}}')
    merge(source, target)
    merge(source, target)
    assert json.loads(target.read_text()) == {"github": {"url": "two", "other": True}, "session": 42}
    merge(source, target, uninstall=True)
    assert json.loads(target.read_text()) == before
    assert not backup.exists()


def test_unmerge_preserves_external_changes(tmp_path):
    source = tmp_path / "source.json"
    target = tmp_path / ".claude.json"
    source.write_text('{"mcpServers":{"github":{"url":"managed","key":"remove"}}}')
    merge(source, target)
    target.write_text('{"mcpServers":{"github":{"url":"edited","key":"remove"},"new":{}}}')
    merge(source, target, uninstall=True)
    assert json.loads(target.read_text()) == {"mcpServers": {"github": {"url": "edited"}, "new": {}}}


def test_toml_round_trip(tmp_path):
    source = tmp_path / "source.toml"
    target = tmp_path / "config.toml"
    target.write_text('# keep\nmodel = "mine"\n[mcp_servers.github]\nurl = "old" # note\n')
    source.write_text('[mcp_servers.github]\nurl = "new"\nbearer_token_env_var = "TOKEN"\n')
    merge(source, target)
    merge(source, target)
    assert tomlkit.loads(target.read_text())["mcp_servers"]["github"]["url"] == "new"
    merge(source, target, uninstall=True)
    assert '# keep' in target.read_text()
    assert '# note' in target.read_text()
    assert tomlkit.loads(target.read_text())["mcp_servers"]["github"] == {"url": "old"}


@pytest.mark.parametrize("suffix,text", [("json", '{"a":{"b":1}}'), ("toml", "[a]\nb = 1")])
def test_new_file_is_removed(tmp_path, suffix, text):
    source = tmp_path / f"source.{suffix}"
    target = tmp_path / f"target.{suffix}"
    source.write_text(text)
    merge(source, target)
    merge(source, target)
    merge(source, target, uninstall=True)
    merge(source, target, uninstall=True)
    assert not target.exists()


@pytest.mark.parametrize("contents", ['{"unrelated":true}', "old config"])
def test_preserve_existing_backup(tmp_path, contents):
    source = tmp_path / "source.toml"
    target = tmp_path / "config.toml"
    backup = tmp_path / ".config.toml.backup"
    backup.write_text(contents)
    source.write_text("key = 1")
    for uninstall in (False, True):
        with pytest.raises(ValueError, match="not a merge backup"):
            merge(source, target, uninstall=uninstall)
        assert backup.read_text() == contents
        assert not target.exists()


@pytest.fixture
def conversion_repo(tmp_path, monkeypatch):
    import shutil
    from pathlib import Path

    repo = tmp_path / "repo"
    root = Path(__file__).resolve().parents[1]
    tool = repo / "modules/local/bin/dotfiles-merge-add"
    tool.parent.mkdir(parents=True)
    shutil.copy(root / tool.relative_to(repo), tool)
    (repo / "scripts").mkdir()
    for script in ("__init__.py", "_lib.py", "merge.py"):
        shutil.copy(root / "scripts" / script, repo / "scripts")
    manifest = repo / "merge-files.toml"
    manifest.write_text('# Usage instructions\nfiles = [\n    "claude.json",\n]\n')
    source = repo / "modules/settings.json"
    source.write_text('{"theme":"dark","managed":true}')
    other = repo / "modules/extra.toml"
    other.write_text("count = 1")
    target = tmp_path / ".settings.json"
    target.symlink_to(source)
    (tmp_path / ".extra.toml").symlink_to(other)
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.chdir(repo)
    subprocess.run(["git", "init", "-q"], check=True)
    subprocess.run(["git", "add", "."], check=True)
    subprocess.run(["git", "-c", "user.name=test", "-c", "user.email=test@example.org",
                    "commit", "-qm", "baseline"], check=True)
    return tool, manifest, source, target, other


def test_register_and_convert_installed_link(conversion_repo):
    tool, manifest, source, target, other = conversion_repo
    local = '{"theme":"light","external":"local"}'
    target.write_text(local)
    other.write_text("count = 2")
    subprocess.run(["git", "add", other], check=True)
    for _ in range(2):
        subprocess.run([tool, target, source, other], check=True)
    assert manifest.read_text().startswith("# Usage instructions\n")
    assert tomlkit.loads(manifest.read_text())["files"] == ["claude.json", "settings.json", "extra.toml"]
    subprocess.run(["git", "diff", "--exit-code", "HEAD", "--", "modules"], check=True)
    assert not target.is_symlink()
    assert target.read_text() == local
    assert (target.parent / ".extra.toml").read_text() == "count = 2"
    backup = target.with_name(".settings.json.backup")
    assert json.loads(backup.read_text())["installed"] == source.read_text()
    merge(source, target)
    assert json.loads(target.read_text()) == {"theme": "dark", "managed": True, "external": "local"}
    merge(source, target, uninstall=True)
    assert json.loads(target.read_text()) == json.loads(local)


def test_conversion_rejects_conflicting_index_before_changes(conversion_repo):
    tool, manifest, source, target, other = conversion_repo
    source.write_text('{"theme":"staged"}')
    subprocess.run(["git", "add", source], check=True)
    source.write_text('{"theme":"unstaged"}')
    result = subprocess.run([tool, other, target], capture_output=True, text=True)
    assert result.returncode != 0 and "separate staged changes" in result.stderr
    assert target.is_symlink() and (target.parent / ".extra.toml").is_symlink()
    assert source.read_text() == '{"theme":"unstaged"}'
    assert tomlkit.loads(manifest.read_text())["files"] == ["claude.json"]


def test_refuse_unrelated_link(tmp_path):
    source = tmp_path / "source.json"
    source.write_text("{}")
    target = tmp_path / "target.json"
    target.symlink_to(tmp_path / "elsewhere")
    with pytest.raises(ValueError, match="symlink"):
        merge(source, target)
    assert target.is_symlink()


def test_unmerge_immediately_after_conversion(conversion_repo):
    tool, _, source, target, _ = conversion_repo
    target.write_text('{"theme":"light","managed":true,"local":42}')
    subprocess.run([tool, target], check=True)
    merge(source, target, uninstall=True)
    assert json.loads(target.read_text()) == {"theme": "light", "local": 42}
    assert not target.with_name(".settings.json.backup").exists()


def test_conversion_preserves_existing_backup(conversion_repo):
    tool, manifest, source, target, _ = conversion_repo
    backup = target.with_name(".settings.json.backup")
    backup.write_text("previous file")
    source.write_text('{"theme":"local"}')
    result = subprocess.run([tool, target], capture_output=True, text=True)
    assert result.returncode != 0 and "backup already exists" in result.stderr
    assert target.is_symlink() and target.read_text() == '{"theme":"local"}'
    assert backup.read_text() == "previous file"
    assert tomlkit.loads(manifest.read_text())["files"] == ["claude.json"]


def test_hook_merge_preserves_other_commands(tmp_path):
    source = tmp_path / "hooks.json"
    target = tmp_path / "settings.json"

    def group(command):
        return {"hooks": [{"type": "command", "command": command}]}

    def settings(*commands):
        return json.dumps({"hooks": {"SessionStart": [group(c) for c in commands]}})

    source.write_text(settings("shared", "ponytail"))
    target.write_text(settings("first", "shared"))
    merge(source, target)
    merge(source, target)
    assert json.loads(target.read_text()) == json.loads(settings("first", "shared", "ponytail"))
    target.write_text(settings("first", "shared", "ponytail", "later"))
    merge(source, target, uninstall=True)
    assert json.loads(target.read_text()) == json.loads(settings("first", "shared", "later"))
