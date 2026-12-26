# Personal Dotfiles Repo

## Dependency Installation

### Mac OS

First install xcode:
```
xcode-select --install
```

Then install homebrew:
```
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
```

### Linux

Linux is supported by building Emacs 31 from source. Run `make build` to install.

## Install Configuration

Clone this repo:
```
git clone https://github.com/junyi-hou/dotfiles-v2 /path/to/repo
cd /path/to/repo/dotfiles-v2
make setup    # installs mise, the tools in mise.toml, and the dotfiles
make build    # this builds & installs emacs-mac
```

## Remote Development

Remote machines are set up via the `deploy` script, which clones the dotfiles repo:

```sh
deploy user@host [-p port]
```

After setup, connect via TRAMP in Emacs (`C-x C-f /ssh:user@host:/path`).

With additional `-b` flag, we will do `make build` + `make install` in the remote server as well:
```sh
deploy -b user@host [-p port]
```

Or use `-i` flag to install but do not build emacs:
```sh
deploy -i user@host [-p port]
```

With `--use-local-copy`, the local dotfiles directory is copied to the remote via `rsync` instead of cloning from GitHub:
```sh
deploy --use-local-copy user@host [-p port]
```


## Secrets

Secrets are stored in `env.json.enc` (a SOPS-encrypted JSON file, not checked into git) and managed via [sops](https://github.com/getsops/sops) with an age key at `~/.config/age/key`. Set `SOPS_AGE_KEY_FILE=~/.config/age/key` in your shell environment (done automatically via `modules/profile`).

A CLI tools are available on any machine with secrets deployed:

- `passage [key/path]` — print a secret value (or full JSON if no path given)

### Updating Secrets

Secrets can only be edited on the local machine. This is intentional: each remote machine holds its own re-encrypted copy of the secrets, so edits on a remote would diverge and never propagate back. The local machine is the single source of truth.

```
M-x sops-edit-secret
```

Decrypts into a scratch buffer. `C-c C-c` re-encrypts and saves; `C-c C-k` cancels. `sops-retrieve-secret` lets you pick a secret by path and copies it to the clipboard (cleared after 30s).

## Unified Window Movement

Use `Ctrl+hjkl` to move between Emacs panes and macOS windows.

### Key Bindings

| Keys | Action |
|---|---|
| `Control+h/j/k/l` | Focus window/pane left/down/up/right |
| `Cmd+Shift+h/j/k/l` | Move (reposition) the current window |

### Window navigation

Karabiner maps `Ctrl+hjkl` to `Alt+hjkl` in all apps except Emacs.
AeroSpace moves focus to the adjacent window and centers the pointer.

In Emacs, `windmove` selects the adjacent pane. If there is no adjacent
pane, Emacs calls `aerospace` when it is available in `PATH`.
