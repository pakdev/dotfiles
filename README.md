# Dotfiles

My personal configuration files managed with chezmoi using explicit symlinks.

## Contents

- **zsh**: Zsh shell configuration
- **git**: Git configuration
- **alacritty**: Alacritty terminal emulator
- **nvim**: Neovim (LazyVim) configuration
- **zellij**: Zellij terminal multiplexer
- **lazygit**: LazyGit TUI configuration
- **lazydocker**: LazyDocker TUI configuration
- **starship**: Starship prompt configuration
- **tmux**: Tmux configuration
- **direnv**: Directory-specific environment configuration
- **topgrade**: Update tooling configuration
- **cosmic**: COSMIC desktop configuration (Linux only)
- **opencode**: OpenCode configuration, agents, and prompts
- **herdr-app**: Herdr preferences, keybindings, custom layouts, themes, and mods

## Installation

1. Install chezmoi:
   ```bash
   brew install chezmoi       # macOS
   sudo pacman -S chezmoi    # Arch Linux
   ```

2. Clone this repository and initialize chezmoi:
   ```bash
   git clone <your-repo-url> ~/git/dotfiles
   chezmoi init --source ~/git/dotfiles
   ```

3. Preview and apply the configuration:
   ```bash
   chezmoi diff --no-pager
   chezmoi apply
   chezmoi verify
   ```

For an existing checkout, skip cloning. Initialization records its location, so
subsequent chezmoi commands do not need `--source`. Existing Stow links can stay;
chezmoi updates the managed links without moving their target files. Stop using
Stow for this checkout after migration.

The package directories remain unchanged. `.chezmoiroot` selects `chezmoi/`,
which contains the link mappings and platform rules rather than copies of the
configuration files. Most home-directory configs remain symlinks into this repo.

Mac credential settings are generated in `~/.config/git/macos.gitconfig` only on
macOS. They use the existing Git Credential Manager installation when present,
otherwise the macOS Keychain helper. Linux does not install this file; Git ignores
the missing include. COSMIC is managed only on Linux.

OpenCode's `tui.json` is generated from the shared config and enables the local
Orca status plugin only if its file exists. Edit the shared config in
`opencode/.config/opencode/tui.json`, then run `chezmoi apply`.

## Herdr app

The `herdr-app` package manages `~/.config/herdr-app/settings.json`, `keys.json`,
custom layouts and mods, themes, and the mods' helper scripts, shared sources, and licenses.
Herdr's shipped layouts and mods are excluded because the app replaces them on startup.
Generated type declarations and Python caches are ignored by Git.

On another machine, install Herdr and chezmoi, then quit Herdr before applying.
The mappings keep the app's root, layouts, and mods directories real, linking
only the managed contents so app-created files stay local.

If a managed path already contains different files, back them up outside
`~/.config/herdr-app` before applying. Do not force chezmoi to replace a real
directory containing local changes. After opening Herdr, select the Orca layout with:

```bash
herdr-app do layout.switch --name orca
```

Runtime state (`shared.json`, `data/`, `view.json`), telemetry, backups, and
machine-specific Mission Control bindings stay local. Spaces, terminal sessions,
credentials, and the separate Shepherdr service are not migrated by this package.

## Usage

- **Edit linked configs**: Edit the home-directory file or its target in this repo; both are the same file.
- **Apply mapping or template changes**: Run `chezmoi diff`, then `chezmoi apply`.
- **Update from the remote**: Run `chezmoi update` to pull and apply changes.
- **Add a config**: Place it in the appropriate package and add a `symlink_*.tmpl` mapping under `chezmoi/`. Use `{{ .chezmoi.workingTree }}` for the repository path.
- **Manage selected paths**: Pass their home-directory paths to `chezmoi apply`, for example `chezmoi apply ~/.config/nvim`.
- **Remove a managed link**: Remove its mapping and unlink the corresponding home-directory symlink; removing a mapping alone leaves the existing link in place.
- **Check migration rules**: Run `python3 tests/test_chezmoi.py` with chezmoi installed.

## Notes

- Explicit symlinks preserve file contents and executable permissions without depending on chezmoi's global symlink mode.
- Mac Git settings and OpenCode's TUI config are generated files; edit their source templates/configs, not the installed output.
- Existing uncommitted configuration changes are retained. Migration does not commit or push them.
