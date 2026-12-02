# Dotfiles

My personal configuration files managed with GNU Stow.

## Contents

- **zsh**: Zsh shell configuration
- **git**: Git configuration
- **alacritty**: Alacritty terminal emulator
- **nvim**: Neovim (LazyVim) configuration
- **zellij**: Zellij terminal multiplexer
- **lazygit**: LazyGit TUI configuration
- **lazydocker**: LazyDocker TUI configuration
- **starship**: Starship prompt configuration
- **herdr-app**: Herdr preferences, keybindings, custom layouts, themes, and mods

## Installation

1. Clone this repository:
   ```bash
   git clone <your-repo-url> ~/dotfiles
   ```

2. Install GNU Stow:
   ```bash
   sudo pacman -S stow
   ```

3. Stow the packages you want:
   ```bash
   cd ~/dotfiles
   stow zsh git alacritty nvim zellij lazygit lazydocker starship
   ```

   Or stow individual packages:
   ```bash
   stow zsh
   stow nvim
   # etc...
   ```

## Herdr app

The `herdr-app` package manages `~/.config/herdr-app/settings.json`, `keys.json`,
custom layouts and mods, themes, and the mods' helper scripts, shared sources, and licenses.
Herdr's shipped layouts and mods are excluded because the app replaces them on startup.
Generated type declarations and Python caches are ignored by Git.

On another machine, install Herdr and GNU Stow (`brew install stow` on macOS),
quit Herdr, then run these commands from this repository. Keep the app's root,
layouts, and mods directories real so runtime files and shipped content stay local:

```bash
mkdir -p ~/.config/herdr-app/layouts ~/.config/herdr-app/mods
stow herdr-app
```

If Stow reports conflicts, back up the conflicting files or custom mod folders
outside `~/.config/herdr-app` before retrying; do not use `--adopt` to overwrite
this package. After opening Herdr, select the Orca layout with:

```bash
herdr-app do layout.switch --name orca
```

Runtime state (`shared.json`, `data/`, `view.json`), telemetry, backups, and
machine-specific Mission Control bindings stay local. Spaces, terminal sessions,
credentials, and the separate Shepherdr service are not migrated by this package.

## Usage

- **Add new configs**: Move the file/directory to the appropriate package folder, then run `stow <package>`
- **Remove symlinks**: `stow -D <package>`
- **Restow (refresh)**: `stow -R <package>`

## Notes

- Symlinks point from your home directory back to this dotfiles directory
- Any changes made to the actual config files are automatically tracked since they're in the git repo
