# Dotfiles

My personal configuration files managed with chezmoi using explicit symlinks.

## Contents

- **zsh**: Zsh shell configuration
- **git**: Git configuration
- **alacritty**: Alacritty terminal emulator
- **ghostty**: Ghostty terminal emulator
- **nvim**: Neovim (LazyVim) configuration
- **zellij**: Zellij terminal multiplexer
- **lazygit**: LazyGit TUI configuration
- **lazydocker**: LazyDocker TUI configuration
- **starship**: Starship prompt configuration
- **tmux**: Tmux configuration
- **direnv**: Directory-specific environment configuration
- **topgrade**: Update tooling configuration
- **opencode**: OpenCode configuration, agents, and prompts
- **herdr-app**: Herdr preferences, keybindings, custom layouts, themes, and mods
- **cosmic**: Dark violet COSMIC theme, always-visible translucent panel/dock, nebula wallpaper, and FiraCode Nerd Font terminal palette
- **niri**: Niri scrollable-tiling Wayland compositor configuration (with `swaybg` overview backdrop)
- **waybar**: Waybar status bar configuration and styling for Niri
- **wpaperd**: Wallpaper daemon configuration for rotating workspace backgrounds
- **fuzzel**: Fuzzel application launcher configuration
- **swaylock**: Swaylock screen locker configuration and `~/.local/bin/lock-screen` helper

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

### Windows

Requires Windows PowerShell 5.1 or newer, [WinGet/App Installer](https://learn.microsoft.com/windows/package-manager/winget/), and Windows Developer Mode (or an elevated shell) for native symlinks. Clone or download this repository, keep it in a permanent location, then run from its directory:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\install-windows.ps1
```

The script checks that tools actually run, so broken shims and Windows Store execution aliases do not count as installed tools. Missing tools are installed with WinGet; existing usable tools are kept, not upgraded. Installers may request elevation. Run the script as the account receiving the dotfiles: elevating under different credentials changes the profile and user environment it targets.

| Configuration | Tools installed when missing | WinGet IDs |
| --- | --- | --- |
| All packages | Git for Windows (bundled Perl for Stow) | `Git.Git` |
| Git / LazyGit | Delta, Difftastic | `dandavison.delta`, `Wilfred.difftastic` |
| Neovim | Neovim, Python 3.13, ripgrep, fd, GCC and bundled GNU Make | `Neovim.Neovim`, `Python.Python.3.13`, `BurntSushi.ripgrep.MSVC`, `sharkdp.fd`, `BrechtSanders.WinLibs.POSIX.UCRT` |
| Starship | Starship | `Starship.Starship` |
| Alacritty | Alacritty | `Alacritty.Alacritty` |
| LazyGit | LazyGit | `JesseDuffield.lazygit` |
| LazyDocker | LazyDocker | `JesseDuffield.Lazydocker` |

GNU Stow itself is not available in WinGet. The script downloads [GNU Stow 2.4.1 from CPAN](https://metacpan.org/dist/Stow), verifies its pinned SHA-256 checksum, and runs it with Git for Windows' Perl. It installs a `stow.cmd` launcher under `%LOCALAPPDATA%\Programs\GNUStow`, using `MSYS=winsymlinks:nativestrict` to create real Windows symlinks rather than copies. WinGet's Winstow is a different implementation, not a fully compatible GNU Stow port.

WinLibs supplies GNU Make as `mingw32-make.exe`. If `make` is missing or unusable, the script creates a native `make.exe` symlink under `%LOCALAPPDATA%\Programs\Dotfiles\bin` and adds that directory to your user PATH; no separate Make installer is needed.

By default, the script links `git`, `nvim`, `starship`, `alacritty`, `lazygit`, `lazydocker`, and `zellij` into your Windows profile. Existing conflicting files, directories, and links are moved to adjacent `.pre-stow-<timestamp>-<id>` backups; configurations are never adopted into the repository. Correct existing links are left in place, so the script can be rerun. A pre-existing `.config` must be a real directory, not a file or link.

It persists `XDG_CONFIG_HOME` to `<target>\.config` and adds working tool directories and the Stow launcher to your user PATH. Open a new terminal afterward. It verifies native symlinks and checks Neovim/LazyGit config discovery without starting Neovim's plugin installer.

Options, when invoking from PowerShell:

```powershell
# Only selected packages and their tool dependencies.
.\install-windows.ps1 -Packages git,nvim,lazygit

# Link configs without installing missing tools (Git/Perl and GNU Stow must already exist).
.\install-windows.ps1 -SkipToolInstall

# Read-only preview: checks tools and reports collisions; requires installed Git/Perl and Stow.
# Conflicts produce an error in preview; the normal run backs them up.
.\install-windows.ps1 -Preview

# Alternate link target; XDG_CONFIG_HOME will also point into this target.
.\install-windows.ps1 -Target 'D:\Home'
```

After installation, run normal Stow maintenance commands from this repository:

```powershell
stow -R nvim
stow -D nvim
```

Windows limitations:

- **Git:** This repository sets a personal name/email and external diff tools. Previous credential helpers remain in the backup, not the active configuration. Review `git/.gitconfig` before applying it on another account; omit `git` with `-Packages` if you want to keep your current Git settings.
- **Zellij, Zsh, tmux:** These are not native Windows applications. Only Zellij's configuration is linked by this script; use the Unix tools inside WSL with that environment's own home directory and Stow installation.
- **Alacritty:** Its WinGet MSI installer may require administrator approval. The configuration imports an Omarchy theme and expects CaskaydiaMono Nerd Font. Those resources are not installed by this script.
- **LazyGit:** Its Ghostty/Zsh worktree shortcut is Unix-specific.
- **LazyDocker:** A Docker engine must be configured separately; this script does not install Docker Desktop or enable WSL.
- **Neovim:** Plugins install on first normal launch. Language servers, SDKs, and plugin-specific Python libraries may have additional requirements beyond the core tools installed here.
- **Starship:** Installing the tool/config does not modify your PowerShell profile. Add `Invoke-Expression (&starship init powershell)` to `$PROFILE` if you want it enabled there.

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

## COSMIC appearance

Apply the `cosmic` mapping with chezmoi on Linux, then apply the native theme preset:

```bash
cosmic-settings appearance import "$HOME/git/dotfiles/cosmic/violet.ron"
```

The panel and floating dock never auto-hide and reserve space for windows. The
wallpaper uses the Orion nebula image supplied by `cosmic-wallpapers`; COSMIC
Terminal uses the installed `FiraCode Nerd Font` and the `Space Station` palette.
The preset changes COSMIC settings only, not GNOME themes or extensions.

## Notes

- Explicit symlinks preserve file contents and executable permissions without depending on chezmoi's global symlink mode.
- Mac Git settings and OpenCode's TUI config are generated files; edit their source templates/configs, not the installed output.
- Existing uncommitted configuration changes are retained. Migration does not commit or push them.
