# My dotfiles

Personal Linux dotfiles, managed with a `Makefile`. Configs live in this repo and get **symlinked** into `$HOME` — once a target has been run, editing the tracked file here changes the live config immediately, no rebuild step needed.

Primarily built for Arch Linux (`make arch`), with legacy Fedora/Ubuntu targets kept around from earlier setups.

## Usage

```sh
make <target>      # symlink/install one piece of config
make all            # setup + arch + fish + kubectl + k3s + emacs + kitty + zellij + virt + newsboat + lite-xl
make pacman          # alias for `make all`
make clean           # remove the symlinks/binaries this Makefile created
```

This repo must live at `~/Workspace/Confs` — the `Makefile` hardcodes that path (`DIR_CONF`) to resolve the symlinks correctly.

### Targets

| Target | What it does |
|---|---|
| `setup` | Creates `~/bin`, `~/lib`, `~/Workspace`; symlinks `.gitconfig` |
| `arch` | Installs packages via `pacman`/`yay`, enables bluetooth, installs the pacman cache-cleaning hook |
| `fish` | Installs Fisher + symlinks fish config/functions/completions, sets fish as the default shell |
| `emacs` | Symlinks Emacs config and the Omarchy theme/font hook, installs and (re)starts the `emacs.service` user unit |
| `lite-xl` | Installs Lite XL, makes it Omarchy's default editor, symlinks its config, the Omarchy theme plugin and the Claude plugin, downloads pinned syntax and editing plugins plus LSP (with pyright, bash-language-server, shellcheck and marksman for Python, Bash and Markdown), and links the theme/font hook |
| `kitty` | Symlinks the kitty terminal config |
| `zellij` | Symlinks the zellij config |
| `newsboat` | Symlinks the Newsboat config, feed list and image scripts |
| `kubectl` | Downloads `kubectl` into `~/bin` |
| `k3s` | Installs k3s for local tests (no start on boot: `sudo systemctl start/stop k3s`; no traefik), opens its networks in ufw, writes `~/.kube/k3s.yaml` with context `k3s` |
| `go` | Downloads and extracts the latest Go release into `~/bin` |
| `flatpak` | Adds Flathub and installs a small set of Flatpak apps |
| `virt` | Installs QEMU/KVM + `virt-manager`, enables `libvirtd` |
| `krew-install` | Installs `krew` (kubectl plugin manager) |
| `clean` | Removes everything the targets above symlinked/installed |

There is no test suite or lint step; CI is limited to `.github/workflows/opencode.yml`.

## Layout

### `.config/`

- **`fish/`** — fish shell config (the default shell once `make fish` runs)
  - `config.fish` — PATH setup, `direnv`/`pyenv`/`kubectl` completion hooks, `KUBECONFIG` (`~/.kube/config` + `~/.kube/k3s.yaml`, switch with `kubectx`/`kubens`), small helper functions (`e` for emacsclient, `S`/`_` for sudo, `tempo`/`myip`/`sprunge`), env vars for containerd and libvirt
  - `functions/alias.fish` — extra shell functions (`tchau` to power off, `v` for vim, plus duplicates of a few helpers above)
  - `functions/mantainer_void.fish` — helper to sync a local `void-packages` checkout with upstream
  - `k9s.fish` — fish completion script for `k9s`
- **`kitty/`** — kitty terminal config (`kitty.conf`; FiraCode font, splits layout, custom mouse/scroll/window/tab keybindings). `kitty.conf.mod` is untracked/local-only and not managed by `make`.
- **`zellij/`** — zellij terminal multiplexer config (`config.kdl`). Patches just the default keybinds that collide with kitty's own OS-level shortcuts (`Ctrl+q`, `Ctrl+t`, `Alt+h`/`Alt+l`, `Ctrl+c`/`Ctrl+f` inside scroll/search/rename modes), leaving the rest of zellij's defaults untouched.
- **`newsboat/`** — [Newsboat](https://newsboat.org) feed reader, set up for Omarchy
  - `config` — colors from the terminal's ANSI palette (so it follows `omarchy theme set`), links open through `omarchy-launch-browser`, new items raise a desktop notification, vim-style keys. Macros (`,` then the letter): `,v` opens the link in mpv, `,y` copies it, `,i` opens the article's images in Omaview, `,p` shows the article with its images drawn in the terminal (needs `chafa`; scroll with the terminal's scrollback, any key goes back).
  - `urls` — the feed list, one per line: `URL "~Name" tag...`
  - `scripts/` — `launch` opens Newsboat in foot at font size 16 (`NEWSBOAT_FONT_SIZE` overrides it) or focuses the open window; `images-viewer` and `images-pager`, used by `,i` and `,p`. Images are downloaded to `$XDG_RUNTIME_DIR/newsboat-images` and dropped after an hour.
  - Launcher entry and the `Super + Shift + R` binding live outside this repo (`omarchy tui install`, `~/.config/hypr/bindings.lua`).
- **`lite-xl/`** — [Lite XL](https://lite-xl.com), a light, open source editor similar to Sublime Text
  - `init.lua` — 4-space soft tabs, 100-column ruler, trims trailing whitespace on save, hides build/venv folders, uses UI scale 1 (Omarchy's `GDK_SCALE=2` made it twice as big), sets up the Python, Bash and Markdown language servers, and adds `Ctrl+B` (toggle the tree) and `Alt+Z` (toggle word wrap). Keyboard shortcuts: [`.config/lite-xl/README.md`](.config/lite-xl/README.md).
  - `plugins/omarchy.lua` — takes its colors from `omarchy-theme-color` and its font from `omarchy font current`. It checks a stamp file every second and re-syncs when the file changes, so a running editor follows `omarchy theme set` / `omarchy font set`. Run `omarchy:sync` from the command palette to re-sync by hand.
  - `plugins/claude.lua` — Claude Code from the command palette, through `claude -p` (uses the Claude Code login, no API key). It works on the selection, or on the whole file when nothing is selected:
    - `claude:ask` (`Ctrl+Alt+A`), `claude:explain` (`Ctrl+Alt+X`) and `claude:review` (`Ctrl+Alt+V`) answer in a *Claude* panel on the right. They can read other project files (Read/Grep/Glob only).
    - `claude:edit` (`Ctrl+Alt+E`) rewrites the text following an instruction and replaces it in place, so `Ctrl+Z` undoes it. It gets no tools. If the file changed while Claude was answering, the result goes to the panel instead of being applied.
    - `claude:cancel` (`Ctrl+Alt+C`) stops a running request. `config.plugins.claude.model` picks the model.
- **`systemd/user/`** — `emacs.service`, a user unit that runs the Emacs daemon with the graphical session so `emacsclient` (see the `e` fish function) attaches instantly. The first start installs every package, so it can take a few minutes.
- **`omarchy/hooks/`** — linked into Omarchy's `theme-set.d` and `font-set.d` hooks: `emacs-sync` tells a running Emacs to re-read the Omarchy theme and font, and `lite-xl-sync` touches the stamp file that Lite XL checks.
- **`htop/`, `pipewire/`** — present for reference/backup only, **not** wired to any `make` target:
  - `htop/htoprc` — htop UI/meter layout
  - `pipewire/pipewire.conf.d/99-input-denoising.conf` — adds an RNNoise-based "Noise Canceling source" filter-chain (via `librnnoise_ladspa.so`) for mic denoising

### Terminal and tabs

foot is the default terminal (`omarchy default terminal foot`; not wired to `make`). foot has no tabs by design, so tabs come from Hyprland window groups, which work for any window and are bound by Omarchy out of the box:

| Keys | Action |
|---|---|
| `Super + G` | Turn the active window into a group (a tab bar appears on top), or ungroup it |
| `Super + Alt + ←/→/↑/↓` | Move the active window into the group in that direction |
| `Super + Alt + Tab` / `Super + Shift + Alt + Tab` | Next / previous tab in the group |
| `Super + Alt + 1…5` | Jump to tab 1–5 |
| `Super + Ctrl + ←/→` | Move focus between tabs |
| `Super + Alt + G` | Take the active window out of its group |

`omarchy menu keybindings --print | grep -i group` lists the current bindings.

### Keyboard lighting (X-Bows)

The X-Bows ergonomic keyboard (USB `320f:5055`, Evision controller) handles its RGB lighting in its own firmware. Linux has no backlight device for it and nothing in this repo touches it, so the lighting is set with the keyboard's `Fn` shortcuts. These are the X-Bows Lite shortcuts, taken from [Keyceo's review](https://www.keyceo.com/a-comfortable-support-convenient-typing-x-bows-lite-ergonomic-mechanical-keyboar.html):

| Keys | Action |
|---|---|
| `Fn + \` | Next lighting effect (16 in all) |
| `Fn + ↑` / `Fn + ↓` | Brightness up / down |
| `Fn + ←` / `Fn + →` | Effect speed |

The X-Bows Knight shortcuts (`Fn + Tab`, `Fn + Q/W/E/A/S/D`) do not work on this keyboard: the Knight runs QMK firmware, and this one has an Evision controller.

### Other top-level paths

- **`.emacs.d/`** — Emacs config (`package.el` + `use-package`): `init.el`, `early-init.el`, `lisp/omarchy.el`. Guia completo com atalhos em [`.emacs.d/README.md`](.emacs.d/README.md)
  - **Omarchy** — `lisp/omarchy.el` builds the `omarchy` theme from `omarchy-theme-color` and takes the font from `omarchy-font-current`, so Emacs follows `omarchy theme set` / `omarchy font set` live. Without Omarchy it falls back to `modus-vivendi`.
  - **Claude** — `C-c c` opens the [claude-code-ide](https://github.com/manzaltu/claude-code-ide.el) menu (Claude Code CLI in vterm, with Emacs as its IDE: selection, diagnostics, ediff for proposed edits, xref/imenu/tree-sitter tools). `C-c a` is the [gptel](https://github.com/karthink/gptel) prefix for Claude through the API (`ANTHROPIC_API_KEY` or an `api.anthropic.com` entry in `~/.authinfo.gpg`).
  - **Editing** — vertico/orderless/consult/embark/corfu for completion, eglot + flymake for the language servers installed by `make arch`, magit, treemacs (`F8`), vterm (`C-c t`).
- **`.gitconfig`** — personal git config (contains email/proxy settings; not for reuse elsewhere)
- **`etc/`** — system configs symlinked to `/etc/` by `make arch` (pacman hooks, PackageKit, pulse, crontab)
- **`dnf/`** — legacy Fedora `dnf` config
- **`gnome.sh`** — one-off GNOME `gsettings`/extension setup script, run manually (not wired into `make`)
- **`olds/`** — deprecated (zsh, vim, X11, old `setup.sh`); not maintained
- **`setup.sh`** — stale Fedora-only bootstrap script; prefer the `Makefile` targets instead
