# Linux shell and terminal setup

A practical setup for **zsh + Oh My Zsh + tmux + Kitty or Alacritty**, with
portable environment variables and terminal Emacs support. Commands target a
normal Linux user account; use `sudo` only for system packages and system locale
configuration. Install a GUI terminal on the desktop that displays it, and
install zsh/tmux on every remote host where you use them.

## Contents

1. [Choose the components](#1-choose-the-components)
2. [Install packages](#2-install-packages)
3. [Back up and place configuration files](#3-back-up-and-place-configuration-files)
4. [Understand shell startup and environment variables](#4-understand-shell-startup-and-environment-variables)
5. [Configure zsh and Oh My Zsh](#5-configure-zsh-and-oh-my-zsh)
6. [Configure tmux and session persistence](#6-configure-tmux-and-session-persistence)
7. [Configure Kitty](#7-configure-kitty)
8. [Configure Alacritty](#8-configure-alacritty)
9. [SSH, colors, clipboard, and extended keys](#9-ssh-colors-clipboard-and-extended-keys)
10. [Fonts, desktop sessions, and Emacs](#10-fonts-desktop-sessions-and-emacs)
11. [Verify and troubleshoot](#11-verify-and-troubleshoot)
12. [Maintenance and references](#12-maintenance-and-references)

## 1. Choose the components

| Component | Purpose | Where it runs |
| --- | --- | --- |
| zsh | Command execution, completion, history, aliases | Local and remote machines |
| Oh My Zsh | zsh configuration framework and plugins | Each machine running zsh |
| tmux | Persistent sessions, windows, panes, scrollback | Usually the remote host; local use is optional |
| Kitty | GPU terminal with tabs, panes, SSH helpers | Linux graphical desktop |
| Alacritty | GPU terminal; use tmux for portable tabs/panes | Linux graphical desktop |
| fzf | Fuzzy history/file selection | Each shell host |
| zoxide | Directory jumping ranked by visit frequency and recency | Each shell host |
| ripgrep / fd | Fast content/file search | Each shell host |
| Fontconfig + fonts | Font selection and Chinese fallback | Graphical desktop |
| wl-clipboard / xclip | Local clipboard access | Wayland / X11 desktop respectively |

A typical remote workflow is:

```text
Linux desktop: Kitty or Alacritty
  -> SSH
    -> remote Linux: zsh -> tmux -> shell / Emacs
```

Kitty/Alacritty choose the font and translate physical keys. tmux manages the
session and forwards terminal capabilities. zsh configures the command line.
OSC 52 lets remote programs write to the clipboard of the local terminal.

## 2. Install packages

### 2.1 Distribution packages

Choose **one** distribution block. Package availability and terminal versions
depend on the distribution release; check the package manager if a name is
unavailable. A server without a graphical desktop needs only the shell tools.

**Ubuntu / Debian — shell and remote-host tools:**

```sh
sudo apt update
sudo apt install zsh tmux git curl ca-certificates fzf ripgrep fd-find locales ncurses-bin
```

**Ubuntu / Debian — graphical desktop additions:**

```sh
sudo apt install kitty alacritty fontconfig fonts-dejavu-core fonts-noto-cjk
sudo apt install wl-clipboard xclip
```

On older releases, Alacritty may be absent or too old for the examples below.
Use a supported distribution package or the upstream installation instructions.
On Debian/Ubuntu, `fd-find` commonly installs the executable as `fdfind`.

**Fedora:**

```sh
sudo dnf install zsh tmux git curl ca-certificates fzf ripgrep fd-find ncurses
sudo dnf install zoxide
sudo dnf install kitty alacritty fontconfig dejavu-sans-mono-fonts google-noto-sans-cjk-fonts
sudo dnf install wl-clipboard xclip
```

**Arch Linux:**

```sh
sudo pacman -Syu
sudo pacman -S zsh tmux git curl ca-certificates fzf ripgrep fd ncurses
sudo pacman -S zoxide
sudo pacman -S kitty alacritty fontconfig ttf-dejavu noto-fonts-cjk wl-clipboard xclip
```

Use tmux **3.2 or newer** for `terminal-features` and `extended-keys` in this
guide. Use a recent Alacritty for `[general]` and `[terminal].shell`; older
versions place some settings elsewhere or use YAML. Consult the installed
version's manual before copying a configuration.

```sh
zsh --version
tmux -V
fzf --version
kitty --version
alacritty --version
```

### 2.2 UTF-8 locale

List the installed locales first:

```sh
locale -a
locale
```

Choose an available UTF-8 locale. `C.UTF-8` is a useful neutral default on systems
that provide it; choose `en_US.UTF-8` or `zh_CN.UTF-8` if preferred.
On Debian/Ubuntu, generate a missing locale interactively:

```sh
sudo dpkg-reconfigure locales
```

On Fedora, install `glibc-langpack-en` or `glibc-langpack-zh` when needed. On Arch,
enable the desired entry in `/etc/locale.gen`, then run `sudo locale-gen`.

Set `LANG` in your profile. Leave `LC_ALL` unset for normal use: it overrides
`LANG` and every `LC_*` category. Use `LC_ALL=C command` only when a particular
command needs predictable sorting/output. Locale generation and Chinese font
installation solve different problems.

## 3. Back up and place configuration files

The files in this directory are references, including older macOS settings.
Use the Linux examples below as a baseline and selectively migrate preferences.

| Repository reference | Linux destination | Required adaptation |
| --- | --- | --- |
| [`_profile`](_profile) | `~/.profile` | Remove `/Users/...`, Homebrew paths, duplicate GOPATH, and unguarded initializers |
| [`_zshrc`](_zshrc) | `~/.zshrc` | Install its plugins; move `.profile` loading to `.zprofile`; load fzf once |
| [`_tmux.conf`](_tmux.conf) | `~/.tmux.conf` | Install TPM; check tmux version and terminal capabilities |
| [`kitty.conf`](kitty.conf) | `~/.config/kitty/kitty.conf` | Replace Menlo and macOS shortcuts; deploy the referenced session file |
| [`alacritty.session`](alacritty.session) | `~/.config/kitty/alacritty.session` | This is a **Kitty session file**, despite its name |
| [`alacritty.toml`](alacritty.toml) | `~/.config/alacritty/alacritty.toml` | Replace Menlo/macOS bindings; check supported options/actions |
| [`_bashrc`](_bashrc) | `~/.bashrc` | Keep Bash-only prompts/hooks out of zsh and `.profile` |
| [`wezterm.lua`](wezterm.lua) | `~/.config/wezterm/wezterm.lua` | Optional alternative; replace Menlo/PingFang and CMD bindings |
| [`config.ghostty`](config.ghostty) | `~/.config/ghostty/config` | Optional alternative; check installed-version syntax and Linux shortcuts |
| [`ubuntu.Xresources`](ubuntu.Xresources) | `~/.Xresources` | Historical X11 Emacs settings, including Emacs24 entries |
| [`emacsclient.desktop`](emacsclient.desktop) | `~/.local/share/applications/emacsclient.desktop` | Replace historical Emacs24 executable/icon references |

Before editing existing files, create a backup from your current shell:

```sh
setup_backup="$HOME/.config-backups/terminal-$(date +%Y%m%d-%H%M%S)"
mkdir -p "$setup_backup"
for setup_file in .profile .zprofile .zshrc .zshenv .bashrc .tmux.conf; do
    if [ -e "$HOME/$setup_file" ]; then
        cp -a "$HOME/$setup_file" "$setup_backup/"
    fi
done
for setup_dir in kitty alacritty; do
    if [ -d "$HOME/.config/$setup_dir" ]; then
        cp -a "$HOME/.config/$setup_dir" "$setup_backup/"
    fi
done
mkdir -p "$HOME/.config/kitty" "$HOME/.config/alacritty" "$HOME/.local/bin"
```

Edit files at the destinations shown above. Copying preserves independent
machine settings; symlinks make later repository edits immediately affect the
live configuration. Use symlinks only after adapting the source to that machine.

## 4. Understand shell startup and environment variables

### 4.1 Which file is loaded?

The normal zsh user-file order is:

```text
Every zsh:          ~/.zshenv
Login zsh:         ~/.zprofile
Interactive zsh:   ~/.zshrc
Login zsh:         ~/.zlogin
Login shell exit:  ~/.zlogout
```

System files run before their corresponding user files. Their locations vary
(for example `/etc/zsh/zshrc` on Debian). If `ZDOTDIR` is set, zsh uses that
directory for its user startup files. Options such as `RCS` can suppress loading.

| Launch | Login? | Interactive? | Normal user files |
| --- | --- | --- | --- |
| `zsh` from a terminal | No | Yes | `.zshenv`, `.zshrc` |
| `zsh -l` from a terminal | Yes | Yes | `.zshenv`, `.zprofile`, `.zshrc`, `.zlogin` |
| `zsh -c 'command'` | No | No | `.zshenv` |
| Normal SSH login with zsh as account shell | Yes | Yes | Login + interactive files |
| `ssh host command` with zsh as account shell | Usually no | No | Usually `.zshenv`; server configuration may differ |

**zsh does not automatically read `~/.profile`.** Bash login shells read the
first available file among `.bash_profile`, `.bash_login`, and `.profile`; an
interactive non-login Bash reads `.bashrc`. Desktop session managers differ in
how they import the login environment.

### 4.2 Portable `~/.profile`

Keep this file compatible with POSIX `sh`: use `.` instead of `source`, `[ ... ]`
instead of `[[ ... ]]`, and no zsh arrays. Preserve useful distribution-provided
content, and merge the following environment settings into it:

```sh
# Select a locale that exists on this machine.
export LANG=C.UTF-8

# Prepend user tools without duplicating PATH entries on repeated sourcing.
case ":$PATH:" in
    *":$HOME/.local/bin:"*) ;;
    *) PATH="$HOME/.local/bin:$PATH" ;;
esac
case ":$PATH:" in
    *":$HOME/local/bin:"*) ;;
    *) PATH="$HOME/local/bin:$PATH" ;;
esac
export PATH

# Optional: set one GOPATH if your workflow needs a custom workspace.
# export GOPATH="$HOME/repository/private/go_path"
# case ":$PATH:" in
#     *":$GOPATH/bin:"*) ;;
#     *) PATH="$GOPATH/bin:$PATH" ;;
# esac
# export PATH

# Pick an installed editor; change this to your preferred command.
export EDITOR=vim
export VISUAL="$EDITOR"
```

Go modules do not require a custom GOPATH. Without an override, Go normally uses
`$HOME/go`; add its `bin` directory if you install tools there. If `GOBIN` is set,
add that directory instead. Determine the actual locations with `go env GOPATH
GOBIN`. Avoid setting GOPATH several times in different startup files.

Do not put aliases, completion, fzf, prompts, `stty`, tmux auto-attach, or output
in `.profile`. Add Java/Go version-manager initialization only to the startup
file recommended by that manager, and guard optional commands/files.

### 4.3 Bridge zsh login to `.profile`

Put this in `~/.zprofile`:

```sh
# Import the portable login environment once per login shell.
if [ -r "$HOME/.profile" ]; then
    . "$HOME/.profile"
fi
```

Use a login shell in the terminal examples below. Nested interactive zsh shells
inherit the environment and read `.zshrc`, without repeatedly running `.profile`.
Keep `.zshenv` empty unless noninteractive zsh genuinely needs a setting; every
script pays for its contents. Remote commands, cron jobs, and systemd services
should use explicit paths or an explicit environment rather than depend on
interactive initialization. `.profile` must not source `.zshrc` or `.zprofile`.

## 5. Configure zsh and Oh My Zsh

### 5.1 Install the framework and plugins

The repository uses `~/repository/public/oh-my-zsh`. The following commands
match that layout; run each clone only if its destination does not exist:

```sh
mkdir -p "$HOME/repository/public"
git clone https://github.com/ohmyzsh/ohmyzsh.git "$HOME/repository/public/oh-my-zsh"

git clone https://github.com/zsh-users/zsh-autosuggestions.git \
    "$HOME/repository/public/oh-my-zsh/custom/plugins/zsh-autosuggestions"
git clone https://github.com/zdharma-continuum/fast-syntax-highlighting.git \
    "$HOME/repository/public/oh-my-zsh/custom/plugins/fast-syntax-highlighting"
```

`git`, `z`, and `fzf` are bundled Oh My Zsh plugins. This guide uses zoxide
instead of the bundled `z` plugin. Autosuggestions and syntax
highlighting are separate repositories. Installing the framework does not
install those external plugins or the `fzf` executable.

### 5.2 Baseline `~/.zshrc`

```zsh
export ZSH="$HOME/repository/public/oh-my-zsh"
ZSH_THEME="robbyrussell"
zstyle ':omz:update' mode reminder

HISTFILE="$HOME/.zsh_history"
HISTSIZE=50000
SAVEHIST=50000
setopt HIST_IGNORE_ALL_DUPS HIST_REDUCE_BLANKS SHARE_HISTORY

# Oh My Zsh initializes completion; do not run compinit a second time.
plugins=(git fzf zsh-autosuggestions fast-syntax-highlighting)
source "$ZSH/oh-my-zsh.sh"

# GNU ls colors; CLICOLOR/LSCOLORS are primarily BSD/macOS conventions.
if command -v dircolors >/dev/null 2>&1; then
    eval "$(dircolors -b)"
    alias ls='ls --color=auto'
fi
alias ll='ls -alh'

# Debian/Ubuntu package name compatibility.
if ! command -v fd >/dev/null 2>&1 && command -v fdfind >/dev/null 2>&1; then
    alias fd=fdfind
fi

# Initialize after Oh My Zsh has called compinit, at the end of .zshrc.
if command -v zoxide >/dev/null 2>&1; then
    eval "$(zoxide init zsh)"
fi
```

`SHARE_HISTORY` merges history across concurrent shells. Remove that option if
you prefer independent histories. Choose a different bundled theme through
`ZSH_THEME`; Nerd Fonts are needed only for themes/tools that use those glyphs.

The `fzf` plugin loads available shell integration. Do not also source
`~/.fzf.zsh` or run `eval "$(fzf --zsh)"`. If you do not use Oh My Zsh's fzf
plugin, recent fzf supports the latter command; older packages ship integration
files instead. Choose one initialization method supported by your version.

| Feature | Default interaction |
| --- | --- |
| zsh completion | `Tab` |
| fzf history | `Ctrl-r` |
| fzf file insertion | `Ctrl-t` |
| fzf directory selection | `Alt-c` |
| Autosuggestion | Right arrow accepts the suggestion |
| zoxide directory jump | `z directory-fragment` after visiting directories |
| zoxide interactive jump | `zi directory-fragment`, using fzf |

The reference `_zshrc` also enables `zsh-autocomplete`. It is optional and
changes completion widgets and key bindings. Start with the baseline above;
if needed, install it from `https://github.com/marlonrichert/zsh-autocomplete`
into `$ZSH/custom/plugins/zsh-autocomplete`, then follow its current upstream
integration instructions. Verify interactions with fzf/autosuggestions rather
than assuming all completion plugins can be combined unchanged.

### 5.3 Make zsh the account shell

```sh
command -v zsh
cat /etc/shells
chsh -s "$(command -v zsh)"
```

The executable must be listed in `/etc/shells`. Log out and back in after
changing the account shell. Managed accounts may disallow `chsh`; you can still
configure Kitty/Alacritty to launch zsh explicitly. `$SHELL` reports the inherited
account-shell setting, so it may remain stale in the current session.

For a broken configuration, run `zsh -f` to skip normal user initialization,
then repair `.zshrc`. A noisy system `.zshenv` can still affect this recovery.

### 5.4 fzf: installation, integration, and search settings

The distribution commands in section 2 install fzf. Check `fzf --version`:
current zoxide requires **fzf 0.51.0 or newer** for interactive selection. Older
distribution packages may still work for ordinary fzf searches but fail with
`zi`. If needed, install upstream fzf in your home directory, without sudo:

```sh
# Run the clone only if ~/.fzf does not already exist.
git clone --depth 1 https://github.com/junegunn/fzf.git "$HOME/.fzf"
"$HOME/.fzf/install" --bin
```

`--bin` installs the binary without modifying your shell configuration. Add
`$HOME/.fzf/bin` to PATH **before** loading Oh My Zsh in `.zshrc` if you want
this version to take precedence over the distribution package. Confirm the
selected executable with `command -v fzf` and `fzf --version`.

Choose one shell-integration method:

| Shell setup | Initialization |
| --- | --- |
| Baseline Oh My Zsh setup | Keep `fzf` in `plugins`; it locates the integration |
| zsh without the fzf plugin, recent fzf | `source <(fzf --zsh)` after completion initialization |
| Older fzf without `--zsh` | Source the package's `completion.zsh` and `key-bindings.zsh` once, using its documented paths |

Do not combine these methods. Put optional fzf settings **before** the chosen
initialization (before `source "$ZSH/oh-my-zsh.sh"` in the baseline):

```zsh
export FZF_DEFAULT_OPTS='--height=40% --layout=reverse --border'

# Use an executable name, not an alias: fzf runs these commands in a subprocess.
if command -v fd >/dev/null 2>&1; then
    export FZF_DEFAULT_COMMAND='fd --type f --hidden --exclude .git'
    export FZF_ALT_C_COMMAND='fd --type d --hidden --exclude .git'
elif command -v fdfind >/dev/null 2>&1; then
    export FZF_DEFAULT_COMMAND='fdfind --type f --hidden --exclude .git'
    export FZF_ALT_C_COMMAND='fdfind --type d --hidden --exclude .git'
fi
if [[ -n ${FZF_DEFAULT_COMMAND:-} ]]; then
    export FZF_CTRL_T_COMMAND="$FZF_DEFAULT_COMMAND"
fi
```

These fd commands include hidden entries, exclude `.git`, and still respect
ignore files such as `.gitignore`. Add `--no-ignore` only if you intentionally
need ignored files. `FZF_DEFAULT_COMMAND` supplies candidates when standalone
fzf has no piped input; Ctrl+t and Alt+c use their own variables. Ctrl+r searches
shell history and does not use the file-search command.

Examples:

```sh
# Select a file path from the current directory tree.
fzf

# Select a matching line; ripgrep supplies candidates and fzf filters them.
rg --line-number --no-heading 'TODO' . | fzf
```

In the picker, type to filter, use arrows/Ctrl+j/Ctrl+k to move, Enter to select,
and Esc to cancel. Ctrl+t inserts selected paths into the current command line;
Alt+c changes directory. These pickers search the current tree, while zoxide's
`zi` selects from previously visited directories.

### 5.5 zoxide: installation, directory history, and fzf integration

On Fedora/Arch, use the zoxide package command in section 2. On Debian/Ubuntu:

```sh
sudo apt install zoxide
zoxide --version
```

Debian/Ubuntu releases may ship older zoxide versions; upstream currently
recommends its release installer rather than their stale packages. Check the
upstream installation page when package behavior differs. With an existing Rust
toolchain, a user-level alternative is:

```sh
cargo install --locked zoxide
```

Ensure Cargo's executable directory (normally `$HOME/.cargo/bin`) is on PATH
before zsh initializes zoxide. Installation provides the `zoxide` executable;
`eval "$(zoxide init zsh)"` defines the interactive `z` and `zi` functions and
records directory visits. The baseline already initializes it at the end of
`.zshrc`, after Oh My Zsh's completion setup. Open a new login shell after edits.

```sh
# Visit actual directories first so zoxide can learn them.
cd "$HOME/repository/public/lambda-x"
cd "$HOME"

z lambda-x        # Jump to a matching previously visited directory.
zi lambda         # Pick a matching visited directory with fzf.
z -               # Return to the previous directory.
zoxide query -l   # List stored directories in ranked order.
```

Directory ranking combines frequency and recency; each machine keeps its own
database. `z` works without fzf, while `zi` and interactive completion require
a compatible fzf. A fresh database has no useful history until you visit
directories. On Linux, data normally lives under
`${XDG_DATA_HOME:-$HOME/.local/share}/zoxide`.

**Use one owner for `z`.** Remove Oh My Zsh's `z` plugin when using the baseline
zoxide setup. Do not also enable the Oh My Zsh `zoxide` plugin, since the manual
initialization already loads it. If you deliberately keep the older `z` command,
initialize zoxide with `eval "$(zoxide init zsh --cmd j)"` instead; its commands
become `j` and `ji`. Keep normal `cd` unchanged in the baseline.

To import an existing Oh My Zsh `z` history, use the import option supported by
your installed zoxide version, commonly:

```sh
zoxide import --from z "$HOME/.z"
```

Check `zoxide import --help` first; recent versions can auto-detect supported
plugin histories with `zoxide import z`. The source path may differ if you
customized the old plugin. Use `type z zi` to confirm which functions are active,
and `command -v zoxide fzf` to confirm the executable paths.

## 6. Configure tmux and session persistence

### 6.1 Baseline `~/.tmux.conf`

```tmux
# The repository uses Ctrl-] as the prefix.
unbind-key C-b
set -g prefix C-]
bind-key C-] send-prefix

set -sg escape-time 1
set -g mouse on
setw -g mode-keys vi
set -g history-limit 50000

# Applications inside tmux must see a tmux terminal description.
set -g default-terminal 'tmux-256color'

# tmux 3.2+: match the terminal attached to tmux, not the inside TERM.
set -as terminal-features ',xterm-kitty:RGB:clipboard:extkeys'
set -as terminal-features ',alacritty:RGB:clipboard:extkeys'
set -g extended-keys on

# Permit OSC 52 clipboard forwarding and refresh SSH tty on attachment.
set -s set-clipboard on
set -ag update-environment ' SSH_TTY'

# TPM and optional session persistence.
set -g @plugin 'tmux-plugins/tpm'
set -g @plugin 'tmux-plugins/tmux-resurrect'
set -g @plugin 'tmux-plugins/tmux-continuum'
set -g @continuum-restore 'on'
set -g @continuum-save-interval '15'

# Keep TPM initialization last.
run '~/.tmux/plugins/tpm/tpm'
```

Check `infocmp tmux-256color` on the tmux host. If unavailable, install its
terminfo entry or temporarily use `screen-256color`. Do not set tmux's
`default-terminal` to `alacritty` or `xterm-kitty`: tmux itself is the terminal
seen by applications inside it.

For other terminals, inspect the outside `$TERM` and add a matching
`terminal-features` entry only for capabilities that terminal supports. The
reference `_tmux.conf` advertises extended keys broadly with `*:extkeys`; the
baseline uses specific terminal names. Older tmux may use `terminal-overrides`
for RGB (for example `,alacritty:Tc`), but that does not add modern extended-key
support. Upgrade before applying the modern configuration wholesale.

### 6.2 Install TPM and plugins

```sh
mkdir -p "$HOME/.tmux/plugins"
git clone https://github.com/tmux-plugins/tpm "$HOME/.tmux/plugins/tpm"
tmux new-session -A -s work
```

Inside tmux, press **Ctrl-]**, release it, then **Shift-i** (capital `I`) to
install plugins. Use prefix + `U` to update plugins. The optional pane-tree
plugin from the repository can be added later if needed.

Reload after editing, from a running tmux server:

```sh
tmux source-file ~/.tmux.conf
```

Existing panes retain their process environment and terminal type. Open a new
window/pane after changing `default-terminal` or shell startup configuration;
detach and reattach after changing attached-terminal capabilities.

### 6.3 Daily commands and keys

```sh
tmux new-session -A -s work
tmux list-sessions
tmux attach-session -t work
tmux rename-session -t work development
```

| Keys after Ctrl-] prefix | Action |
| --- | --- |
| `d` | Detach; processes keep running |
| `c` | Create a window |
| `n` / `p` | Next / previous window |
| `,` | Rename the window |
| `%` / `"` | Split left/right / top/bottom |
| Arrow | Select a pane |
| `z` | Toggle pane zoom |
| `[` | Enter scrollback/copy mode |
| `]` | Paste tmux's buffer |
| Ctrl-] | Send the prefix byte to the application |
| Ctrl-s / Ctrl-r | Resurrect save / restore, when installed |

With vi copy mode: `Space` begins selection, `Enter` copies, and `q` exits.
tmux's buffer and the desktop clipboard are distinct; clipboard forwarding
connects them where supported. Mouse handling may capture selection/scrolling;
use the terminal's mouse override modifier (commonly Shift) for direct terminal
selection.

SSH disconnects do not end a tmux session. A server reboot does: resurrect saves
layout and supported restoration data, and continuum periodically invokes it.
They do not snapshot arbitrary process memory, preserve running computations,
or guarantee recovery of unsaved editor buffers. Default resurrect data lives
under `~/.tmux/resurrect`; keep application-level saves/backups separately.
Continuum's automatic saving depends on its tmux status-line integration.

## 7. Configure Kitty

Put this baseline in `~/.config/kitty/kitty.conf`. Replace `/bin/zsh` with the
result of `command -v zsh` if necessary.

```text
font_family DejaVu Sans Mono
font_size 12
background #181818
foreground #d8d8d8
window_padding_width 4
scrollback_lines 10000
enable_audio_bell no
shell /bin/zsh -l

# Permit remote clipboard writes; keep clipboard reads behind confirmation.
clipboard_control write-clipboard write-primary read-clipboard-ask read-primary-ask
copy_on_select clipboard

map ctrl+shift+c copy_to_clipboard
map ctrl+shift+v paste_from_clipboard
map ctrl+shift+t new_tab
map ctrl+shift+n new_os_window
map ctrl+semicolon send_text all \x1b[27;5;59~
map ctrl+slash send_text all \x1f
```

Use `kitty --config ~/.config/kitty/kitty.conf` to launch explicitly. The default
reload shortcut is Ctrl+Shift+F5; shell/startup changes need a new window or
restart. Check `kitty --debug-config` for configuration/font diagnostics.

The repository's `startup_session alacritty.session` resolves relative to the
Kitty configuration directory. To use it, copy `misc/alacritty.session` there
alongside `kitty.conf`, or use an absolute session path. That file maximizes a
Kitty OS window and launches the configured shell; Alacritty does not read it.

On Linux, use Ctrl+Shift for terminal copy/paste/window commands. Keep Ctrl+c,
Ctrl+d, and Ctrl+z available to the shell and terminal applications. The reference
`cmd+...` bindings and `macos_option_as_alt` are macOS preferences.

## 8. Configure Alacritty

Put this baseline in `~/.config/alacritty/alacritty.toml`. It targets recent
Alacritty; use the installed manual for older releases.

```toml
[general]
live_config_reload = true

[window]
padding = { x = 4, y = 4 }
startup_mode = "Maximized"

[font]
normal = { family = "DejaVu Sans Mono", style = "Regular" }
size = 12.0

[colors.primary]
background = "#181818"
foreground = "#d8d8d8"

[scrolling]
history = 10000

[terminal]
shell = { program = "/bin/zsh", args = ["-l"] }
osc52 = "OnlyCopy"

[[keyboard.bindings]]
key = "C"
mods = "Control|Shift"
action = "Copy"

[[keyboard.bindings]]
key = "V"
mods = "Control|Shift"
action = "Paste"

[[keyboard.bindings]]
key = "N"
mods = "Control|Shift"
action = "CreateNewWindow"

[[keyboard.bindings]]
key = "Semicolon"
mods = "Control"
chars = "\u001b[27;5;59~"

[[keyboard.bindings]]
key = "Slash"
mods = "Control"
chars = "\u001f"
```

Launch with `alacritty --config-file ~/.config/alacritty/alacritty.toml`.
Use `alacritty -vv` to inspect startup/configuration diagnostics. Live reload
applies supported settings; shell changes need a new terminal process.

The full repository template contains macOS `Command` mappings and tab actions
that are not portable to Linux. Use tmux windows/panes on Linux. Some releases
support macOS-specific tab actions, which does not imply Linux tab support.
Literal `"None"` placeholders in the reference are also version-sensitive:
omit optional settings such as working directory/position rather than copy
placeholder strings into the baseline.

`OnlyCopy` permits OSC 52 clipboard writes. The repository uses `CopyPaste`,
which additionally permits reads. Ordinary Ctrl+Shift+v paste works without
granting terminal applications permission to query the clipboard.

## 9. SSH, colors, clipboard, and extended keys

### 9.1 Terminfo and true color

Do not globally export `TERM=xterm-256color` in `.profile` or `.zshrc`. The
terminal sets its identity, SSH forwards it for a PTY session, and tmux supplies
its own identity inside panes.

```sh
printf 'TERM=%s COLORTERM=%s\n' "$TERM" "$COLORTERM"
infocmp "$TERM"
tput colors
```

Kitty normally uses `xterm-kitty`; Alacritty uses its own entry when available
and may fall back depending on the installation. tmux should expose
`tmux-256color`. `tput colors` reporting 256 does not disprove RGB support:
true-color capabilities are additional information.

If a remote host reports an unknown terminal, install the matching terminfo
there. Kitty's helper can handle remote terminfo automatically:

```sh
kitten ssh user@host
```

For a manual transfer, run this **outside tmux**, where `$TERM` describes the
local GUI terminal, with `tic` available on the destination:

```sh
infocmp -x "$TERM" | ssh user@host 'mkdir -p "$HOME/.terminfo"; tic -x -o "$HOME/.terminfo" -'
```

This installs a per-user terminfo entry; it does not change remote dotfiles.
If the local terminfo database also lacks the entry, obtain it from the
terminal's package/upstream first. A temporary `TERM=xterm-256color ssh user@host`
can help with compatibility, but cannot describe every terminal feature.

Kitty and Alacritty normally set `COLORTERM=truecolor`. SSH does not necessarily
forward it. In a known true-color workflow, set it for the remote terminal
application explicitly, for example `COLORTERM=truecolor emacs -nw`. Avoid
claiming true color for every possible console by exporting it unconditionally
in a shared profile.

### 9.2 Local clipboard commands

```sh
# Wayland desktop
printf 'clipboard example' | wl-copy
wl-paste

# X11 desktop
printf 'clipboard example' | xclip -selection clipboard
xclip -selection clipboard -o
```

These commands use the display session on the machine where they run. Installing
them on a headless SSH host does not connect that host to your local clipboard.
X11 PRIMARY selection (often middle-click paste) is separate from CLIPBOARD
(normal application copy/paste).

### 9.3 Remote copy through OSC 52

For remote terminal Emacs, configure all relevant layers:

1. Local terminal: Kitty permits clipboard writes; Alacritty uses `OnlyCopy`
   or `CopyPaste`.
2. Remote tmux: `set-clipboard on` and matching `terminal-features` entries.
3. tmux attachment: include `SSH_TTY` in `update-environment`.
4. Emacs: the repository enables Clipetty for terminal frames; if needed,
   explicitly enable it with `C-u 1 M-x global-clipetty-mode`.

Inspect the running tmux configuration:

```sh
tmux show -s set-clipboard
tmux show -s terminal-features
tmux show -g update-environment
tmux show-environment SSH_TTY
```

After reconnecting over SSH, detach and reattach from the new connection.
Clipetty can ask tmux for the current SSH tty; an old `SSH_TTY` can otherwise
point to the previous connection. Copy in Emacs with Evil `y`/`yy` or `M-w`,
then paste into a local desktop application to verify the complete path.

OSC 52 copying and reading the clipboard are separate capabilities. Evil `p`
on a remote host normally uses Emacs's kill ring, not an automatic read of the
local desktop clipboard. Use the terminal paste shortcut to send local text.
Nested tmux servers add another forwarding layer and need matching settings
on each server.

### 9.4 Extended keys and terminal shortcuts

Classic terminal input cannot distinguish every Ctrl combination. The examples
send `ESC [ 27 ; 5 ; 59 ~` for Ctrl+semicolon and byte `0x1f` for Ctrl+slash.
tmux's extended-key settings and the receiving application's support must agree.
Inspect a key with `cat -v` outside tmux, then inside tmux; press Ctrl+d on an
empty line to exit. This identifies which layer changes or intercepts input.

The repository also provides ordinary Emacs prefixes that remain useful when
extended keys are unavailable: `C-c e d` for Embark DWIM, `C-c e .` for Embark
actions, and `C-c /` for Cape commands. `C-;` is the perspective prefix.

If Ctrl+s freezes output and Ctrl+q resumes it, software flow control is active.
For affected interactive terminals, use `stty -ixon`; if persisted in `.zshrc`,
guard it with `[[ -t 0 ]]`. Do not run it from noninteractive startup files.

## 10. Fonts, desktop sessions, and Emacs

### 10.1 Fonts

Menlo and PingFang are not standard Linux fonts. Start with DejaVu Sans Mono
and Noto CJK, or install a preferred monospace/Nerd Font under
`~/.local/share/fonts`, then refresh Fontconfig:

```sh
mkdir -p "$HOME/.local/share/fonts"
fc-cache -f
fc-match 'DejaVu Sans Mono'
fc-match 'monospace:lang=zh-cn'
fc-list : family
```

Put downloaded font files in that directory before running `fc-cache`. Set the
terminal font family to its actual Fontconfig name. Chinese fallback and emoji
support depend on installed fonts; line-height and cell-width tweaks from
macOS/Retina configurations may need adjustment on Linux.

### 10.2 GUI and service environments

A shell's exported environment is inherited by children. A terminal launched
from a desktop menu, an existing tmux pane, and an Emacs daemon started earlier
may each have a different environment. Editing `.profile` does not update
already running processes.

For desktop-wide settings, use the session manager's documented mechanism.
`~/.config/environment.d/*.conf` is useful for systemd user-service environments,
but is not a shell script and is not a universal desktop-login replacement.
It supports environment assignments and limited variable expansion, not
`export`, aliases, command substitution, or version-manager initialization.
Restart affected services or log in again after changes.

Do not assume SSH shells, cron, and user services read the same startup files.
If a service needs a language-server path, configure it explicitly in the
service environment or use an absolute executable path.

### 10.3 Emacs integration

Follow the repository [README](../README.md) for the required Emacs version and
`~/.emacs.d/init.el` entry. Terminal Emacs uses the terminal font; GUI Emacs uses
its frame font, optionally overridden by `LAMBDA_EMACS_FONT`.

```sh
emacs -nw
emacs --daemon
emacsclient -t
emacsclient -c -n
```

Start the daemon through the intended environment. New clients do not
automatically replace the daemon's inherited PATH. On Linux, this repository's
macOS login-shell import does not supply a universal GUI PATH solution. Inside
Emacs, inspect `M-: (getenv "PATH")`, `M-: exec-path`, and
`M-: (executable-find "gopls")` when a language server cannot be found.

The historical `emacsclient.desktop` references Emacs24. For a current Linux
installation, use actual executable locations, `TryExec=emacsclient`, and an
installed icon name such as `Icon=emacs`. A typical GUI command is
`Exec=emacsclient -c -n -a emacs %F`; `-a emacs` starts standalone Emacs if the
server is unavailable. Refresh desktop entries with
`update-desktop-database ~/.local/share/applications` if that tool is installed.

`ubuntu.Xresources` applies to supported X11 applications; load selected entries
with `xrdb -merge ~/.Xresources`. It does not configure Kitty/Alacritty fonts or
provide a general Wayland solution. Prefer the repository's per-frame Emacs
font configuration for current GUI Emacs.

## 11. Verify and troubleshoot

### 11.1 Configuration checks

Run these after creating the corresponding files:

```sh
sh -n ~/.profile
zsh -n ~/.zprofile
zsh -n ~/.zshrc
zsh -lic 'print -r -- "zsh=$ZSH_VERSION"; print -r -- "PATH=$PATH"; command -v tmux fzf rg'
tmux source-file ~/.tmux.conf
tmux show -g default-terminal
tmux show -s set-clipboard
```

`-n` checks shell syntax only. The login-shell command executes the configuration
and checks that tools can be found. `tmux source-file` requires a running server
and applies settings to it. Launch Kitty/Alacritty from an existing terminal to
see warnings and verify fonts, keys, colors, and paste behavior.

### 11.2 Common symptoms

| Symptom | Check | Fix |
| --- | --- | --- |
| `.profile` settings missing in zsh | Login shell? `.zprofile` bridge? | Use `zsh -l` and source `.profile` from `.zprofile` |
| Shell startup prints missing-command errors | Old jenv/gvm/fasd paths | Remove unused initializers or guard installed commands/files |
| PATH grows on every shell launch | Multiple profile sources | Load once per login; use duplicate-aware PATH additions |
| zsh plugin not found | `$ZSH/custom/plugins` and spelling | Install external plugins or remove them from `plugins` |
| Slow completion or conflicting keys | Multiple completion/fzf initializers | Initialize completion/fzf once; add optional plugins one at a time |
| fzf keys do nothing | `command -v fzf`, chosen integration method | Install fzf and load one supported shell-integration method |
| `zi` fails with an fzf option error | `fzf --version` and zoxide requirements | Upgrade fzf; current zoxide requires at least 0.51.0 |
| `z` jumps unexpectedly or `zi` is missing | `type z zi`, plugin list | Remove competing `z` plugins; initialize zoxide once after completion |
| zoxide finds no directory | `zoxide query -l` | Visit directories first; history is local to each machine |
| zsh warns about insecure completion directories | `compaudit` | Correct ownership/write permissions on reported paths; preserve the security check |
| `fd` is missing on Ubuntu | `command -v fdfind` | Use `fdfind`; an alias helps interactive shells only |
| Chinese text is garbled | `locale`, `locale -a` | Select/generate an installed UTF-8 locale |
| Chinese text shows boxes | `fc-match 'monospace:lang=zh-cn'` | Install CJK fonts and refresh Fontconfig |
| SSH says unknown terminal | `infocmp "$TERM"` on remote | Install matching terminfo or use Kitty SSH helper |
| tmux rejects an option | `tmux -V` | Upgrade or use configuration supported by that version |
| Colors differ inside tmux | Inside TERM and outside capability match | Use tmux terminfo inside and advertise correct RGB features outside |
| TPM file missing | `~/.tmux/plugins/tpm/tpm` | Clone TPM; install plugins with prefix + `I` |
| Sessions fail to restore after reboot | Plugin installation and saved data | Save/restore explicitly first; check continuum status integration |
| Remote Emacs cannot copy locally | OSC 52, tmux options, current SSH_TTY | Permit writes and detach/reattach from the current connection |
| Ctrl+semicolon works only outside tmux | Input observed with `cat -v` | Check terminal mapping and tmux extended-key capabilities |
| GUI Emacs cannot find tools | Emacs PATH/exec-path and daemon environment | Fix desktop/service environment; restart the affected daemon |
| Alacritty rejects the reference file | `alacritty -vv`, installed manual | Use the minimal matching-version TOML; omit unsupported/macOS actions |
| Kitty cannot find startup session | File beside `kitty.conf` | Copy the Kitty session file or use its absolute path |

For Oh My Zsh completion warnings, run `compaudit` from an interactive zsh and
inspect each reported directory. Remove unintended group/world write access
only on paths you own; system paths should be repaired through the administrator
or package manager. Do not disable completion safety checks as the default fix.

## 12. Maintenance and references

Update system packages through the distribution. Update Oh My Zsh through
`omz update`, and update separately cloned plugins with `git -C <plugin-path>
pull --ff-only`. Update tmux plugins with prefix + `U`. Recheck configuration
warnings after terminal upgrades, and keep a working terminal open while
changing the login shell or startup files.

Keep credentials and private host details out of versioned dotfiles. Store
machine-specific settings in a local file and source it conditionally from the
appropriate startup file. For example, source `~/.zshrc.local` from `.zshrc`
for interactive aliases; use a POSIX-compatible local environment file from
`.profile` for machine-specific PATH settings.

Upstream references:

- [zsh startup files](https://zsh.sourceforge.io/Doc/Release/Files.html)
- [Oh My Zsh](https://github.com/ohmyzsh/ohmyzsh)
- [zsh-autosuggestions](https://github.com/zsh-users/zsh-autosuggestions)
- [fast-syntax-highlighting](https://github.com/zdharma-continuum/fast-syntax-highlighting)
- [zsh-autocomplete](https://github.com/marlonrichert/zsh-autocomplete)
- [fzf installation and shell integration](https://github.com/junegunn/fzf)
- [zoxide installation and configuration](https://github.com/ajeetdsouza/zoxide)
- [tmux manual](https://man.openbsd.org/tmux)
- [TPM](https://github.com/tmux-plugins/tpm), [resurrect](https://github.com/tmux-plugins/tmux-resurrect), [continuum](https://github.com/tmux-plugins/tmux-continuum)
- [Kitty installation](https://sw.kovidgoyal.net/kitty/binary/), [configuration](https://sw.kovidgoyal.net/kitty/conf/), [SSH helper](https://sw.kovidgoyal.net/kitty/kittens/ssh/)
- [Alacritty installation](https://github.com/alacritty/alacritty/blob/master/INSTALL.md), [configuration](https://alacritty.org/config-alacritty.html)
- [systemd environment.d](https://www.freedesktop.org/software/systemd/man/latest/environment.d.html)
