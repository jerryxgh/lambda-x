# macOS 终端环境配置

新机可以从系统自带的 zsh 和 Terminal.app 开始。先装 Homebrew，配置 shell，再装 tmux。想换图形终端时，按需选 kitty、Alacritty、Ghostty 或 WezTerm，几个终端可以共用同一套 zsh 和 tmux 配置。

## 安装基础工具

```sh
xcode-select -p
# 如果上一条找不到开发工具，再执行这一条并完成系统安装提示。
xcode-select --install
```

从官网复制 Homebrew 安装命令。安装完成后，按提示把 `brew shellenv` 放进 `~/.zprofile`。 [Homebrew 官网](https://brew.sh/)

Apple Silicon 的默认路径是 `/opt/homebrew/bin/brew`，Intel 的默认路径是 `/usr/local/bin/brew`。如果已有安装，以实际位置为准。Apple Silicon 上有两套 Homebrew 时，先用 `uname -m` 和 `brew --prefix` 确认当前终端的架构与目录。

```sh
# Apple Silicon 示例。Intel 改用 /usr/local/bin/brew。
eval "$(/opt/homebrew/bin/brew shellenv)"
brew --prefix
brew install tmux
# 按需安装交互工具。
brew install fzf zoxide
```

macOS 自带 `/bin/zsh`，仓库里的图形终端模板也显式启动这个路径。

若需要新版 zsh，可用 `brew install zsh`，先用 `"$(brew --prefix)/bin/zsh" -l` 试跑。

要把它设为账号的登录 shell，先确认该完整路径已单独列在 `/etc/shells`，需要时用 `sudoedit /etc/shells` 添加，再运行 `chsh -s "$(brew --prefix)/bin/zsh"`。同时调整终端模板里写死的 `/bin/zsh`。

重新登录后通过 `ps -p $$ -o comm=` 和 `zsh --version` 核对，`$SHELL` 主要表示登录 shell 路径。 [Homebrew 安装说明](https://docs.brew.sh/Installation) · [Homebrew 命令手册](https://docs.brew.sh/Manpage)

## zsh 启动文件和 .profile

默认文件位于家目录。设置了 `ZDOTDIR` 时，zsh 的用户启动文件从相应目录读取。

交互式登录 zsh 依次读取 `.zshenv`、`.zprofile`、`.zshrc`、`.zlogin`，每一步先读对应的系统配置。 [zsh 启动文件手册](https://zsh.sourceforge.io/Doc/Release/Files.html)

| 文件 | 读取时机 | 适合放什么 |
| --- | --- | --- |
| `~/.zshenv` | 常规 zsh 启动，包括运行脚本 | 必须对所有 zsh 生效的少量环境变量。避免输出或执行耗时命令 |
| `~/.zprofile` | 登录 zsh，在 `.zshrc` 之前 | Homebrew 的 `shellenv`、登录环境 |
| `~/.zshrc` | 交互式 zsh | 提示符、补全、历史、按键、别名、插件 |
| `~/.zlogin` | 登录 zsh，在交互配置之后 | 确实需要在登录初始化末尾执行的命令，通常可省略 |
| `~/.profile` | 常见于 POSIX sh 登录流程。zsh 需要显式加载 | 可选的跨 shell 环境变量，使用 POSIX 语法 |
| `~/.bash_profile` / `~/.bashrc` | Bash 登录 / 交互式非登录 | Bash 登录时只读首个可读的 `.bash_profile`、`.bash_login`、`.profile`。需要时从 `.bash_profile` 显式加载公共环境和 `.bashrc` |

只用 zsh 的话，直接把登录环境写进 `.zprofile` 即可。若要和 Bash 共用，下面给出一套可选的拆分。已有配置时，把示例合并到文件里，保留现有设置。

**`~/.profile`** 可以放用户目录下的可执行文件路径，避免重复追加。

```sh
case ":${PATH-}:" in
  *":$HOME/.local/bin:"*) ;;
  *) PATH="$HOME/.local/bin${PATH:+:$PATH}" ;;
esac
export PATH
# Optional: export EDITOR=vim
```

**`~/.zprofile`** 可以集中处理 Homebrew 和共享环境。已有安装器生成的 `shellenv` 行时，保留一份即可。

```zsh
if [[ $(uname -m) == arm64 && -x /opt/homebrew/bin/brew ]]; then
  eval "$(/opt/homebrew/bin/brew shellenv zsh)"
elif [[ -x /usr/local/bin/brew ]]; then
  eval "$(/usr/local/bin/brew shellenv zsh)"
fi
[[ ! -r "$HOME/.profile" ]] || . "$HOME/.profile"
```

**`~/.zshrc`** 的最小写法如下。用 Oh My Zsh 时，由框架初始化历史和补全，按需保留自己的设置。

```zsh
HISTFILE="$HOME/.zsh_history"
HISTSIZE=10000
SAVEHIST=10000
setopt share_history hist_ignore_dups

autoload -Uz compinit
compinit

if (( $+commands[fzf] )); then
  source <(fzf --zsh)
fi
if (( $+commands[zoxide] )); then
  eval "$(zoxide init zsh)"
fi
```

现代 fzf 的 `fzf --zsh`（0.48.0 起）负责加载补全和快捷键，常用的是 `Ctrl+R` 搜历史、`Ctrl+T` 选文件、`Alt+C` 选目录。 [fzf 配置说明](https://github.com/junegunn/fzf#setting-up-shell-integration)

若启用 zoxide 的 `z`，同时移除 Oh My Zsh 的 `z` 插件和旧版 `z.sh` 初始化。 [zoxide 安装说明](https://github.com/ajeetdsouza/zoxide#installation)

### 迁移仓库里的 shell 配置

- [`_zshrc`](_zshrc) 使用 Oh My Zsh，路径是 `~/repository/public/oh-my-zsh`。可按官方说明安装，或用 `git clone https://github.com/ohmyzsh/ohmyzsh.git ~/.oh-my-zsh`，再在 `.zshrc` 中设置 `export ZSH="$HOME/.oh-my-zsh"`。主题和 `plugins=(git)` 放在 `source "$ZSH/oh-my-zsh.sh"` 前。先跑通这套最小配置，再按需启用外部插件。 [Oh My Zsh 安装说明](https://github.com/ohmyzsh/ohmyzsh#basic-installation)
- 仓库模板默认启用 `git` 插件，并在 Oh My Zsh 初始化前加入已有的自定义补全目录。需要语法高亮、建议或自动补全时，先安装对应插件，再加到 `plugins`。 [Fast Syntax Highlighting](https://github.com/zdharma-continuum/fast-syntax-highlighting) · [zsh-autosuggestions](https://github.com/zsh-users/zsh-autosuggestions) · [zsh-autocomplete](https://github.com/marlonrichert/zsh-autocomplete)
- Install [`_zprofile`](_zprofile) as `~/.zprofile` alongside `~/.profile` and `~/.zshrc`. Login shells load the shared profile through `.zprofile`. Non-login interactive shells load it through `.zshrc`. Conda initializes on first use. Run `conda activate base` when needed.
- [`_profile`](_profile) 提供 Homebrew、Go 和用户工具目录的公共环境。机器专用的 Go 代理、Java 或 Python 路径、SSH 别名可放在 `~/.profile.local`。npm registry 可以单独在用户或项目的 npm 配置里设置。
- [`_bashrc`](_bashrc) 保留 Bash 下的 Go 版本管理器入口和 `~/.local/bin`。登录 Bash 仍按上表决定是否加载 `.profile` 和 `.bashrc`。

## 终端模拟器

下面的命令假设仓库位于 `~/repository/public/lambda-x`，配置根目录是 `${XDG_CONFIG_HOME:-$HOME/.config}`。路径不同就改变量。复制示例使用 `cp -i`，目的地已有配置时会询问。请先备份现有文件，再逐项合并。

```sh
repo="$HOME/repository/public/lambda-x"
config_root="${XDG_CONFIG_HOME:-$HOME/.config}"
```

| 终端 | 安装 | 仓库模板与常用配置路径 |
| --- | --- | --- |
| Terminal.app | macOS 自带 | 在「终端 → 设置」里配置描述文件和启动方式 |
| kitty | `brew install --cask kitty` | [`kitty.conf`](kitty.conf) → `$config_root/kitty/kitty.conf`，同时复制 [`alacritty.session`](alacritty.session) |
| Alacritty | 从上游 Releases 下载 macOS DMG，或按上游文档构建 | [`alacritty.toml`](alacritty.toml) → `$config_root/alacritty/alacritty.toml` |
| Ghostty | `brew install --cask ghostty` | [`config.ghostty`](config.ghostty) → `$config_root/ghostty/config.ghostty`（1.2.3 之前用 `config`） |
| WezTerm | `brew install --cask wezterm` | [`wezterm.lua`](wezterm.lua) → `~/.wezterm.lua`，也可用 `$config_root/wezterm/wezterm.lua` |

[kitty cask](https://formulae.brew.sh/cask/kitty) · [Ghostty 配置说明](https://ghostty.org/docs/config) · [WezTerm 配置路径](https://wezterm.org/config/files.html)

Ghostty 在 XDG 配置之后还会加载 `~/Library/Application Support/com.mitchellh.ghostty/` 下的配置，同名选项以后加载的为准。 [Ghostty 配置加载顺序](https://ghostty.org/docs/config#file-location)

### kitty

```sh
mkdir -p "$config_root/kitty"
cp -i "$repo/misc/kitty.conf" "$repo/misc/alacritty.session" "$config_root/kitty/"
open -a kitty
```

模板中的 `startup_session alacritty.session` 是 **kitty 会话文件**，名字沿用了旧配置，当前内容只有一行 `launch`。kitty 按配置目录解析这个相对路径。缺少该文件时，复制它或移除对应的 `startup_session` 设置。

若设了 `KITTY_CONFIG_DIRECTORY`，或 kitty 实际读取其他目录，把两个文件放在实际使用的目录。GUI 里可用 `Cmd+,` 打开配置，改完重开应用验证。 [kitty.conf 手册](https://sw.kovidgoyal.net/kitty/conf/)

### Alacritty

截至 2026-12-09，Homebrew 已将 Alacritty cask 标为停用。到官方 Releases 下载 macOS DMG，打开后把应用拖入「应用程序」。 [Homebrew cask 状态](https://formulae.brew.sh/cask/alacritty) · [官方 Releases](https://github.com/alacritty/alacritty/releases)

如需自行构建，按上游说明安装 Rust，再运行 macOS 的构建命令。 [源码安装说明](https://github.com/alacritty/alacritty/blob/master/INSTALL.md#macos)

```sh
mkdir -p "$config_root/alacritty"
cp -i "$repo/misc/alacritty.toml" "$config_root/alacritty/alacritty.toml"
/Applications/Alacritty.app/Contents/MacOS/alacritty -v --config-file "$config_root/alacritty/alacritty.toml"
```

模板使用 TOML，并启用了 `live_config_reload`。调试时通过上面的显式路径排除加载到其他文件的情况。老版本留下的 YAML 可以先备份，再用新版本的 `alacritty migrate --help` 查看迁移参数。 [Alacritty 配置手册](https://alacritty.org/config-alacritty.html)

### 字体、按键和剪贴板

- 仓库模板以 Menlo 14 为基础。中文显示或行距有问题时，先从终端设置核对字体与回退字体。WezTerm 模板显式指定了 PingFang SC。
- kitty 和 Alacritty 模板把双侧 Option 都用作 Alt，方便 Emacs 的 Meta 快捷键。如需保留一侧输入特殊字符，可把 kitty 的 `macos_option_as_alt` 改成 `left`，Alacritty 的 `window.option_as_alt` 改成 `"OnlyLeft"`。
- 模板把不少 Command 组合键转换成终端控制键，例如 `Cmd+C` 发出 `Ctrl+C`，复制用 `Cmd+Shift+C`。遇到快捷键冲突，先在终端内直跑应用，再在 tmux 内对比。仓库 Emacs 的终端按键和 Clipetty 配置见 [`lambda-tty.el`](../lambda-tty.el)。
- tty Emacs 用 OSC 52 把复制内容送到本机剪贴板。Alacritty 模板的 `terminal.osc52 = "CopyPaste"` 还允许读取，只有复制需求时可改成 `"OnlyCopy"`。kitty 的 `clipboard_control` 同样可以只保留 `write-clipboard`。Ghostty 模板的 `clipboard-read = allow` 也值得按实际需要调整。 [Alacritty OSC 52](https://alacritty.org/config-alacritty.html#terminal) · [kitty 剪贴板配置](https://sw.kovidgoyal.net/kitty/conf/#opt-kitty.clipboard_control)

## tmux

```sh
cp -i "$repo/misc/_tmux.conf" "$HOME/.tmux.conf"
mkdir -p "$HOME/.tmux/plugins"
# 第一次安装 TPM 时执行。
git clone https://github.com/tmux-plugins/tpm "$HOME/.tmux/plugins/tpm"
tmux new-session -A -s main
```

[`_tmux.conf`](_tmux.conf) 的生效前缀是 **Ctrl+]**。进入 tmux 后按前缀再按大写 `I` 安装插件。配置修改后执行 `tmux source-file ~/.tmux.conf`。[TPM 安装与快捷键](https://github.com/tmux-plugins/tpm)

修改终端能力后，可以先分离再连接，再用新 pane 验证。

| 操作 | 按键或命令 |
| --- | --- |
| 创建或接回 `main` | `tmux new-session -A -s main` |
| 列出会话 | `tmux ls` |
| 新建窗口 | 前缀 → `c` |
| 左右 / 上下分屏 | 前缀 → `%` / `"` |
| 切换 pane | 前缀 → 方向键 |
| 进入复制模式 | 前缀 → `[`，模板使用 vi 键位 |
| 分离会话 | 前缀 → `d`，会话里的进程继续运行 |

模板开启鼠标和扩展按键，包含用于窗口布局保存的 tmux-resurrect、定时保存和启动恢复的 tmux-continuum，以及 tmux-pane-tree。布局恢复能重建部分会话状态，运行中的任务需要原 tmux 服务端继续运行。 [tmux-resurrect](https://github.com/tmux-plugins/tmux-resurrect) · [tmux-continuum](https://github.com/tmux-plugins/tmux-continuum)

只用 tmux 内置功能时，可以从自己的配置里移除 `@plugin`、`@continuum-*` 和加载 TPM 的 `run` 行。

### TERM、真彩色和 SSH

- 在 tmux 外运行 `printf '%s\n' "$TERM"; infocmp "$TERM" >/dev/null`，再在 tmux 内执行一遍。外层值由终端设置，内层值由 tmux 设置。两边的 terminfo 都应与实际环境匹配。旧 `_profile` 里的全局 `COLORTERM=truecolor` 可以去掉，别在 shell 配置里强制设置 `TERM`。
- 如果支持真彩色的终端经过 tmux 后颜色失真，可以在本机配置中加上针对实际外层 `TERM` 的能力声明，例如 `set -as terminal-features ',xterm-kitty:RGB'`。模板已有针对 `alacritty*` 的 `Tc` 设置。内层若要设置 `set -g default-terminal 'tmux-256color'`，先用 `infocmp tmux-256color` 确认条目存在。 [tmux 真彩色 FAQ](https://github.com/tmux/tmux/wiki/FAQ#how-do-i-use-rgb-colour)
- SSH 到远端后若提示找不到终端类型，在发起 SSH 的同一环境里确认 `$TERM`。远端有 `tic` 时，可通过 `infocmp -x "$TERM" | ssh user@host 'tic -x -'` 安装对应用户级条目。直接从 kitty 发起 SSH 也可使用 `kitten ssh user@host`。只需要临时连旧主机、且已确认远端有兼容条目时，可以用 `TERM=xterm-256color ssh user@host` 临时回退。 [kitty SSH kitten](https://sw.kovidgoyal.net/kitty/kittens/ssh/)
- SSH 重连后，模板通过 `update-environment` 更新 tmux 会话里的 `SSH_TTY`。若远端 Emacs 复制失败，分别检查外层终端的 OSC 52 规则，以及 `tmux show-environment SSH_TTY` 和 `tmux show-options -s set-clipboard`。测试时先在本机 tmux 外确认 `pbcopy` / `pbpaste` 正常，再逐层加入 tmux、SSH 和 Emacs。

## 验证与排查

```sh
# 逐个检查存在的启动文件语法。
zsh -n ~/.zprofile
zsh -n ~/.zshrc
sh -n ~/.profile

# 验证新的交互式登录 zsh 能找到哪些命令。
zsh -lic 'command -v brew tmux fzf zoxide; locale'
# 对比交互式非登录 zsh。
zsh -ic 'command -v brew tmux'
```

| 现象 | 优先检查 |
| --- | --- |
| 普通终端找得到 brew，tmux 里找不到 | 看 tmux pane 是否为登录 shell，检查已有 tmux 服务端的环境和新 pane 的 `PATH`。改完后从已加载新环境的终端重新连接并新建 pane |
| 新窗口启动报错或补全变慢 | 用 `/bin/zsh -f` 进简化环境，逐项检查旧路径和插件。遇到 `compinit` 权限提示，先用 `autoload -Uz compaudit; compaudit` 排查归属与权限 |
| Option、Ctrl 或 Command 快捷键失效 | 检查 macOS 和终端是否先拦截组合键，再检查 tmux 的扩展按键，最后检查 Emacs 的解码和绑定 |
| Finder 启动的 GUI Emacs 找不到命令 | 图形应用的进程环境和终端 shell 分开。用 Emacs 的 `M-: (getenv "PATH")` 与 `M-: exec-path` 对照终端的 `PATH` |
| 配置改坏，想恢复 | 留一个现有终端窗口，恢复备份，再开新窗口确认。回滚 tmux 配置后可重新加载，部分终端能力需重连验证 |
