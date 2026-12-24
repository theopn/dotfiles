# Theo's dotfiles

| ![macos-sc](./assets/macos-sc.jpg) |
|:--:|
| `lightsaber` (old M1 Macbook Air, Aerospace) |
| ![nixos-sc](https://raw.githubusercontent.com/theopn/haunted-tiles/refs/heads/main/assets/niri-sc.png) |
| `wittgenstein` (Framework 13, NixOS running Niri) |

These are dotfiles for my Linux (NixOS, btw) and macOS systems.
The tools in this repository are primarily open-source utilities for development.

> [!IMPORTANT]
> **Read the code before using them!**

## Installation

> [!NOTE]
> Reference [my NixOS configuration repository](https://github.com/theopn/nix-conf) for my Linux setup.
> Some people would cringe at mixing home-manager and traditional Dotfiles, but I have my argument.

### Generating SSH Key for GitHub Authentication

```sh
# Change the hostname
# macOS:
HOSTNAME=<my computer>; sudo scutil --set ComputerName "$HOSTNAME" && sudo scutil --set HostName "$HOSTNAME"

ssh-keygen -t ed25519 -C "Theo's ED25519 key @ $(hostname) for GitHub Auth"
# Followed by RET to accept the default path + passphrase
# Add the public key to GitHub Settings -> SSH and GPG Keys
cat ~/.ssh/id_ed25519.pub

# Linux: my Fish config automatically launches keychain and ssh-agent
# macOS: execute the following commands
eval "$(ssh-agent -s)"
ssh-add --apple-use-keychain ~/.ssh/id_ed25519
# Did you know that the Heredoc End-of-Transmission delimiter could be anything?
# Double quote means no parameter expansion
cat <<"HI" >> ~/.ssh/config
Host github.com
    IdentityFile ~/.ssh/id_ed25519
    AddKeysToAgent yes
    UseKeychain yes
HI
```

### Cloning & Deploying Dotfiles - macOS

```sh
# Install dev tools (including Git)
xcode-select --install
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
brew analytics off

cd $HOME
git clone git@github.com:theopn/dotfiles.git
cd $HOME/dotfiles

# Install formulae
brew bundle --file ./homebrew/Brewfile

# Deploy dotfiles using Stow
./bootstrap.sh

# macOS settings
./misc/macos-settings.sh
```

### Post-installation

Now is a good time to reopen the terminal.

```sh
# Neovim LSP servers
nvim -c "MasonInstall bash-language-server clangd lua-language-server python-lsp-server texlab"

# Generate and copy public SSH key to my school's remote server
ssh-keygen -t rsa -b 4096 -C "Theo's RSA Key @ $(hostname) for Purdue CS servers auth"
ssh-copy-id -i ~/.ssh/id_rsa.pub $(whoami)@data.cs.purdue.edu

# Add SSH alias
# Skip the last two lines in Linux (my Fish config handles launching Keychain and ssh-agent)
cat <<BYE >> ~/.ssh/config
Host data
    Hostname data.cs.purdue.edu
    User $(whoami)
    IdentityFile ~/.ssh/id_rsa
    AddKeysToAgent yes
    UseKeychain yes
BYE
```

-----

## Utilities

### Shells

- Bash: Basic configuration for my school SSH server
- ZSH: My login shell
- **Fish**: Main interactive shell
- Starship: prompt engine for ZSH and Fish
- I am also a big fan of `eza` (try `l` alias) and `zoxide` (try `c` and `ci`).

### Terminal emulators and multiplexers

- **Kitty**: My main terminal emulator
  - Leader: `Ctrl + a`
  - Scrollback: `[` (open history in Neovim), `]` (last command output)
  - Windows (panes in Tmux): `enter` (new), `x` (close), `h/j/p` (prev), `k/l/n` (next), `H/J/P` (swap prev), `K/L/N` (swap next), `T` (make master), `r` (resize), `q/Q` (show numbers / show numbers to swap)
  - Tabs (windows in Tmux): `c` (new), `,` (set title), `1-9` (go to index)
  - Layouts: `o/O` (cycle / reverse cycle layouts), `z` (toggle stack/fullscreen)
  - Reference the config file for more details.
- Wezterm: My secondary terminal. Watch me [building the configuration](https://youtu.be/I3ipo8NxsjY) :)
    - Leader: `Ctrl + a`
    - General: `[` (copy mode), `:` (command palette) `s` (workspace picker)
    - Tabs (windows in Tmux): `c` (new), `p/n` (prev/next), `1-9` (go to index), `,` (rename), `.` (`move_tab` mode), `w` (picker)
    - Panes: `%/"` (split vertically/horizontally), `hjkl` (navigate), `SPC` (zoom), `x` (close), `!` (break to tab), `r` (`resize_pane` mode via `<>-+`)
    - Run `wezterm show-keys --lua` for the full list of bindings.
- Tmux: mostly for remote environments
  - Prefix: `Ctrl + a` (use `PFX + C-a` to send literal `C-a`)
  - General: `C-r` (reload config), `C-s` (send pane to window)
  - Windows & Panes: `c` (new window), `%` / `"` (split V/H)
  - Navigation: `hjkl` (navigate panes)
  - Copy Mode: Vi-mode enabled (`y` to yank selection)
  - Help: `PFX + ?` (list all keys) or `PFX + / + <key>` (describe key)

### Text editors:

- **Neovim**: My life-long software engineering project. Read [`:h theovim`](./nvim/.config/nvim/doc/theovim.txt), for the ~~700~~ 1080-line help documentation I wrote on my config and Vim tips I have accumulated over the years
    - Read [Neovim related posts](https://theopark.me/tags/neovim/) in my blog!
- Neovide: Neovim GUI frontend with pretty animations
- Vim: a simple config with no plugins, serving as the fallback editor when Neovim fails (yet to happen).
    Features:
    - [40-line Vimscript bufferline](https://theopark.me/blog/2023-03-17-vimscript-bufferline/)
    - ["Bufferpanel"](https://theopark.me/blog/2025-06-01-tabpanel/)
    - based on [Kickstart.vim](https://github.com/theopn/kickstart.vim)

### Others

- **LF**: Simple and fast terminal file manager.
    (Custom preview requires `bat`, Poppler, and either [Sixel](https://www.arewesixelyet.com/) + `chafa` or Kitty `icat`).
    - Use `C-l` to redraw screen if it breaks
    - File (`m` prefix): `mf` (create & edit), `md` (mkdir), `mo` (chmod)
    - Delete (`D` prefix): `DD` (move file(s) to `$XDG_DATA_HOME/theoshell/trash`)
    - Edit (`e` prefix): `ee` (open in `$EDITOR`), `ec` (choose editor)
    - Marks (`m` prefix): `ms` / `ml` / `mr` (save / load / remove mark)
    - Git (`g` prefix): `gs` (git status)
- Git: Some Git settings and global `.gitignore` file
- Fastfetch: essential

## macOS

### Aerospace

- Modifier : `alt/opt/⌥`
- General: `Enter` (open Wezterm), `d` (terminal window picker)
- Windows: `hjkl` (focus), `Shift + hjkl` (move), `-/=` (resize)
- Layouts: `e/w` (toggle H/V tiling / accordion), `Shift + Space` (toggle floating/tiling)
- Workspaces: `1-9` (go to), `Shift + 1-9` (move tree to), `Tab` (prev workspace), `Shift + Tab` (move workspace to monitor)
- Service Mode (`MOD + Shift + ;`): `Esc` (reload config & exit), `r` (reset layout & exit), `Shift + hjkl` (join windows to trees)

### Homebrew

See [`./homebrew/Brewfile`](./homebrew/Brewfile) for the list of packages on my macOS systems.


## Reference

- Font(s): I use [Comic Code](https://tosche.net/fonts/comic-code) (yes, [I paid $30 for the monospaced Comic Sans](http://theopark.me/blog/2025-12-27-comic-code/)), [Fantasque Sans](https://github.com/belluzj/fantasque-sans), and [Ubuntu Sans Mono](https://github.com/canonical/Ubuntu-Sans-Mono-fonts); all [Nerd Font](https://www.nerdfonts.com/) patched
- macOS wallpaper: "Firewatch 2" in [nordic-wallpapers](https://github.com/linuxdotexe/nordic-wallpapers)
- Aerospace: [`default-config.toml`](https://nikitabobko.github.io/AeroSpace/guide.html#default-config) and [DevOps Toolbox's Dotfiles](https://github.com/omerxx/dotfiles)
- LF: [example `lfrc`](https://github.com/gokcehan/lf/tree/master/etc), [Brodie Robertson's Dotfiles](https://github.com/BrodieRobertson/dotfiles/blob/master/config/lf/lfrc), and [`lfimg` for `batorcat` function](https://github.com/thimc/lfimg/blob/master/preview)
- Neovim: Spiritual successor of [Theovim](https://github.com/theopn/theovim)
    - Theovim logo and my shell startup function cats are ASCII art of [my cat Oliver](https://theopark.me/blog/2025-11-06-framework/), many of which are taken from [ASCII Art Archive](https://www.asciiart.eu/animals/cats) or made with a help of my friend [Jonathan](https://github.com/JonathanOppenheimer)
        ```
            \/       \/
            /\_______/\
           /   o   o   \
          (  ==  ^  ==  )
           )  [Ollie]  (
          (             )
          ( (  )   (  ) )
         (__(__)___(__)__)
        ___
         | |_  _  _     o __
         | | |(/_(_)\_/ | |||
        ```
- Sketchybar: [default plugins](https://github.com/FelixKratz/SketchyBar/tree/master/plugins)
- Vim: [kickstart.vim](https://github.com/theopn/kickstart.vim)
- Wezterm: [my Wezterm config video](https://www.youtube.com/watch?v=I3ipo8NxsjY)
- [Haunted Tiles](https://github.com/theopn/haunted-tiles/) has dotfiles for my minimal, Dracula-themed i3/Sway environment.

