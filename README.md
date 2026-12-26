# akisarou dotfiles

This is the configuration of my Arch linux and other useful programs

## Headless Arch installation

After the usual `./install/0-preconfig` step, run these from `~/dotfiles` as
your normal user. Skip both step 2 scripts (i3 and Sway).

```sh
./install/1-install-base --headless
./install/3-dotfiles --headless
./install/4-config --headless
```

Pass `--headless` on each run. Omitting it selects the desktop setup.
Headless mode keeps SSH, Wi-Fi, Tailscale, Docker, libvirt with `qemu-base`,
tmux, Neovim, the shell, development tools and coding agents. Both modes install
Brave and Chromium so you can run headless browser tests. Headless mode skips
browser profiles, extensions, default-browser settings and the rest of the
desktop setup, including GPU drivers, desktop audio and Bluetooth.
It leaves existing desktop packages, files and services in place.

To preview the file deployment only, use `./install/deploy-home --headless --dry-run`
and `./install/link-root --headless --dry-run`. The laptop lid policy is separate.

## Machine profiles

Run these commands from the repo root as your normal user to preview and apply
the laptop server profile.

```sh
./install/apply-profile laptop-server --dry-run
./install/apply-profile laptop-server
```

Each directory under `profiles/` can contain a `root/` tree copied into `/`
with `sudo`, a `home/` tree linked into your home directory, and an executable
`post-apply` hook run as your user from the profile directory after deployment.
Root files default to mode `0644`. A dry run previews deployment without running
the hook. The laptop server hook reloads `systemd-logind` so the lid policy takes
effect without a reboot.

## Packages

Wayland

- WM: sway
- Bar: waybar
- Terminal: foot

X11

- WM: i3
- Bar: polybar
- Terminal: st

Common

- Editor:
  nvim,
  vim (minimal config),
- Browsers: brave, librewolf
- Terminal: alacritty, kitty
- Filemanager: nautilus
- Notifications: dunst
- Shell: zsh
- Screenshot: flameshot

Also:

- git config
- fzf, fd, rg
- various helper scripts

### Sway terminal borders

`Super+Return` opens a local Foot terminal without a border. `Super+Shift+Return`
then `D` opens the desktop with a cyan border; `L` opens the laptop server with a
purple border. Destinations that resolve to the current machine have no border.
Other windows keep their usual Sway decorations.

The Foot launcher reads `FOOT_REMOTE_HOST` to select the destination colour:
desktop (`arch-desktop` / `$DESKTOP`) is cyan, laptop server (`laptop-server` /
`arch-laptop` / `$LAPTOP`) is purple, and `arch-framework` is green. Remote borders
are shown only as a 2px strip along the top. For example:

```sh
FOOT_REMOTE_HOST=arch-framework NO_TMUX_AUTO_ATTACH=1 ~/.config/foot/launch -e ssh arch-framework
```

The destination must be reachable through SSH. Colours are set when the terminal
opens; typing `ssh` inside an existing terminal does not change its border.

