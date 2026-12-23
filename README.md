# akisarou dotfiles

This is the configuration of my Arch linux and other useful programs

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

