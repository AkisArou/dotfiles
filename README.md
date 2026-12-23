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
