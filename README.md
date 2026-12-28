# akisarou dotfiles

This is the configuration of my Arch linux and other useful programs

## Packages

- **Wayland** — Sway, Waybar, Foot
- **X11** — i3, Polybar, st
- **Desktop** — Alacritty, Kitty, Nautilus, Dunst, Flameshot, Rofi
- **Browsers** — Brave, Chromium
- **Shell and tools** — Zsh, zinit, tmux, Neovim, Vim, fzf, fd, ripgrep, bat, eza, jq
- **Development** — asdf, pnpm, Docker, Docker Compose, VS Code, Android Studio
- **AI agents** — Codex, Claude Code
- **Git** — GitHub CLI, Lazygit, GitUI, delta
- **Networking** — OpenSSH, Tailscale, Wireshark
- **Virtualization** — QEMU, libvirt, virt-manager

## Installation

```sh
curl -fsSL https://raw.githubusercontent.com/AkisArou/dotfiles/main/install/bootstrap | bash
cd ~/dotfiles
./install/0-preconfig
./install/1-install-base
./install/2-install-sway  # or ./install/2-install-i3
./install/3-dotfiles
./install/4-config
```

For a **headless** machine, skip step 2 and add `--headless` to steps 1, 3 and 4.

`./install/3-dotfiles` applies the [boot configuration](install/boot.md).

## Profiles

After step 4, choose a device profile to set the Linux console font and rebuild both boot images. For example, run `./install/apply-profile framework-laptop`. Add `--dry-run` to preview the files and hook.

| Device profile | Terminus font | Other settings |
| --- | --- | --- |
| [desktop](profiles/desktop) | `ter-120n` (10×20) | Console only |
| [framework-laptop](profiles/framework-laptop) | `ter-132n` (16×32) | Turn off the power button LED immediately and at boot |
| [asus-expertbook](profiles/asus-expertbook) | `ter-128n` (14×28) | Set Fn-lock and use 1920×1080 in GRUB |

Without a device profile, the shared installer leaves the system console settings alone. Reapply your profile after editing its files. See [boot configuration](install/boot.md#device-profiles) for upgrades from the previous layout.

You can also run `./install/apply-profile laptop-server` to keep a laptop awake with the lid closed.
