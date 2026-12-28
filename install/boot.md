# Boot configuration

For a new Archinstall installation, boot in UEFI mode, mount the EFI system partition at `/boot` and install the standard `linux` kernel. You can keep [Archinstall 4.5's default systemd-boot](https://github.com/archlinux/archinstall/blob/4.5/archinstall/lib/models/bootloader.py#L37-L45) for the first boot or choose GRUB.

**Boot order can change when you run `./install/3-dotfiles`.** After building the UKIs and GRUB menu, it registers an `ArchGRUB` EFI entry if a suitable GRUB installation is missing. It leaves the previous bootloader files in place. Check the firmware boot order if the previous loader still starts.

## Configuration files

| File | Purpose |
| --- | --- |
| [95-systemd.conf](../root/etc/mkinitcpio.conf.d/95-systemd.conf) | Set the complete hook order on every build. The systemd hook includes early TPM setup. The hardware decides whether TPM measurements can run. |
| [90-dotfiles.conf for mkinitcpio](../root/etc/mkinitcpio.conf.d/90-dotfiles.conf) | Include the watchdog module blacklist in early userspace. |
| [linux.preset](../root/etc/mkinitcpio.d/linux.preset) | Build `arch-linux.efi` and `arch-linux-fallback.efi` under `/boot/EFI/Linux`. The fallback omits autodetection to include more drivers. Both images contain the same kernel version. |
| [15_uki](lib/15_uki) | Supply GRUB's native UKI discovery command if Archinstall did not already provide it. The traditional `10_linux` generator is disabled because this preset only builds UKIs. |
| [90-dotfiles.conf for the kernel](../root/etc/cmdline.d/90-dotfiles.conf) | Add the four shared arguments to the local `/etc/kernel/cmdline`. Keep the machine's `root=`, filesystem and disk identifiers outside Git. |
| [90-dotfiles.cfg](../root/etc/default/grub.d/90-dotfiles.cfg) | Select `arch-linux.efi` by ID so menu order cannot make the fallback the default. Preserve the framebuffer and reuse the shared options for GRUB's Linux command line. |

The kernel options disable optional CPU vulnerability mitigations (`mitigations=off`), limit transparent huge pages to advised mappings (`transparent_hugepage=madvise`), disable lockup detectors (`nowatchdog`) and turn off zswap (`zswap.enabled=0`). The [kernel documentation](https://docs.kernel.org/admin-guide/kernel-parameters.html) describes the security trade-off of disabling mitigations.

## Device profiles

After the shared installation, run `./install/apply-profile` with one [device profile](../README.md#profiles). The installer copies its `root/etc/vconsole.conf` to `/etc/vconsole.conf`. The hook reloads the virtual console and [rebuilds both UKIs](lib/rebuild-ukis) so `sd-vconsole` can load the font during early boot. The GRUB menu uses a separate font.

Only `asus-expertbook` installs the [Fn-lock option](../profiles/asus-expertbook/root/etc/cmdline.d/91-asus-expertbook.conf) and [GRUB override](../profiles/asus-expertbook/root/etc/default/grub.d/91-asus-expertbook.cfg), then regenerates the GRUB menu. Profiles are additive. Applying another profile leaves unrelated files from earlier profiles in place.

**Upgrading an existing machine** — If `/etc/vconsole.conf` still points into the old `root/etc/vconsole/` directory, apply the matching profile after pulling and before the next image rebuild. On other hardware, `desktop` preserves the old default font. The old shared `/etc/default/grub.d/91-asus-expertbook.cfg` is inactive on non-ASUS machines and can be archived there.

## Installation and verification

1. [1-install-base](1-install-base) installs `grub`, `efibootmgr` and `mkinitcpio`. The [hardware helpers](../home/.config/shell/common/hardware) select the CPU microcode package independently of the GPU.
2. Run `sudo ./install/link-root --dry-run` to preview system files. [link-root](link-root) checks the ESP, kernel, GRUB support and storage hooks. It preserves an existing `/etc/kernel/cmdline`. If missing, it saves the root, filesystem and resume options from the running system. A custom encrypted, RAID or LVM setup needs its own early boot hooks.
3. [3-dotfiles](3-dotfiles) deploys the files, runs `mkinitcpio -P` and regenerates GRUB. [link_tree.py](link_tree.py) copies the boot settings and backs up conflicting files. Repeat step 3 after changing these files. Kernel package upgrades build both images from the installed preset.
4. Check that both images built successfully before rebooting. After reboot, use `sudo ./install/check-boot` to compare the running kernel options, image contents and TPM services. The MacBook can skip TPM measurements. Use `python3 -B install/test_boot.py` to test the configuration without installing it.

The fallback covers missing drivers. Keep Arch installation media available for errors affecting both images. Secure Boot signing and additional kernel packages require their own configuration.
