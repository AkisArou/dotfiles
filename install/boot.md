# Boot configuration

For a new Archinstall installation, boot in UEFI mode, mount the EFI system partition at `/boot`, choose **GRUB with UKIs enabled** and install the standard `linux` kernel. [Archinstall 4.5 defaults to systemd-boot on UEFI](https://github.com/archlinux/archinstall/blob/4.5/archinstall/lib/models/bootloader.py#L37-L45), so select GRUB explicitly.

`./install/3-dotfiles` standardizes the initramfs hooks, kernel options and UKI preset. It leaves bootloader installation, partitioning and the local `root=` argument to Archinstall. A machine using traditional initramfs images needs a separate UKI migration first.

## Configuration files

| File | Purpose |
| --- | --- |
| [95-systemd.conf](../root/etc/mkinitcpio.conf.d/95-systemd.conf) | Set the complete hook order on every build. The systemd hook includes early TPM setup. The hardware decides whether TPM measurements can run. |
| [90-dotfiles.conf for mkinitcpio](../root/etc/mkinitcpio.conf.d/90-dotfiles.conf) | Include the watchdog module blacklist in early userspace. |
| [linux.preset](../root/etc/mkinitcpio.d/linux.preset) | Build `arch-linux.efi` and `arch-linux-fallback.efi` under `/boot/EFI/Linux`. The fallback omits autodetection to include more drivers. Both images contain the same kernel version. |
| [90-dotfiles.conf for the kernel](../root/etc/cmdline.d/90-dotfiles.conf) | Add the four shared arguments to the local `/etc/kernel/cmdline`. Keep the machine's `root=`, filesystem and disk identifiers outside Git. |
| [90-dotfiles.cfg](../root/etc/default/grub.d/90-dotfiles.cfg) | Read the same settings for GRUB's Linux command line and preserve the framebuffer. UKIs use the arguments embedded by mkinitcpio. |
| [ExpertBook kernel options](../profiles/asus-expertbook/root/etc/cmdline.d/91-asus-expertbook.conf) | Add the Fn-lock option automatically on the ASUS ExpertBook. The [GRUB override](../root/etc/default/grub.d/91-asus-expertbook.cfg) also sets its display resolution. |

The kernel options disable optional CPU vulnerability mitigations (`mitigations=off`), limit transparent huge pages to advised mappings (`transparent_hugepage=madvise`), disable lockup detectors (`nowatchdog`) and turn off zswap (`zswap.enabled=0`). The [kernel documentation](https://docs.kernel.org/admin-guide/kernel-parameters.html) describes the security trade-off of disabling mitigations.

## Installation and verification

1. [1-install-base](1-install-base) uses the [hardware helpers](../home/.config/shell/common/hardware) to select the CPU microcode package independently of the GPU.
2. Run `sudo ./install/link-root --dry-run` to preview system files. [link-root](link-root) checks the ESP, GRUB generators, root argument and storage hooks. A custom encrypted, RAID or LVM setup needs its own early boot hooks. Resolve any conflicts before deployment.
3. [3-dotfiles](3-dotfiles) deploys the files, runs `mkinitcpio -P` and regenerates GRUB. [link_tree.py](link_tree.py) copies the boot settings and backs up conflicting files. Repeat step 3 after changing these files. Kernel package upgrades build both images from the installed preset.
4. Check that both images built successfully before rebooting. After reboot, use `sudo ./install/check-boot` to compare the running kernel options, image contents and TPM services. The MacBook can skip TPM measurements. Use `python3 -B install/test_boot.py` to test the configuration without installing it.

The fallback covers missing drivers. Keep Arch installation media available for errors affecting both images. Secure Boot signing and additional kernel packages require their own configuration.
