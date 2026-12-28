"""Test the permanent boot policy in temporary trees without building images."""
import importlib.machinery
import importlib.util
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

from link_tree import deploy

REPO = Path(__file__).resolve().parents[1]
ETC = REPO / 'root/etc'
loader = importlib.machinery.SourceFileLoader('link_root', str(REPO / 'install/link-root'))
link_root = importlib.util.module_from_spec(importlib.util.spec_from_loader(loader.name, loader))
loader.exec_module(link_root)


class BootTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.etc = self.root / 'etc'
        self.esp = self.enterContext(patch.object(link_root, 'subprocess'))
        self.esp.check_output.return_value = '/boot'
        (self.root / 'boot').mkdir()
        (self.root / 'boot/vmlinuz-linux').touch()
        self.module = self.root / 'usr/lib/grub/x86_64-efi/blsuki.mod'
        self.module.parent.mkdir(parents=True)
        self.module.touch()
        (self.etc / 'kernel').mkdir(parents=True)
        (self.etc / 'kernel/cmdline').write_text('root=UUID=local rw\n')
        (self.etc / 'grub.d').mkdir()
        (self.etc / 'grub.d/15_uki').write_text('  uki\n')
        self.base = self.etc / 'mkinitcpio.conf'

    def test_static_hooks_reproduce_arch_defaults_on_both_layouts(self):
        for hooks in ('base udev keymap consolefont block filesystems fsck', 'base systemd sd-vconsole'):
            self.base.write_text(f'HOOKS=({hooks})\n')
            link_root.check_boot_config(REPO, self.root)
            value = subprocess.check_output(
                ['bash', '-c', '. "$1"; . "$2"; echo "${HOOKS[*]}"', 'test', self.base,
                 ETC / 'mkinitcpio.conf.d/95-systemd.conf'], text=True)
            self.assertEqual(value.strip(), 'base systemd autodetect microcode modconf kms keyboard '
                                            'sd-vconsole block filesystems fsck')

    def test_storage_hooks_are_flagged_before_deployment(self):
        self.base.write_text('HOOKS=(base udev encrypt lvm2 filesystems)\n')
        with self.assertRaisesRegex(ValueError, 'encrypt'):
            link_root.check_boot_config(REPO, self.root)

    def test_uki_requires_local_root_and_has_fallback(self):
        self.base.write_text('HOOKS=(base systemd)\n')
        presets = self.etc / 'mkinitcpio.d'
        presets.mkdir()
        preset = ETC / 'mkinitcpio.d/linux.preset'
        (presets / 'linux.preset').symlink_to(preset)
        (self.etc / 'kernel/cmdline').write_text('quiet\n')
        with self.assertRaisesRegex(ValueError, 'root='):
            link_root.check_boot_config(REPO, self.root)
        (self.etc / 'kernel/cmdline').write_text('root=UUID=local rw\n')
        link_root.check_boot_config(REPO, self.root)
        subprocess.run(['bash', '-ec', '. "$1"; [[ "${PRESETS[*]}" == "default fallback" '
                        '&& "$default_uki" != "$fallback_uki" && "$fallback_options" == "-S autodetect" ]]',
                        'test', preset], check=True)

    def test_wrong_esp_or_missing_grub_package_stops_deployment(self):
        self.esp.check_output.return_value = '/efi'
        with self.assertRaisesRegex(ValueError, 'EFI system partition'):
            link_root.check_boot_config(REPO, self.root)
        self.esp.check_output.return_value = '/boot'
        self.module.unlink()
        with self.assertRaisesRegex(ValueError, 'GRUB'):
            link_root.check_boot_config(REPO, self.root)

    def test_fresh_install_without_grub_or_uki_keeps_only_disk_options(self):
        (self.etc / 'grub.d/15_uki').unlink()
        (self.etc / 'grub.d/10_linux').touch(mode=0o755)
        (self.etc / 'kernel/cmdline').unlink()
        self.base.write_text('HOOKS=(base udev keymap consolefont block filesystems fsck)\n')
        (self.root / 'proc').mkdir()
        (self.root / 'proc/cmdline').write_text(
            'BOOT_IMAGE=/vmlinuz-linux root=PARTUUID=local rw rootflags=subvol=@ '
            'initrd=/initramfs-linux.img single zswap.enabled=1\n')
        self.assertEqual(link_root.check_boot_config(REPO, self.root),
                         'root=PARTUUID=local rw rootflags=subvol=@\n')
        self.assertFalse((self.etc / 'kernel/cmdline').exists())

    def test_secure_boot_requires_signing_plan(self):
        flags = self.root / 'sys/firmware/efi/efivars'
        flags.mkdir(parents=True)
        (flags / 'SecureBoot-test').write_bytes(b'\x06\0\0\0\x01')
        with self.assertRaisesRegex(ValueError, 'Secure Boot'):
            link_root.check_boot_config(REPO, self.root)

    def test_grub_generator_enables_native_uki_discovery(self):
        menu = subprocess.check_output(['sh', REPO / 'install/lib/15_uki'], text=True)
        self.assertIn('  uki\n', menu)
        subprocess.run(['grub-script-check'], input=menu, text=True, check=True)

    def test_shared_install_leaves_device_profiles_alone(self):
        self.base.write_text('HOOKS=(base systemd)\n')
        profiles = REPO / 'profiles'
        with patch('builtins.print'):
            link_root.install_root(REPO, destination=self.root)
            for name in ('desktop', 'framework-laptop', 'asus-expertbook'):
                tree = profiles / name / 'root'
                files = [p.relative_to(tree) for p in tree.rglob('*') if p.is_file()]
                for path in files:
                    self.assertFalse(os.path.lexists(self.root / path), path)
                deploy(tree, self.root, default_copy_mode=0o644)
                link_root.install_root(REPO, destination=self.root)
                for path in files:
                    target = self.root / path
                    self.assertFalse(target.is_symlink())
                    self.assertEqual(target.read_bytes(), (tree / path).read_bytes())
                    target.unlink()

    def test_device_hooks_rebuild_both_images_and_only_asus_updates_grub(self):
        sudo = self.root / 'sudo'
        sudo.write_text('#!/bin/sh\necho "$@"\n')
        sudo.chmod(0o755)
        for name in ('desktop', 'framework-laptop', 'asus-expertbook'):
            with self.subTest(profile=name):
                profile = REPO / 'profiles' / name
                commands = subprocess.check_output(
                    [profile / 'post-apply'], cwd=profile, env={'PATH': str(self.root)},
                    text=True).splitlines()
                self.assertIn('systemctl restart systemd-vconsole-setup.service', commands)
                self.assertIn('mkinitcpio -P', commands)
                for image in ('arch-linux.efi', 'arch-linux-fallback.efi'):
                    self.assertIn(f'grub-file --is-x86_64-efi /boot/EFI/Linux/{image}', commands)
                self.assertEqual('grub-mkconfig -o /boot/grub/grub.cfg' in commands,
                                 name == 'asus-expertbook')

    def test_expertbook_grub_options_match_the_profile_kernel_options(self):
        etc = REPO / 'profiles/asus-expertbook/root/etc'
        config = etc / 'default/grub.d/91-asus-expertbook.cfg'
        result = subprocess.check_output([
            'sh', '-ec', 'GRUB_CMDLINE_LINUX_DEFAULT="quiet asus_wmi.fnlock_default=1"; '
            '. "$1"; . "$1"; echo "$GRUB_GFXMODE $GRUB_CMDLINE_LINUX_DEFAULT"',
            'test', config], text=True)
        options = (etc / 'cmdline.d/91-asus-expertbook.conf').read_text().split()
        self.assertEqual(result.split(), ['1920x1080', 'quiet', *options])

    def test_grub_selects_regular_uki_and_reuses_settings_once(self):
        config = ETC / 'default/grub.d/90-dotfiles.cfg'
        source = config.read_text().replace('/etc/default/grub.d/90-dotfiles.cfg', str(config))
        result = subprocess.check_output([
            'bash', '-ec', '. "$1"\nGRUB_DEFAULT=0\nGRUB_CMDLINE_LINUX_DEFAULT="quiet zswap.enabled=1"\n'
            + source * 2 + '[[ "$GRUB_DEFAULT" == "${default_uki##*/}" ]]\necho "$GRUB_CMDLINE_LINUX_DEFAULT"',
            'test', ETC / 'mkinitcpio.d/linux.preset'], text=True)
        options = (ETC / 'cmdline.d/90-dotfiles.conf').read_text().split()
        self.assertIn('mitigations=off', options)
        self.assertEqual(result.split(), ['quiet', *options])


if __name__ == '__main__':
    unittest.main()
