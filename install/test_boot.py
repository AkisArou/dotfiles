"""Test the permanent boot policy in temporary trees without building images."""
import importlib.machinery
import importlib.util
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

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
        (self.root / 'boot/EFI/Linux').mkdir(parents=True)
        (self.etc / 'kernel').mkdir(parents=True)
        (self.etc / 'kernel/cmdline').write_text('root=UUID=local rw\n')
        (self.etc / 'grub.d').mkdir()
        (self.etc / 'grub.d/15_uki').touch(mode=0o755)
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
        (self.etc / 'kernel/cmdline').unlink()
        with self.assertRaisesRegex(ValueError, 'root='):
            link_root.check_boot_config(REPO, self.root)
        (self.etc / 'kernel/cmdline').write_text('root=UUID=local rw\n')
        link_root.check_boot_config(REPO, self.root)
        subprocess.run(['bash', '-ec', '. "$1"; [[ "${PRESETS[*]}" == "default fallback" '
                        '&& "$default_uki" != "$fallback_uki" && "$fallback_options" == "-S autodetect" ]]',
                        'test', preset], check=True)

    def test_wrong_esp_or_traditional_grub_stops_deployment(self):
        self.esp.check_output.return_value = '/efi'
        with self.assertRaisesRegex(ValueError, 'EFI system partition'):
            link_root.check_boot_config(REPO, self.root)
        self.esp.check_output.return_value = '/boot'
        (self.etc / 'grub.d/10_linux').touch(mode=0o755)
        with self.assertRaisesRegex(ValueError, 'GRUB'):
            link_root.check_boot_config(REPO, self.root)

    def test_grub_reuses_uki_settings_once(self):
        config = ETC / 'default/grub.d/90-dotfiles.cfg'
        source = config.read_text().replace('/etc/default/grub.d/90-dotfiles.cfg', str(config))
        result = subprocess.check_output(['sh', '-ec', 'GRUB_CMDLINE_LINUX_DEFAULT="quiet zswap.enabled=1"\n'
                                          + source * 2 + 'echo "$GRUB_CMDLINE_LINUX_DEFAULT"'], text=True)
        options = (ETC / 'cmdline.d/90-dotfiles.conf').read_text().split()
        self.assertIn('mitigations=off', options)
        self.assertEqual(result.split(), ['quiet', *options])


if __name__ == '__main__':
    unittest.main()
