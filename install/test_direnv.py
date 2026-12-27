"""Exercise the actual interactive Zsh hooks in an isolated home."""

from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


@unittest.skipUnless(shutil.which("direnv") and shutil.which("zsh"), "requires direnv and zsh")
class DirenvTests(unittest.TestCase):
    def test_first_entry_and_replacement(self):
        config = Path(__file__).resolve().parents[1] / "home/.config"
        with tempfile.TemporaryDirectory() as directory:
            home = Path(directory)
            shutil.copytree(config / "direnv", home / ".config/direnv")
            result = subprocess.run(["zsh", "-fic", """
                set -e
                source "$1"
                [[ ! -e nable-solutions && -z $EXPO_TOKEN ]]
                git init -q nable-solutions
                mkdir nable-solutions/subdir
                cd nable-solutions/subdir
                git check-ignore -q ../.envrc
                [[ -z $EXPO_TOKEN$SENTRY_AUTH_TOKEN ]]

                mkdir -p ~/.config/nable/{expo,sentry}
                print expo > ~/.config/nable/expo/token
                print sentry > ~/.config/nable/sentry/auth-token
                _direnv_hook
                [[ $EXPO_TOKEN == expo && $SENTRY_AUTH_TOKEN == sentry ]]
                cd ~
                [[ -z $EXPO_TOKEN$SENTRY_AUTH_TOKEN ]]
                cd nable-solutions
                [[ $EXPO_TOKEN == expo && $SENTRY_AUTH_TOKEN == sentry ]]
                cd ~

                rm nable-solutions/.envrc
                print 'export UNTRUSTED=1' > nable-solutions/.envrc
                cd nable-solutions || true
                [[ -z $UNTRUSTED$EXPO_TOKEN$SENTRY_AUTH_TOKEN ]]
            """, "zsh", config / "shell/zsh/direnv"], cwd=home, capture_output=True,
                env={"HOME": directory, "PATH": "/usr/bin", "TERM": "dumb", "EXPO_TOKEN": "old"})
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertIn(b"blocked", result.stderr)
