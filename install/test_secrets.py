"""Exercise the actual Git/age workflow without GitHub, a TPM or a password prompt."""

import contextlib
import io
import json
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import secret_store as store


helper = runpy.run_path(str(Path(__file__).with_name("secrets")))


@unittest.skipUnless(shutil.which("age") and shutil.which("age-keygen"), "requires age")
class SecretsTests(unittest.TestCase):
    def setUp(self):
        stack = self.enterContext(contextlib.ExitStack())
        self.root = Path(stack.enter_context(tempfile.TemporaryDirectory()))
        self.git = self.root / "backup.git"
        self.first = self.root / "first"
        self.second = self.root / "second"
        self.token = ".config/nable/expo/token"
        self.files = {name: "fixture-" + name for name in helper["FILES"]}
        self.files[".env"] = 'HULY_WORKSPACE="test workspace"\n'
        self.output = stack.enter_context(contextlib.redirect_stdout(io.StringIO()))
        stack.enter_context(patch.dict(os.environ, {
            "HOME": str(self.root), "PATH": os.environ["PATH"],
            "GIT_AUTHOR_NAME": "Test", "GIT_AUTHOR_EMAIL": "test@example.com",
            "GIT_COMMITTER_NAME": "Test", "GIT_COMMITTER_EMAIL": "test@example.com",
        }, clear=True))
        stack.enter_context(patch.object(store, "URL", self.git.as_uri()))
        stack.enter_context(patch("builtins.input", return_value="y"))
        stack.enter_context(patch.object(store, "credential", side_effect=lambda action, data: data))
        self.run_command = store.run
        self.run_command("git", "init", "-q", "--bare", "-b", "main", self.git)
        self.recovery = {}
        stack.enter_context(patch.object(store, "run", side_effect=self.command))
        helper["restore"](self.first, self.files)

    def command(self, *args, data=None):
        if args[0] == "gh":
            return b"true"
        # Stand in for age's interactive passphrase mode only.
        if args == ("age", "-p"):
            marker = b"age-encryption.org/v1\n-> scrypt fixture"
            self.recovery[marker] = data
            return marker
        if args == ("age", "-d"):
            return self.recovery[data]
        return self.run_command(*args, data=data)

    def sync(self, home, action):
        state = home / "state"
        state.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory() as work, contextlib.chdir(work):
            helper["sync"](action, home, state)

    def test_enrollment_sync_conflict_and_recovery(self):
        self.sync(self.first, "enroll")
        self.sync(self.second, "enroll")
        self.sync(self.first, "sync")
        self.recovery, saved = {}, self.recovery
        (self.first / self.token).write_text("rotated")
        updated = self.files[".env"] + 'MACBOOK_MAC="02:00:00:00:00:01"\n'
        (self.first / ".env").write_text(updated)
        self.sync(self.first, "push")
        token = self.second / self.token
        token.write_text("local edit")
        with self.assertRaisesRegex(ValueError, "cancelled"):
            self.sync(self.second, "sync")
        self.assertEqual(token.read_text(), "local edit")
        token.write_text(self.files[self.token])
        self.sync(self.second, "sync")
        self.assertEqual(token.read_text(), "rotated")
        self.assertEqual(token.stat().st_mode & 0o777, 0o600)
        self.assertEqual((self.second / ".env").read_text(), updated)
        self.assertEqual((self.second / ".env").stat().st_mode & 0o777, 0o600)
        with patch.object(store, "checkout", side_effect=AssertionError):
            self.sync(self.second, "sync")
        token.write_text("next token")
        self.sync(self.second, "push")
        self.recovery = saved
        recovered = self.root / "recovered"
        self.sync(recovered, "enroll")
        self.assertEqual((recovered / ".env").read_text(), updated)
        self.assertEqual((recovered / self.token).read_text(), "next token")
        self.assertNotIn("next token", self.output.getvalue())

    def test_timer_applies_previously_skipped_env_but_preserves_edits(self):
        self.sync(self.first, "enroll")
        self.sync(self.second, "enroll")
        new = 'HULY_WORKSPACE="updated"'
        (self.first / ".env").write_text(new)
        self.sync(self.first, "push")
        marker = self.second / "state/last.json"
        old = json.loads(marker.read_text())
        old["env"] = old["files"].pop(".env")
        old["commit"] = json.loads((self.first / "state/last.json").read_text())["commit"]
        marker.write_text(json.dumps(old))
        env = self.second / ".env"
        env.write_text("HULY_WORKSPACE=local")
        with self.assertRaisesRegex(ValueError, "cancelled"):
            self.sync(self.second, "sync")
        self.assertEqual(env.read_text(), "HULY_WORKSPACE=local")
        env.write_text(self.files[".env"])
        self.sync(self.second, "sync")
        self.assertEqual(env.read_text(), new)

    def test_env_is_limited_to_literal_settings(self):
        for value in ("PATH=/tmp", "HULY_URL=$(id)", 'HULY_URL="x"; id',
                      "MACBOOK_MAC=invalid", "HULY_URL=a\nHULY_URL=b"):
            with self.subTest(value=value), self.assertRaises(ValueError):
                helper["validate"]({**self.files, ".env": value})

    def test_shell_reads_data_without_evaluating_it(self):
        exports = Path(__file__).resolve().parents[1] / "home/.config/shell/common/exports"
        (self.root / ".env").write_text(
            'HULY_WORKSPACE="test workspace"\nHULY_URL="$(touch executed)"\n'
            'UNEXPECTED=yes\nMACBOOK_MAC=02:00:00:00:00:01'
        )
        for shell in ("bash", "zsh"):
            with self.subTest(shell=shell):
                subprocess.run([shell, "-fc", """
                    source "$1"
                    [[ $HULY_WORKSPACE == 'test workspace' && $HULY_URL == '$(touch executed)' &&
                       $MACBOOK_MAC == 02:00:00:00:00:01 && -z $UNEXPECTED && ! -e executed ]]
                """, shell, exports], cwd=self.root, check=True)

    def test_unauthenticated_change_and_rollback_are_rejected(self):
        self.sync(self.first, "enroll")
        self.sync(self.second, "enroll")
        with contextlib.chdir(self.root):
            store.run("git", "clone", "-q", store.URL, "work")
        with contextlib.chdir(self.root / "work"):
            for name in store.STORE:
                original = Path(name).read_bytes()
                self.assertNotIn(b"fixture-.config", original)
                if name != store.AUTH:
                    Path(name).write_bytes(original + b"\n")
                    with self.assertRaisesRegex(ValueError, "authentication failed"):
                        store.read_snapshot(self.first / "state/machine.cred", 1)
                    Path(name).write_bytes(original)
            store.run("git", "checkout", "-q", "HEAD~1")
            with self.assertRaisesRegex(ValueError, "older snapshot"):
                store.read_snapshot(self.first / "state/machine.cred", 2)
