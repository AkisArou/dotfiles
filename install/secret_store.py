"""Encrypted snapshots for install/secrets. Only the four STORE files enter Git."""

import hashlib
import hmac
import json
import os
from pathlib import Path
import subprocess
import tempfile


REPO = "AkisArou/dotfiles-secrets"
URL = f"git@github.com:{REPO}.git"
BUNDLE = "secrets.json.age"
RECOVERY = "recovery.key.age"
RECIPIENTS = "recipients.txt"
AUTH = "snapshot.auth"
STORE = (BUNDLE, RECOVERY, RECIPIENTS, AUTH)
CREDENTIAL = "dotfiles-secrets"


def run(*args, data=None):
    return subprocess.run(args, input=data, stdout=subprocess.PIPE, check=True).stdout


def write_private(path, data):
    with tempfile.TemporaryDirectory(dir=path.parent) as directory:
        tmp = Path(directory) / "new"
        tmp.write_bytes(data)
        tmp.chmod(0o600)
        tmp.replace(path)


def keygen():
    return subprocess.check_output(["age-keygen"], stderr=subprocess.DEVNULL)


def public_key(identity):
    return run("age-keygen", "-y", data=identity)


def seal(identity, auth_key):
    return json.dumps({"identity": identity.decode(), "auth": auth_key.hex()}).encode()


def unseal(data):
    record = json.loads(data)
    return record["identity"].encode(), bytes.fromhex(record["auth"])


def credential(action, data):
    return run("systemd-creds", "--user", "--no-ask-password",
               *(["--refuse-null"] if action == "decrypt" else []),
               f"--name={CREDENTIAL}", action, "-", "-", data=data)


def new_recovery():
    print("Protect the recovery key with a strong passphrase you can recover.", flush=True)
    identity, auth_key = keygen(), os.urandom(32)
    encrypted = run("age", "-p", data=seal(identity, auth_key))
    Path(RECOVERY).write_bytes(encrypted)
    Path(RECIPIENTS).write_bytes(public_key(identity))
    return auth_key


def add_machine(auth_key):
    identity = keygen()
    record = seal(identity, auth_key)
    encrypted = credential("encrypt", record)
    if credential("decrypt", encrypted) != record:
        raise ValueError("Could not verify the machine credential")
    with Path(RECIPIENTS).open("ab") as recipients:
        recipients.write(public_key(identity))
    return encrypted


def checkout():
    # Ignore repository-controlled symlinks, filters and unexpected files.
    run("git", "clone", "-q", "--no-checkout", "--depth=1", URL, ".")
    if not run("git", "branch", "--list"):
        return set()
    if run("git", "branch", "--show-current").strip() != b"main":
        raise ValueError("Expected the main branch")
    names = set(run("git", "ls-tree", "-r", "--name-only", "HEAD").decode().splitlines())
    if names not in ({BUNDLE}, set(STORE)):
        raise ValueError("Unexpected private repository contents")
    for name in names:
        Path(name).write_bytes(run("git", "show", f"HEAD:{name}"))
    return names


def passphrase_decrypt(name):
    data = Path(name).read_bytes()
    if not data.startswith(b"age-encryption.org/v1\n-> scrypt "):
        raise ValueError("Expected a passphrase-encrypted file")
    return run("age", "-d", data=data)


def signature(auth_key, revision):
    # Anyone with a public key can encrypt. Authenticate the entire snapshot,
    # including the recipient list, before decrypting or using it for a push.
    mac = hmac.new(auth_key, f"snapshot-v1 {revision}\n".encode(), "sha256")
    for name in (BUNDLE, RECOVERY, RECIPIENTS):
        mac.update(hashlib.sha256(Path(name).read_bytes()).digest())
    return mac.hexdigest()


def read_snapshot(machine, minimum):
    if machine.exists():
        record = credential("decrypt", machine.read_bytes())
    else:
        record = passphrase_decrypt(RECOVERY)
    identity, auth_key = unseal(record)
    number, tag = Path(AUTH).read_text().split()
    revision = int(number)
    if not hmac.compare_digest(tag, signature(auth_key, revision)):
        raise ValueError("Snapshot authentication failed")
    if revision < minimum:
        raise ValueError("Refusing an older snapshot")
    if public_key(identity) not in Path(RECIPIENTS).read_bytes().splitlines(keepends=True):
        raise ValueError("This key is no longer enrolled")
    data = run("age", "-d", "-i", "-", BUNDLE, data=identity)
    return json.loads(data), auth_key, revision


def publish(files, auth_key, revision):
    if run("gh", "api", "--hostname", "github.com", f"repos/{REPO}", "--jq", ".private").strip() != b"true":
        raise ValueError("Refusing to push to a public repository")
    encrypted = run("age", "-R", RECIPIENTS, data=json.dumps(files).encode())
    Path(BUNDLE).write_bytes(encrypted)
    Path(AUTH).write_text(f"{revision} {signature(auth_key, revision)}\n")
    run("git", "add", "--", *STORE)
    run("git", "commit", "-qm", "Update encrypted snapshot")
    run("git", "push", "--quiet", "origin", "HEAD:main")
