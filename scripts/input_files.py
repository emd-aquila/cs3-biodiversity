"""Download and install pinned research inputs using temporary files and SHA-256."""

import hashlib
from pathlib import Path
import shutil
import subprocess
from tempfile import NamedTemporaryFile, TemporaryDirectory
from zipfile import ZipFile


def matches(path, digest):
    if not path.is_file():
        return False
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest() == digest


def download(url, destination):
    print(f"Downloading {destination.name}", flush=True)
    subprocess.run(["curl", "--fail", "--location", "--silent", "--show-error",
                    "--retry", "3", "--connect-timeout", "30",
                    "--output", str(destination), url], check=True)


def install_file(url, path, digest):
    if matches(path, digest):
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(dir=path.parent) as tmp:
        partial = Path(tmp) / path.name
        download(url, partial)
        if not matches(partial, digest):
            raise ValueError(f"Checksum mismatch for {path.name}")
        partial.replace(path)


def install_members(zipfile, members):
    """Copy only the specified members to their checked local destinations."""
    with ZipFile(zipfile) as archive:
        for name, (path, digest) in members.items():
            if matches(path, digest):
                continue
            path.parent.mkdir(parents=True, exist_ok=True)
            with NamedTemporaryFile(dir=path.parent, delete=False) as temp:
                partial = Path(temp.name)
            try:
                with archive.open(name) as source, partial.open("wb") as target:
                    shutil.copyfileobj(source, target)
                if not matches(partial, digest):
                    raise ValueError(f"Checksum mismatch for {name}")
                partial.replace(path)
            finally:
                partial.unlink(missing_ok=True)


def install_zip(url, digest, members):
    if all(matches(path, checksum) for path, checksum in members.values()):
        return
    with TemporaryDirectory() as tmp:
        package = Path(tmp) / url.split("?")[0].rsplit("/", 1)[-1]
        install_file(url, package, digest)
        install_members(package, members)
