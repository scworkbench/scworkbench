"""Only publish the inventory and sources that received a recorded review."""
import hashlib
from pathlib import Path
import re
import sys
import tarfile


def digest(stream):
    h = hashlib.sha256()
    for block in iter(lambda: stream.read(1024 * 1024), b""):
        h.update(block)
    return h.hexdigest()


def verify(archive, approval):
    if not re.fullmatch("[a-f0-9]{64}", approval):
        raise ValueError("Missing reviewed evidence SHA-256. See compliance/README.md.")
    with tarfile.open(archive, "r|gz") as tar:
        seen = {}
        for member in tar:
            if member.isdir():
                continue
            if (
                not member.isfile()
                or not member.name.startswith("compliance/")
                or ".." in Path(member.name).parts
            ):
                raise ValueError(member.name)
            name = member.name[len("compliance/") :]
            if name in seen:
                raise ValueError("Duplicate entry " + name)
            stream = tar.extractfile(member)
            if name == "SHA256SUMS":
                manifest = stream.read()
                seen[name] = hashlib.sha256(manifest).hexdigest()
            elif name == "ubuntu.sha256":
                volumes = stream.read()
                seen[name] = hashlib.sha256(volumes).hexdigest()
            else:
                seen[name] = digest(stream)
    if seen.pop("SHA256SUMS", None) != approval:
        raise ValueError(
            "Unreviewed release inputs. Recheck licences, notices and source availability."
        )
    expected = {
        name: h
        for h, name in (r.split("  ", 1) for r in manifest.decode().splitlines())
    }
    required = {
        "dependencies.tsv",
        "review.tsv",
        "system.tsv",
        "gpu.tsv",
        "THIRD_PARTY_NOTICES.md",
        "ubuntu.sha256",
        "ubuntu-source.tsv",
        "notices.sha256",
        "SOURCES/sources.lock",
        "SOURCES/scworkbench.tar.gz",
    }
    if expected != seen or not required.issubset(seen):
        raise ValueError("Incomplete or modified evidence archive")
    # Volume hashes are covered by the approved evidence manifest.
    if not volumes.strip():
        raise ValueError("No Ubuntu sources")
    for line in volumes.decode().splitlines():
        h, name = line.split("  ", 1)
        if not re.fullmatch("ubuntu-sources-[0-9]+[.]tar", name):
            raise ValueError("Unexpected source volume")
        with (Path(archive).parent / name).open("rb") as f:
            if digest(f) != h:
                raise ValueError("Modified source volume " + name)


if __name__ == "__main__":
    verify(sys.argv[1], sys.argv[2])
