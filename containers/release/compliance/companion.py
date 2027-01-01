"""Prepare traceable evidence and source archives outside the image."""
from pathlib import Path
import csv
import hashlib
import os
import re
import shutil
import subprocess
import sys
import tarfile

HERE = Path(__file__).resolve().parent


def sha(path):
    with path.open("rb") as f:
        h = hashlib.sha256()
        for block in iter(lambda: f.read(1048576), b""):
            h.update(block)
        return h.hexdigest()


def read(path):
    with path.open() as f:
        return list(csv.DictReader(f, delimiter="\t"))


def sources(dest, cache):
    dest.mkdir()
    for entry in (HERE / "sources.lock").read_text().splitlines():
        digest, name, url = entry.split()
        if Path(name).name != name or not url.startswith("https://"):
            raise ValueError(name)
        target = dest / name
        if cache and (cache / name).is_file():
            shutil.copyfile(cache / name, target)
        else:
            subprocess.run(
                [
                    "curl",
                    "-fsSL",
                    "--proto",
                    "=https",
                    "--proto-redir",
                    "=https",
                    "--retry-all-errors",
                    "--retry",
                    "3",
                    "--max-time",
                    "240",
                    url,
                    "-o",
                    target,
                ],
                check=True,
            )
        if sha(target) != digest:
            raise ValueError("Upstream source changed: " + name)
    shutil.copyfile(HERE / "sources.lock", dest / "sources.lock")
    for repo in sorted(Path("sources").iterdir()):
        if repo.is_dir():
            subprocess.run(
                [
                    "git",
                    "-C",
                    repo,
                    "archive",
                    "--format=tar.gz",
                    "--prefix=" + repo.name + "/",
                    "-o",
                    (dest / (repo.name + ".tar.gz")).resolve(),
                    "HEAD",
                ],
                check=True,
            )


def report(base):
    ubuntu = {
        (r["source"], r["version"])
        for r in read(base / "ubuntu-source.tsv")
        if r["url"]
    }
    rows = []
    flags = set()
    for eco, key, version, lic, evidence in [
        ("r", "Package", "Version", "License", "notices"),
        ("python", "package", "version", "license", "paths"),
        ("system", "package", "version", "declared_licenses", "copyright"),
    ]:
        for entry in read(base / (eco + ".tsv")):
            n, v = entry[key], entry[version]
            terms = entry[lic] or entry.get("classifiers", "")
            files = entry[evidence]
            if eco == "r":
                files = "|".join(
                    entry["LibPath"] + "/" + n + "/" + x for x in files.split("|") if x
                )
            if eco == "python" and not files:
                files = "|".join(
                    p.name
                    for p in (base / "notices").glob(n.lower() + "-" + v + "-LICENSE")
                )
            if (
                eco == "system"
                and (entry["source_package"], entry["source_version"]) not in ubuntu
            ):
                flags.add((eco, n, "outside Ubuntu source index"))
            if eco == "python" and n.lower() == "triton":
                files = "opt/scworkbench_runtime_licenses/Triton/LICENSE"
            if not terms:
                flags.add((eco, n, "inspect notice for terms"))
            if not files:
                flags.add((eco, n, "no separate notice indexed"))
            if "GPL" in terms and eco != "system":
                options = [
                    base / "SOURCES" / (n + "_" + v + ".tar.gz"),
                    base / "SOURCES" / (n + ".tar.gz"),
                ]
                if not any(p.is_file() for p in options):
                    flags.add((eco, n, "source archive absent"))
            rows.append((eco, n, v, terms, files))
    for item in read(base / "gpu.tsv"):
        if item["RECORD"] != "match":
            raise ValueError("GPU file verification failed: " + item["file"])
        flags.add(("gpu", item["package"], item["evidence"]))
    for name, head, data in [
        (
            "dependencies",
            ["ecosystem", "package", "version", "terms", "notice_paths"],
            rows,
        ),
        ("review", ["ecosystem", "package", "check"], flags),
    ]:
        with (base / (name + ".tsv")).open("w") as f:
            w = csv.writer(f, delimiter="\t")
            w.writerow(head)
            w.writerows(sorted(data))
    shutil.copytree(HERE / "review", base / "review-evidence")
    shutil.copyfile(HERE / "NOTICE.md", base / "THIRD_PARTY_NOTICES.md")
    with (base / "SHA256SUMS").open("w") as f:
        for p in sorted(base.rglob("*")):
            if p.is_file() and p != base / "SHA256SUMS":
                print(sha(p), p.relative_to(base), sep="  ", file=f)


def pack(base):
    with tarfile.open("compliance.tar.gz", "w:gz", compresslevel=1) as tar:
        tar.add(base, arcname="compliance")
    print("Evidence SHA256", sha(base / "SHA256SUMS"))
    print(
        "Review compliance/review.tsv and accompanying source and licence evidence before release."
    )


if __name__ == "__main__":
    base = Path("compliance")
    cache = os.getenv("SCWB_SOURCE_CACHE")
    sources(base / "SOURCES", Path(cache) if cache else None)
    report(base)
    pack(base)
