#!/usr/bin/env python3
"""Measure installed component bytes and dependency versions in each format."""

import hashlib
import importlib.metadata as metadata
import json
from pathlib import Path
import platform
import subprocess
import sys

ROOT = Path(__file__).resolve().parent


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def tree(root):
    files = {str(path.relative_to(root)): sha(path)
             for path in sorted(root.rglob("*"))
             if path.is_file() and "__pycache__" not in path.parts}
    if not files:
        raise SystemExit(f"Empty installed component tree: {root}")
    return hashlib.sha256(json.dumps(files, sort_keys=True).encode()).hexdigest()


lock_path = ROOT / "sources.json"
lock = json.loads(lock_path.read_text())
receipt = json.loads((ROOT / "source-receipt.json").read_text())
if sha(lock_path) != receipt["source_lock_sha256"]:
    raise SystemExit("Source lock and build receipt differ")
if platform.machine() != "x86_64" or platform.python_version() != lock["python"]:
    raise SystemExit("Platform or Python version differs from the lock")
accelerator = lock["accelerator"]
if accelerator["kind"] != "cuda" or metadata.version("torch") != accelerator["torch"]:
    raise SystemExit("Expected the pinned CUDA build of PyTorch")
metadata.distribution("nvidia-cuda-runtime-cu12")

r_metadata = subprocess.check_output([
    "Rscript", "--vanilla", "-e", """
p <- installed.packages()
cat(jsonlite::toJSON(list(version = as.character(getRversion()),
  libraries = lapply(seq_len(nrow(p)), function(i) list(Package = p[i, "Package"],
    Version = as.character(package_version(p[i, "Version"])), LibPath = p[i, "LibPath"]))),
  auto_unbox = TRUE))
"""], text=True)
r = json.loads(r_metadata)
if r["version"] != lock["r"]:
    raise SystemExit("R version differs from the lock")
libraries = {}
for package in r["libraries"]:
    libraries.setdefault(package["Package"], package)
for name, pin in lock["r_overlay"].items():
    if libraries[name]["Version"] != pin["version"]:
        raise SystemExit(f"{name} differs from the R overlay lock")

python = metadata.distribution("pybench")
observed = {}
for name, pin in lock["components"].items():
    source = receipt["components"][name]
    if any(source[field] != value for field, value in pin.items()):
        raise SystemExit(f"{name} differs from the staged source receipt")
    if name == "pybench":
        path = Path(python.locate_file("pybench"))
        version = python.version
        protocol = path / "protocol_assets/pybench-op-v2.schema.json"
        if "--build" in sys.argv:
            source_root = Path("/opt/pybench/src/pybench")
            for source_path in source_root.rglob("*.py"):
                if sha(source_path) != sha(path / source_path.relative_to(source_root)):
                    raise SystemExit(f"PyBench wheel source mismatch: {source_path}")
        if sha(protocol) != lock["protocol_sha256"]:
            raise SystemExit("Installed PyBench protocol checksum mismatch")
    else:
        package = libraries[name]
        path = Path(package["LibPath"]) / name
        version = package["Version"]
        if name == "scworkbench" and sha(path / "protocol/pybench-op-v2.schema.json") != lock["protocol_sha256"]:
            raise SystemExit("Installed scworkbench protocol checksum mismatch")
        if "manifest_file_sha256" in pin:
            manifest = path / "scworkbench/operation-pack.json"
            if sha(manifest) != pin["manifest_file_sha256"]:
                raise SystemExit(f"{name} installed manifest checksum mismatch")
    if version != pin["version"]:
        raise SystemExit(f"{name} installed version {version} differs from the lock")
    observed[name] = {**source, "installed_tree_sha256": tree(path)}

report = {
    "platform": lock["platform"],
    "accelerator": accelerator,
    "pipeline_commit": receipt["pipeline_commit"],
    "base": lock["base"],
    "source_lock_sha256": receipt["source_lock_sha256"],
    "dependency_locks": receipt["dependencies"],
    "components": observed,
    "r": r["version"],
    "python": platform.python_version(),
    "r_packages": {name: p["Version"] for name, p in libraries.items()},
    "python_distributions": {p.metadata["Name"]: p.version for p in metadata.distributions()},
    "os_packages": subprocess.check_output(
        ["dpkg-query", "-W", r"-f=${binary:Package}\t${Version}\n"], text=True
    ).splitlines(),
}
if "--verify" in sys.argv:
    if report != json.loads((ROOT / "installed.json").read_text()):
        raise SystemExit("Measured installed tuple differs from the image build receipt")
print(json.dumps(report, indent=2, sort_keys=True))
