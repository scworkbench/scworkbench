#!/usr/bin/env python3
"""Stage the exact source commits and the shared fullstack dependency recipe."""

import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
PACKAGE_PATHS = (
    "DESCRIPTION", "NAMESPACE", "LICENSE", "R", "src", "inst", "man",
    "data", "exec", "po", "tools", "vignettes", "cleanup", "configure",
    "cleanup.win", "configure.win", ".Rbuildignore",
)
RECIPE_PATHS = ("containers/apptainer", "containers/docker/Makevars",
                "containers/licenses", "scripts/prepare_bpcells_python_fork.sh",
                "third_party/patches/bpcells-python-noninteger-read.patch", "inst/ci")


def git(repo, *args, env=None):
    return subprocess.check_output(["git", "-C", repo, *args], env=env)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def lockfile():
    lock = json.loads((HERE / "sources.json").read_text())
    assert lock["schema"] == "scworkbench.image-sources.v1"
    assert lock["platform"] == "linux/amd64"
    accelerator = lock["accelerator"]
    assert accelerator["kind"] == "cuda"
    assert re.fullmatch(r"\d+\.\d+", accelerator["runtime"])
    assert accelerator["torch"].endswith("+cu" + accelerator["runtime"].replace(".", ""))
    assert re.fullmatch(r"[^@\s]+@sha256:[0-9a-f]{64}", lock["base"])
    assert {"scworkbench", "pybench", "scwbReferenceMap"} <= lock["components"].keys()
    for name, pin in lock["components"].items():
        assert re.fullmatch(r"[A-Za-z][A-Za-z0-9]*", name)
        assert pin["project"] == f"hende58/{name}"
        assert re.fullmatch(r"[0-9a-f]{40}", pin["commit"]), name
        assert re.fullmatch(r"refs/(heads|tags)/[A-Za-z0-9._/-]+", pin["ref"]), name
        if name not in {"scworkbench", "pybench"}:
            assert re.fullmatch(r"[0-9a-f]{64}", pin["manifest_file_sha256"]), name
    return lock


def fetch(name, pin, workspace):
    env = dict(os.environ, GIT_TERMINAL_PROMPT="0")
    origin = f"git@gitlab.liu.se:{pin['project']}.git"
    # CI job tokens are scoped to this HTTPS host and never written to Git config.
    if env.get("GITLAB_CI") == "true":
        import base64
        token = base64.b64encode(f"gitlab-ci-token:{env['CI_JOB_TOKEN']}".encode()).decode()
        origin = f"https://gitlab.liu.se/{pin['project']}.git"
        env.update(GIT_CONFIG_COUNT="1",
                   GIT_CONFIG_KEY_0="http.https://gitlab.liu.se/.extraHeader",
                   GIT_CONFIG_VALUE_0=f"Authorization: Basic {token}")
    repo = workspace / name
    repo.mkdir()
    git(repo, "init", "--bare", "--quiet")
    git(repo, "fetch", "--quiet", "--no-tags", "--depth=1", origin, pin["commit"], env=env)
    actual = git(repo, "rev-parse", "FETCH_HEAD^{commit}").decode().strip()
    if actual != pin["commit"]:
        raise SystemExit(f"{name}: fetched {actual}, expected {pin['commit']}")
    return repo


def runtime_tree(repo, revision):
    entries = git(repo, "ls-tree", "-rz", revision, "--", *PACKAGE_PATHS).split(b"\0")
    return [entry for entry in entries if entry and
            not entry.split(b"\t", 1)[1].startswith(b"man/") and
            not entry.lower().endswith((b".md", b".rst"))]


def stage(repo, name, pin, dest):
    rev = pin["commit"]
    paths = []
    if name == "scworkbench":
        # Keep build tooling and the checked-out pipeline separate from engine source.
        paths = git(repo, "ls-tree", "--name-only", rev, "--", *PACKAGE_PATHS).decode().splitlines()
        if runtime_tree(ROOT, "HEAD") != runtime_tree(repo, rev):
            raise SystemExit("Core package source differs from sources.json. Pin the reviewed source commit.")
    archive = git(repo, "archive", rev, "--", *paths)
    dest.mkdir()
    subprocess.run(["tar", "-xf", "-", "-C", dest], input=archive, check=True)
    if "manifest_file_sha256" in pin:
        manifest = dest / "inst/scworkbench/operation-pack.json"
        if sha(manifest.read_bytes()) != pin["manifest_file_sha256"]:
            raise SystemExit(f"{name}: source manifest digest mismatch")
    if name != "pybench":
        desc = (dest / "DESCRIPTION").read_text()
        assert re.search(rf"^Package:\s*{re.escape(name)}\s*$", desc, re.M)
        assert re.search(rf"^Version:\s*{re.escape(pin['version'])}\s*$", desc, re.M)
    return {**pin, "archive_sha256": sha(archive),
            "git_tree": git(repo, "rev-parse", f"{rev}^{{tree}}").decode().strip()}


def write_recipe(context, lock):
    fullstack = context / "fullstack"
    tools = fullstack / "build-tools"
    # Stage build tools from the reviewed pipeline checkout independently of core.
    tools.mkdir()
    archive = git(ROOT, "archive", "HEAD", "--", *RECIPE_PATHS)
    subprocess.run(["tar", "-xf", "-", "-C", tools], input=archive, check=True)
    docker = ROOT / "containers/docker"
    apptainer = tools / "containers/apptainer"
    python_lock = apptainer / "fullstack_python_requirements.lock"
    if f"torch=={lock['accelerator']['torch']}" not in python_lock.read_text().splitlines():
        raise SystemExit("CUDA Torch version differs from the Python lock")
    installer = fullstack / "install_fullstack.sh"
    subprocess.run(["python3", docker / "render_install_script.py",
                    apptainer / "scworkbench_fullstack.def", installer, "--cuda"], check=True)
    # The upstream definition runs with /bin/sh semantics. Its Docker renderer
    # uses Bash, so keep pipe failures visible in the derived installer.
    body = installer.read_text()
    body = body.replace("set -eux\n", "set -euxo pipefail\n", 1)
    for directory in ("containers", "scripts", "inst/ci"):
        body = body.replace(f"/opt/scworkbench/{directory}/", f"/opt/build-tools/{directory}/")
    body = body.replace("SCWORKBENCH_RUNTIME_KIND:-apptainer", "SCWORKBENCH_RUNTIME_KIND:-docker")
    installer.write_text(body)

    r_lock = apptainer / "fullstack_r_versions.lock.csv"
    with r_lock.open() as stream:
        reader = csv.DictReader(stream)
        fields, versions = reader.fieldnames, {row["package"]: row for row in reader}
    versions["scworkbench"].update(source_class="Pinned source",
                                   source_ref=lock["components"]["scworkbench"]["commit"],
                                   version=lock["components"]["scworkbench"]["version"])
    with r_lock.open("w") as stream:
        writer = csv.DictWriter(stream, fields)
        writer.writeheader()
        writer.writerows(versions.values())
    dcf = apptainer / "fullstack_r_dependencies.dcf"
    dcf.write_text(dcf.read_text().replace("CRANPackages: DBI,",
                                          "CRANPackages: bit64, openssl, DBI,", 1))
    overlay = context / "r-overlay"
    overlay.mkdir()
    for name, pin in lock["r_overlay"].items():
        tarball = overlay / f"{name}.tar.gz"
        subprocess.run(["curl", "--fail", "--silent", "--show-error", "--location",
                        "--retry", "2", "--max-time", "90", "--output", tarball, pin["source"]],
                       check=True)
        if sha(tarball.read_bytes()) != pin["sha256"]:
            raise SystemExit(f"{name}: R overlay source archive checksum mismatch")
    return {"r_versions_sha256": sha(r_lock.read_bytes()),
            "python_versions_sha256": sha(python_lock.read_bytes())}


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("output", type=Path, help="New directory for Git objects and build context")
    args = parser.parse_args()
    lock = lockfile()
    args.output.mkdir()
    workspace = args.output / "git"
    workspace.mkdir()
    context = args.output / "context"
    context.mkdir()
    (context / "packs").mkdir()
    (context / "fullstack").mkdir()
    receipts = {}
    for name, pin in lock["components"].items():
        repo = fetch(name, pin, workspace)
        dest = context / (f"fullstack/{name}" if name in {"scworkbench", "pybench"} else f"packs/{name}")
        receipts[name] = stage(repo, name, pin, dest)
        print(f"{name} {pin['commit']} {receipts[name]['archive_sha256']}", flush=True)
    for relative in ("fullstack/pybench/protocol/pybench-op-v2.schema.json",
                     "fullstack/scworkbench/inst/protocol/pybench-op-v2.schema.json"):
        if sha((context / relative).read_bytes()) != lock["protocol_sha256"]:
            raise SystemExit(f"Source protocol checksum mismatch: {relative}")
    dependencies = write_recipe(context, lock)
    for file in ("Dockerfile", "sources.json", "activate.R", "installed.py", "smoke.R", "gpu-smoke.R", "install.sh"):
        shutil.copy2(HERE / file, context)
    if (context / "Dockerfile").read_text().splitlines()[0] != f"ARG BASE_IMAGE={lock['base']}":
        raise SystemExit("Dockerfile default base differs from sources.json")
    (context / "source-receipt.json").write_text(json.dumps({
        "pipeline_commit": git(ROOT, "rev-parse", "HEAD").decode().strip(),
        "source_lock_sha256": sha((HERE / "sources.json").read_bytes()),
        "components": receipts,
        "dependencies": dependencies,
    }, indent=2) + "\n")


if __name__ == "__main__":
    main()
