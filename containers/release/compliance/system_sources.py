"""Stage exact Ubuntu source files in uncompressed tar volumes for offline use."""
import csv
import os
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import tempfile
import subprocess
import tarfile
from urllib.parse import urlparse
from companion import sha


def fetch(args):
    folder, row = args
    url = row["url"]
    path = urlparse(url)
    if path.scheme != "https" or path.hostname not in (
        "archive.ubuntu.com",
        "snapshot.ubuntu.com",
    ):
        raise ValueError(url)
    filename = Path(path.path).name
    dst = folder / row["sha256"]
    cache = os.getenv("SCWB_UBUNTU_CACHE")
    if cache and (Path(cache) / row["sha256"]).is_file():
        dst = Path(cache) / row["sha256"]
    if not dst.exists():
        subprocess.run(
            [
                "curl",
                "-fsSL",
                "--proto",
                "=https",
                "--proto-redir",
                "=https",
                "--max-time",
                "360",
                "--retry-all-errors",
                "--retry",
                "2",
                url,
                "-o",
                dst,
            ],
            check=True,
        )
    if dst.stat().st_size != int(row["bytes"]) or sha(dst) != row["sha256"]:
        raise ValueError("Unexpected source data for " + filename)
    return dst, filename


def build(index, output):
    output.mkdir()
    with index.open() as f:
        rows = list(csv.DictReader(f, delimiter="\t"))
    rows = [r for r in rows if r["url"]]
    with tempfile.TemporaryDirectory(dir=output) as temp, ThreadPoolExecutor(5) as pool:
        folder = Path(temp)
        part = 0
        while rows:
            part += 1
            count = 0
            with tarfile.open(output / f"ubuntu-sources-{part:02}.tar", "w") as archive:
                while rows and count + int(rows[0]["bytes"]) < 1700 * 1024 ** 2:
                    group = []
                    while (
                        rows
                        and len(group) < 12
                        and count + int(rows[0]["bytes"]) < 1700 * 1024 ** 2
                    ):
                        r = rows.pop(0)
                        group.append((folder, r))
                        count += int(r["bytes"])
                    for path, name in pool.map(fetch, group):
                        entry = archive.gettarinfo(path, arcname=name)
                        entry.uid = entry.gid = entry.mtime = 0
                        entry.uname = entry.gname = "root"
                        entry.mode = 0o644
                        with path.open("rb") as f:
                            archive.addfile(entry, f)
                    for _, r in group:
                        (folder / r["sha256"]).unlink(missing_ok=True)
                if not count:
                    raise ValueError("Source exceeds volume size")
            print("Finished volume", part, flush=True)


if __name__ == "__main__":
    build(Path(__file__).with_name("ubuntu-source.tsv"), Path("volumes"))
