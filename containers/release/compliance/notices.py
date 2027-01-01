from pathlib import Path as P
import csv, shutil, hashlib, os

out = P("notices")
out.mkdir(exist_ok=True)


def copy(p):
    if p.is_file():
        d = out / P(os.path.abspath(p)).relative_to("/")
        d.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(p, d)


for r in csv.DictReader(open("python.tsv"), delimiter="\t"):
    for p in r["paths"].split("|"):
        copy(P("/opt/pyenv/lib/python3.12/site-packages") / p)
for r in csv.DictReader(open("r.tsv"), delimiter="\t"):
    for root in (r["LibPath"],):
        for p in r["notices"].split("|"):
            copy(P(root) / r["Package"] / p)
for r in csv.DictReader(open("system.tsv"), delimiter="\t"):
    if r["copyright"]:
        copy(P(r["copyright"]))
for p in (
    "/opt/pyenv/lib/python3.12/site-packages/array_api_compat-1.15.0.dist-info/METADATA",
    "/opt/pyenv/lib/python3.12/site-packages/webencodings-0.5.1.dist-info/METADATA",
    "/opt/pyenv/lib/python3.12/site-packages/tensorboard_data_server-0.7.2.dist-info/METADATA",
):
    copy(P(p))
for p in P("/opt/scworkbench_runtime_licenses").rglob("*"):
    copy(p)
for p in P("/usr/share/common-licenses").glob("*"):
    copy(p)
for p in (P(__file__).parent / "supplement").glob("*"):
    shutil.copyfile(p, out / p.name)
with open("notices.sha256", "w") as f:
    for p in sorted(out.rglob("*")):
        if p.is_file():
            print(hashlib.sha256(p.read_bytes()).hexdigest(), p, sep="  ", file=f)
