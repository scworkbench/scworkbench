import importlib.metadata as m, csv, pathlib, subprocess

P = pathlib.Path


def write(name, rows, columns):
    with open(name + ".tsv", "w") as f:
        w = csv.writer(f, delimiter="\t")
        w.writerow(columns)
        w.writerows(rows)


rows = []
for d in m.distributions():
    a = d.metadata
    files = [
        str(p)
        for p in (d.files or [])
        if any(x in p.name.lower() for x in ("licen", "copying", "notice", "copyright"))
        and d.locate_file(p).is_file()
    ]
    rows.append(
        [
            a["Name"],
            d.version,
            a.get("License-Expression")
            or (a.get("License") or "").split("\n")[0][:140],
            ", ".join(
                c.split(" :: ")[-1]
                for c in a.get_all("Classifier", [])
                if c.startswith("License ::")
            ),
            len(files),
            "|".join(files),
        ]
    )
write(
    "python",
    sorted(rows),
    ["package", "version", "license", "classifiers", "notice_count", "paths"],
)
out = subprocess.check_output(
    [
        "dpkg-query",
        "-W",
        "-f=${Package}\t${Version}\t${db:Status-Status}\t${source:Package}\t${source:Version}\n",
    ],
    text=True,
)
rows = []
for l in out.splitlines():
    n, v, s, src, ver = l.split("\t")
    if s != "installed":
        continue
    p = P("/usr/share/doc") / n / "copyright"
    ids = (
        set(
            x[8:].strip()
            for x in p.read_text(errors="replace").splitlines()
            if x.startswith("License:")
        )
        if p.is_file()
        else set()
    )
    rows.append([n, v, str(p) if p.is_file() else "", "|".join(sorted(ids)), src, ver])
write(
    "system",
    rows,
    [
        "package",
        "version",
        "copyright",
        "declared_licenses",
        "source_package",
        "source_version",
    ],
)
import gpu

gpu.run()
