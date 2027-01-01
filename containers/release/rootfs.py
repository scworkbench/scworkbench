"""Stream the pinned squashfs pseudo-file into a root-owned runtime tar.

Only use after checking the base digest. Never unpack the donor into the host.
"""
import re
import sys
import io
import tarfile
from pathlib import Path

stage = Path("stage")
src = sys.stdin.buffer
library = "usr/local/lib/R/site-library"
skip = [library+"/"+p.name for p in (stage/library).iterdir()]
skip += ["opt/"+p for p in ("night28","operator-guides","exit-pins","signac-install",
         "pybench","operation_packs","distribution_installation_receipt.json")]
skip += [".singularity.d/"+p for p in ("labels.json","Singularity","bootstrap_history","runscript.help")]
# The pinned Bioconductor base includes an IDE and its service setup.
# Keep standalone pandoc, the R package rstudioapi and RStudio integrations.
skip += ["usr/lib/rstudio-server", "usr/sbin/rstudio-server", "usr/local/bin/rstudio-server",
         "etc/init.d/rstudio-server", "etc/rstudio", "etc/services.d/rstudio",
         "var/lib/rstudio-server", "var/lib/dpkg/status-old"]
seen = set()
items = []
offset = 0

def check(ok, label):
    if not ok:
        raise ValueError(label)

for raw in src:
    if raw == b"#\n":
        break
    name, attrs = re.split(r"(?<!\\) ",raw.decode().rstrip("\n"),maxsplit=1)
    name = name.replace("\\ "," ").replace("\\\\","\\")
    item = tarfile.TarInfo("." if name=="/" else name)
    check(not item.name.startswith("/") and ".." not in name.split("/"),name)
    if attrs.startswith("L "):
        item.type = tarfile.LNKTYPE
        item.linkname = attrs[2:]
    else:
        t,mtime,mode,uid,gid,*v = attrs.split(" ",5)
        item.mtime,item.mode,item.uid,item.gid = int(mtime),int(mode,8),int(uid),int(gid)
        if t=="D":
            item.type=tarfile.DIRTYPE
        elif t=="S":
            item.type=tarfile.SYMTYPE
            item.linkname=v[0]
        elif t=="R":
            item.size,start=map(int,v[0].split())
            check(start==offset,name)
            offset+=item.size
        else:
            raise ValueError(attrs)
    if item.name==".":
        item.uid=item.gid=0
        item.mode=0o755
    drop = name.startswith("opt/scw") and not name.startswith("opt/scworkbench_runtime_licenses")
    drop |= name.startswith(("root/","tmp/","var/tmp/","var/log/"))
    drop |= name.startswith("var/lib/dpkg/info/rstudio-server.")
    drop |= bool(re.fullmatch(r"etc/rc[0-6]\.d/[KS]\d+rstudio-server", name))
    drop |= any(name==x or name.startswith(x+"/") for x in skip)
    if not drop:
        seen.add(item.name)
    items.append((item,drop))

check(src.readline()==b"# START OF DATA - DO NOT MODIFY\n" and src.readline()==b"#\n","bad pseudo-file")
with tarfile.open(fileobj=sys.stdout.buffer,mode="w|",bufsize=2**20,format=tarfile.GNU_FORMAT) as tar:
    tar.copybufsize=2**20
    for item,drop in items:
        if drop:
            left=item.size
            while left:
                chunk=src.read(min(2**20,left))
                check(chunk,"truncated base")
                left-=len(chunk)
        else:
            if item.islnk():
                check(item.linkname in seen,item.linkname)
            if item.name == "var/lib/dpkg/status":
                assert item.isreg()
                records=src.read(item.size).split(b"\n\n")
                kept=[r for r in records if not r.startswith(b"Package: rstudio-server\n")]
                check(len(records)-len(kept)==1,"unexpected RStudio package count")
                data=b"\n\n".join(kept)
                item.size=len(data)
                tar.addfile(item,io.BytesIO(data))
            else:
                tar.addfile(item,src if item.isreg() else None)
    check(not src.read(1),"unexpected trailing bytes")

    def owned(item):
        item.uid=item.gid=0
        item.uname=item.gname="root"
        if not item.issym():
            item.mode=(item.mode & ~0o022) | (0o755 if item.isdir() or item.mode & 0o111 else 0o644)
        return item

    for p in sorted(stage.rglob("*")):
        name=p.relative_to(stage).as_posix()
        if name in seen:
            check(p.is_dir(),name)
            continue
        tar.add(p,arcname=name,recursive=False,filter=owned)
