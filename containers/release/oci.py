"""Index a lossless compressed tar layer in an OCI image layout."""
import hashlib
import json
from pathlib import Path

root=Path("oci")
blobs=root/"blobs/sha256"
blobs.mkdir(parents=True)
prefix="application/vnd.oci.image."
def descriptor(kind, path):
    with path.open("rb") as stream:
        h=hashlib.sha256()
        for block in iter(lambda: stream.read(1024*1024),b""):
            h.update(block)
        digest=h.hexdigest()
    result=dict(mediaType=prefix+kind,digest="sha256:"+digest,size=path.stat().st_size)
    path.rename(blobs/digest)
    return result

def store(kind,data):
    p=root/"tmp"
    p.write_text(json.dumps(data,separators=(",",":")))
    return descriptor(kind,p)

layer=descriptor("layer.v1.tar+gzip",Path("layer.gz"))
labels=json.loads(Path("stage/.singularity.d/labels.json").read_text())
env=["PATH=/opt/pyenv/bin:/usr/local/bin:/usr/bin:/bin:/usr/local/sbin:/usr/sbin:/sbin",
     "LANG=C.UTF-8","LC_ALL=C.UTF-8","HOME=/tmp"]
env += [name+"=/opt/pyenv/bin/python" for name in
        ("RETICULATE_PYTHON","SCWB_LATENT_PYTHON","SCWORKBENCH_PYBENCH_PYTHON")]
cfg=store("config.v1+json",dict(architecture="amd64",os="linux",
          config=dict(Env=env,WorkingDir="/tmp",Labels=labels,Cmd=["R","--vanilla"]),
          rootfs=dict(type="layers",diff_ids=["sha256:"+Path("diffid").read_text().split()[0]])))
image=store("manifest.v1+json",dict(schemaVersion=2,mediaType=prefix+"manifest.v1+json",config=cfg,layers=[layer]))
image["annotations"]={"org.opencontainers.image.ref.name":"candidate"}
(root/"index.json").write_text(json.dumps(dict(schemaVersion=2,manifests=[image])))
(root/"oci-layout").write_text('{"imageLayoutVersion":"1.0.0"}')
