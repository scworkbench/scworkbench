from pathlib import Path
import base64, csv, hashlib, importlib.metadata as m, re


def run():
    with open("gpu.tsv", "w") as stream:
        out = csv.writer(stream, delimiter="\t")
        out.writerow(["package", "version", "file", "sha256", "RECORD", "evidence"])
        for dist in sorted(m.distributions(), key=lambda d: d.name):
            name = dist.name
            if not name.startswith("nvidia-") and name not in ("torch", "triton"):
                continue
            files = dist.files or []
            license = "\n".join(
                dist.locate_file(p).read_text(errors="replace")
                for p in files
                if "license" in p.name.lower()
            )
            for p in sorted(files):
                if not (
                    re.search(r"\.so(\.|$)", p.name)
                    or (name.startswith("nvidia-") and p.suffix in (".h", ".hpp"))
                    or p.name in ("ptxas", "libdevice.10.bc", "cuobjdump", "nvdisasm")
                ):
                    continue
                with dist.locate_file(p).open("rb") as f:
                    h = hashlib.file_digest(f, "sha256")
                matched = (
                    p.hash
                    and p.hash.mode == "sha256"
                    and p.hash.value
                    == base64.urlsafe_b64encode(h.digest()).decode().rstrip("=")
                )
                token = re.sub(r"\.so(\..*)?$", ".so", p.name)
                reason = "review"
                if name.startswith("nvidia-nccl"):
                    reason = "NCCL notice"
                elif name.startswith(("nvidia-cudnn", "nvidia-cusparselt")):
                    reason = "component supplement, check versioned suffix"
                elif (
                    name.startswith("nvidia-")
                    and token.endswith(".so")
                    and token in license
                ):
                    reason = "name in shipped CUDA terms"
                elif name.startswith(("torch", "triton")):
                    reason = "check vendored components"
                out.writerow(
                    [
                        name,
                        dist.version,
                        str(p),
                        h.hexdigest(),
                        "match" if matched else "unverified",
                        reason,
                    ]
                )


if __name__ == "__main__":
    run()
