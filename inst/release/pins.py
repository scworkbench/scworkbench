"""Synchronize generated release locks or verify the pinned public checkouts."""
import argparse, csv, hashlib, json, re, subprocess
from pathlib import Path

core = Path(__file__).resolve().parents[2]
manifest = core / "inst/distribution/manifest.json"
lock = core / "containers/apptainer/fullstack_r_versions.lock.csv"
metadata = core / "inst/release/composite_release.dcf"

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def git(path,*args):
    return subprocess.check_output(["git","-C",path,*args],text=True).strip()

def version(path):
    return re.search(r"^Version: (\S+)",(path/"DESCRIPTION").read_text(),re.M)[1]

def require(ok, label):
    if not ok:
        raise SystemExit("Release check failed for "+label)

def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sources",type=Path)
    mode=parser.add_mutually_exclusive_group()
    mode.add_argument("--fetch",action="store_true",help="Fetch exact public revisions into an empty directory")
    mode.add_argument("--update",action="store_true",help="Adopt clean package HEADs and regenerate locks")
    args=parser.parse_args()
    data=json.loads(manifest.read_text())
    packs={p["package"]:p for p in data["packs"]}
    require(len(packs)==len(data["packs"]),"duplicate pack")
    refs={**packs,**data["support"]}
    require(set(data["support"])=={"scwbClient","scwbSDK","scwbBioc","pybench"},"support set")
    with lock.open() as f:
        rows=list(csv.reader(f))
    by_name={r[0]:r for r in rows[1:]}
    for name,p in refs.items():
        require(re.fullmatch(r"scwb[A-Za-z0-9]+|pybench",name),name)
        path=args.sources/name
        pin=p["source_commit"]
        if args.fetch:
            require(re.fullmatch("[a-f0-9]{40}",pin),name)
            require(not path.exists(),str(path))
            path.mkdir(parents=True)
            git(path,"init","-q")
            git(path,"fetch","-q","--depth=1",f"https://github.com/scworkbench/{name}.git",pin)
            git(path,"checkout","-q","--detach","FETCH_HEAD")
        head=git(path,"rev-parse","HEAD")
        require(not git(path,"status","--porcelain"),name+" dirty worktree")
        if args.update:
            p["source_commit"]=head
        require(head==p["source_commit"],name+" revision")
        if name=="pybench":
            continue
        v=version(path)
        if name in packs:
            src=path/"inst/scworkbench/operation-pack.json"
            require(sha(src)==p["manifest_source_sha256"],name+" manifest, regenerate and qualify changed contracts separately")
            require(len(json.loads(src.read_text())["operations"])==p["operation_count"],name+" count")
        elif args.update:
            p["version"]=v
        require(v==p["version"],name+" version")
        if args.update:
            by_name[name][2:]=[head,v]
        require(by_name[name][2:]==[head,v],name+" R lock")
    py=refs["pybench"]["source_commit"]
    if args.update:
        data["pybench_source_commit"]=py
        by_name["scworkbench"][3]=version(core)
        with lock.open("w") as f:
            csv.writer(f,quoting=csv.QUOTE_ALL,lineterminator="\n").writerows(rows)
        manifest.write_text(json.dumps(data,indent=2)+"\n")
        fields={"ReleaseVersion":version(core),"ScworkbenchVersion":version(core),
                "PyBenchCommit":py,"RVersionLockSHA256":sha(lock),"DistributionSHA256":sha(manifest)}
        text=metadata.read_text()
        for key,v in fields.items():
            text=re.sub("^"+key+": .*",key+": "+v,text,flags=re.M)
        metadata.write_text(text)
    require(py==data["pybench_source_commit"],"PyBench")
    subprocess.run(["Rscript","--vanilla",core/"inst/ci/validate_release_metadata.R",core,args.sources/"pybench"],check=True)
    print("Verified core and",len(refs),"companion repositories")

if __name__=="__main__":
    main()
