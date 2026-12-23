#!/usr/bin/env python3
"""Copy/package pinned citation skills; never execute upstream code or install dependencies."""
import argparse
import json
import hashlib
import io
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import subprocess
import tarfile
import tempfile
import zipfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
LOCK = json.loads((HERE / "sources.lock.json").read_text(encoding="utf-8"))
PIPE = "chinese-thesis-citation-pipeline"

def git(repo, *args):
    return subprocess.check_output(["git", "-C", str(repo), *args], stderr=subprocess.PIPE)

def safe_rel(name):
    p = PurePosixPath(name)
    if p.is_absolute() or not p.parts or any(x in ("..", ".git") for x in p.parts) or "\\" in name or ":" in name:
        raise ValueError(f"Unsafe archive path: {name}")
    return Path(*p.parts)

def archive_files(repo, commit, prefix, dest):
    # git archive reads committed objects only; no working-tree modifications or hooks.
    args = ["archive", "--format=tar", commit]
    if prefix:
        args += ["--", prefix, "LICENSE"]
    data = git(repo, *args)
    with tarfile.open(fileobj=io.BytesIO(data), mode="r:") as tar:
        for m in tar:
            safe_rel(m.name)
            if m.isdir():
                continue
            if not m.isfile():
                raise ValueError(f"Unexpected archive member: {m.name}")
            if prefix and m.name != "LICENSE":
                if not m.name.startswith(prefix + "/"):
                    raise ValueError(m.name)
                name = m.name[len(prefix)+1:]
            else:
                name = m.name
            out = dest / safe_rel(name)
            out.parent.mkdir(parents=True, exist_ok=True)
            if out.exists():
                raise ValueError(f"Duplicate archive member: {out}")
            out.write_bytes(tar.extractfile(m).read())

def build(dest, pipeline_only=False):
    shutil.copytree(HERE / "pipeline", dest / PIPE)
    if not pipeline_only:
        for s in LOCK["skills"]:
            if s["mode"] != "submodule":
                print("REFERENCE ONLY (not copied):", s["name"])
                continue
            if s["license"] != "MIT" or not re.fullmatch("[0-9a-f]{40}", s["commit"]):
                raise ValueError("Unexpected lock entry")
            repo = ROOT / s["submodule"]
            if not (repo / ".git").exists():
                raise ValueError(f"Missing submodule {repo}; initialize the pinned submodule first")
            if git(repo, "rev-parse", "HEAD").decode().strip() != s["commit"]:
                raise ValueError(f"HEAD does not match lock: {s['name']}")
            blob = git(repo, "rev-parse", s["commit"] + ":" + s["skill_path"]).decode().strip()
            if blob != s["skill_blob"]:
                raise ValueError(f"SKILL.md blob mismatch: {s['name']}")
            prefix = s["skill_path"].removesuffix("SKILL.md").rstrip("/")
            target = dest / s["name"]
            target.mkdir()
            archive_files(repo, s["commit"], prefix, target)
            if not (target / "LICENSE").is_file() or "MIT License" not in (target / "LICENSE").read_text(encoding="utf-8"):
                raise ValueError(f"Missing MIT notice: {s['name']}")
    manifest = {str(p.relative_to(dest)): hashlib.sha256(p.read_bytes()).hexdigest()
                for p in sorted(dest.rglob("*")) if p.is_file()}
    (dest / "SHA256.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["list", "install", "package"])
    parser.add_argument("--output", type=Path)
    parser.add_argument("--pipeline-only", action="store_true")
    args = parser.parse_args()
    if args.action == "list":
        for s in LOCK["skills"]:
            print(s["name"], s["mode"], s["commit"], s["license"])
        return
    if not args.output:
        parser.error("--output required: new directory for install, new ZIP for package")
    out = args.output.expanduser().absolute()
    if out.exists() or out.is_symlink():
        parser.error("Output already exists; refusing overwrite")
    if not out.parent.is_dir():
        parser.error("Output parent must exist")
    if args.action == "package" and out.suffix.lower() != ".zip":
        parser.error("Package output must end in .zip")
    with tempfile.TemporaryDirectory(prefix="citation-skills-") as tmp:
        stage = Path(tmp) / "bundle"
        stage.mkdir()
        build(stage, args.pipeline_only)
        if args.action == "install":
            # mkdir is exclusive; no existing skills can be overwritten.
            out.mkdir()
            for p in stage.iterdir():
                if p.is_dir():
                    shutil.copytree(p, out / p.name)
                else:
                    shutil.copy2(p, out / p.name)
        else:
            with zipfile.ZipFile(out, "x", compression=zipfile.ZIP_DEFLATED) as z:
                for p in sorted(stage.rglob("*")):
                    if p.is_file():
                        z.write(p, p.relative_to(stage).as_posix())
    print("Created:", out)

if __name__ == "__main__":
    main()
