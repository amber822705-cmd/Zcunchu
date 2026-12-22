#!/usr/bin/env python3
"""Install four upstream skills and the combined pipeline into Codex skill directories."""
from __future__ import annotations

import argparse
from pathlib import Path
import shutil

ROOT = Path(__file__).resolve().parent.parent
SOURCES = {
    "engineering-thesis-writing-zh": ROOT / "thesis-skills/upstream/chinese-thesis-writing-skills/skills/engineering-thesis-writing-zh",
    "thesis-polish": ROOT / "thesis-skills/upstream/graduate-thesis-polish-and-write-skill/thesis-polish",
    "chinese-academic-writing-cn": ROOT / "thesis-skills/upstream/codex-cn-paper-skills/chinese-academic-writing-cn",
    "academic-paper-writing-zh": ROOT / "thesis-skills/upstream/Academic_Paper_Skills_Kit_ZH_v1.0.1/skills/academic-paper-writing-zh",
}
PIPELINE = ROOT / ".agents/skills/chinese-masters-thesis-pipeline"

def copy_one(source: Path, destination: Path, force: bool) -> str:
    if not (source / "SKILL.md").is_file():
        raise FileNotFoundError(f"Cannot find {source / 'SKILL.md'}; run git submodule update --init --recursive")
    if destination.resolve() == source.resolve():
        return "already installed"
    if destination.exists() and not force:
        return "already exists (use --force to replace)"
    if destination.exists():
        if destination.is_symlink():
            raise RuntimeError(f"Refusing to replace symlink: {destination}")
        if not destination.is_dir():
            raise RuntimeError(f"Destination is not a folder: {destination}")
        shutil.rmtree(destination)
    shutil.copytree(source, destination, symlinks=False)
    return "installed"

def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--scope", choices=("repo", "user"), default="repo",
                   help="repo: current GitHub checkout; user: ~/.agents/skills")
    p.add_argument("--force", action="store_true", help="replace an existing skill folder")
    args = p.parse_args()
    dest = ROOT / ".agents/skills" if args.scope == "repo" else Path.home() / ".agents/skills"
    dest.mkdir(parents=True, exist_ok=True)
    for name, source in [*SOURCES.items(), ("chinese-masters-thesis-pipeline", PIPELINE)]:
        target = dest / name
        status = copy_one(source, target, args.force)
        print(f"{name}: {status} -> {target}")
    print("\nRestart Codex, then invoke: $chinese-masters-thesis-pipeline")

if __name__ == "__main__":
    main()
