#!/usr/bin/env python3
"""Package four pinned thesis-writing Skills from Git submodules (stdlib only)."""
from __future__ import annotations

import hashlib
from pathlib import Path
from zipfile import ZipFile, ZIP_DEFLATED

ROOT = Path(__file__).resolve().parent
SOURCES = {
    "engineering-thesis-writing-zh": (
        "chinese-thesis-writing-skills", "skills/engineering-thesis-writing-zh"),
    "thesis-polish": (
        "graduate-thesis-polish-and-write-skill", "thesis-polish"),
    "chinese-academic-writing-cn": (
        "codex-cn-paper-skills", "chinese-academic-writing-cn"),
    "academic-paper-writing-zh": (
        "Academic_Paper_Skills_Kit_ZH_v1.0.1", "skills/academic-paper-writing-zh"),
}
MIT = {
    "engineering-thesis-writing-zh",
    "thesis-polish",
}

def content_files(base: Path):
    for path in sorted(base.rglob("*")):
        if path.is_symlink():
            raise RuntimeError(f"Refusing symlink: {path}")
        if path.is_file() and ".git" not in path.parts:
            yield path

def collect(name: str):
    repo_name, sub_path = SOURCES[name]
    repo = ROOT / "upstream" / repo_name
    source = repo / sub_path
    if not (source / "SKILL.md").is_file():
        raise FileNotFoundError(
            f"Missing {source / 'SKILL.md'}. First run: git submodule update --init --recursive"
        )
    files = [(f"{name}/{p.relative_to(source).as_posix()}", p)
             for p in content_files(source)]
    if name in MIT:
        license_file = repo / "LICENSE"
        if not license_file.is_file():
            raise FileNotFoundError(f"Missing upstream MIT LICENSE: {license_file}")
        files.append((f"{name}/LICENSE", license_file))
        notice = repo / "NOTICE.md"
        if notice.is_file():
            files.append((f"{name}/NOTICE.md", notice))
    return files

def build_zip(path: Path, entries):
    with ZipFile(path, "w", ZIP_DEFLATED, compresslevel=9) as zf:
        for archive_path, source_path in sorted(entries):
            zf.write(source_path, arcname=archive_path)

def main():
    out = ROOT / "dist"
    out.mkdir(exist_ok=True)
    all_entries = []
    bundles = []
    for name in SOURCES:
        entries = collect(name)
        individual = out / f"{name}.zip"
        build_zip(individual, entries)
        print(f"{individual.name}: {len(entries)} files")
        all_entries.extend(entries)
        bundles.append(individual)
    combined = out / "chinese-masters-thesis-skills-bundle.zip"
    build_zip(combined, all_entries)
    bundles.append(combined)
    checksums = "\n".join(
        f"{hashlib.sha256(p.read_bytes()).hexdigest()}  {p.name}"
        for p in bundles
    ) + "\n"
    (out / "SHA256SUMS.txt").write_text(checksums, encoding="utf-8")
    print(f"Created {len(bundles)} ZIPs in {out}")
    print("Note: these are local archives; upstream license terms still apply.")

if __name__ == "__main__":
    main()
