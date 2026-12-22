from pathlib import Path
import argparse, shutil, zipfile
ROOT = Path(__file__).resolve().parent.parent
SOURCES = {
    "research-proposal": "proposal-skills/upstream/research-skills/research-proposal",
    "fund-background-writer": "proposal-skills/upstream/Chinese-Grant-Writer-Skills/skills/fund-background-writer",
    "fund-literature-review-writer": "proposal-skills/upstream/Chinese-Grant-Writer-Skills/skills/fund-literature-review-writer",
    "fund-research-content-writer": "proposal-skills/upstream/Chinese-Grant-Writer-Skills/skills/fund-research-content-writer",
    "fund-technical-route-writer": "proposal-skills/upstream/Chinese-Grant-Writer-Skills/skills/fund-technical-route-writer",
    "nsfc-write": "proposal-skills/upstream/nsfc-agent-skills/nsfc-write",
    "nsfc-figure": "proposal-skills/upstream/nsfc-agent-skills/nsfc-figure",
    "nsfc-literature": "proposal-skills/upstream/nsfc-agent-skills/nsfc-literature",
    "nsfc-policy": "proposal-skills/upstream/nsfc-agent-skills/nsfc-policy",
    "nsfc-grant-assistant": "proposal-skills/upstream/nsfc-grant-assistant-skill/nsfc-grant-assistant",
    "ndrc-bid-assistant": "proposal-skills/upstream/nsfc-grant-assistant-skill/ndrc-bid-assistant",
    "thesis-polish": "thesis-skills/upstream/graduate-thesis-polish-and-write-skill/thesis-polish",
    "chinese-research-proposal-pipeline": ".agents/skills/chinese-research-proposal-pipeline"
}
p = argparse.ArgumentParser()
p.add_argument("action", choices=["install","package"])
p.add_argument("--scope", choices=["repo","user"], default="user")
a = p.parse_args()
for name, rel in SOURCES.items():
    if not (ROOT / rel / "SKILL.md").is_file():
        raise SystemExit("Missing " + rel + "; run git submodule update --init --recursive")
if a.action == "install":
    dest = Path.home()/".agents/skills" if a.scope == "user" else ROOT/".agents/skills"
    dest.mkdir(parents=True, exist_ok=True)
    for name, rel in SOURCES.items():
        src, target = ROOT/rel, dest/name
        if target.exists():
            print("Skipped existing:", target)
            continue
        shutil.copytree(src,target)
        print("Installed:",target)
else:
    out = ROOT/"proposal-skills/dist"
    out.mkdir(exist_ok=True)
    with zipfile.ZipFile(out/"research-proposal-skills-bundle.zip","w",zipfile.ZIP_DEFLATED) as bundle:
        for name, rel in SOURCES.items():
            src = ROOT/rel
            with zipfile.ZipFile(out/(name+".zip"),"w",zipfile.ZIP_DEFLATED) as z:
                for f in sorted(src.rglob("*")):
                    if f.is_file() and not f.is_symlink() and ".git" not in f.parts:
                        arc = name+"/"+f.relative_to(src).as_posix()
                        z.write(f,arc)
                        bundle.write(f,arc)
    print("Local archives:",out)
