"""Validate the allowlisted documentation package without model/data jobs."""
import argparse
import hashlib
import json
import re
import unicodedata
from pathlib import Path
from urllib.parse import unquote

ROOT = Path(__file__).resolve().parents[3]
HERE = Path(__file__).resolve().parent


def digest(data):
    return hashlib.sha256(data).hexdigest()


def anchors(text):
    seen = {}
    result = set()
    text = re.sub(r"```.*?```", "", text, flags=re.S)
    for heading in re.findall(r"^#{1,6}\s+(.+?)\s*#*\s*$", text, re.M):
        slug = "".join(
            c for c in heading.lower()
            if c in "-_ " or unicodedata.category(c)[0] in "LN"
        ).replace(" ", "-")
        n = seen.get(slug, 0)
        result.add(slug if not n else f"{slug}-{n}")
        seen[slug] = n + 1
    return result


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--canonical-methodology", type=Path)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    manifest = json.loads((HERE / "source-manifest.json").read_text())
    errors = []
    for name, item in manifest["files"].items():
        p = ROOT / name
        if not p.is_file() or digest(p.read_bytes()) != item["output_sha256"]:
            errors.append(f"Copy hash mismatch: {name}")
        elif re.search(r"/Users/|/private/tmp/|(?<!\w)/tmp/|BEGIN .*PRIVATE KEY", p.read_text()):
            errors.append(f"Nonportable/private path marker: {name}")
    scenario = manifest["existing_scenario"]
    if digest((ROOT / scenario["path"]).read_bytes()) != scenario["sha256"]:
        errors.append("Existing scenario does not equal frozen evidence")
    markdown = [ROOT / p for p in manifest["files"] if p.endswith(".md")]
    markdown.append(HERE / "README.md")
    checked = 0
    for p in markdown:
        for target in re.findall(r"\]\(([^\s)]+)\)", p.read_text()):
            if target.startswith(("https:", "http:", "t3-thread:", "mailto:")):
                continue
            checked += 1
            path, _, fragment = unquote(target).partition("#")
            dest = (p.parent / path).resolve() if path else p
            if not dest.is_relative_to(ROOT) or not dest.is_file():
                errors.append(f"Missing/outside link: {p.relative_to(ROOT)} -> {target}")
            elif fragment and fragment not in anchors(dest.read_text()):
                errors.append(f"Missing anchor: {p.relative_to(ROOT)} -> {target}")
    proof = "Portable copy matches pinned manifest"
    if args.canonical_methodology:
        original = args.canonical_methodology.read_bytes()
        if digest(original) != manifest["final_canonical_methodology_sha256"]:
            errors.append("Canonical methodology hash changed")
        source = original.decode()
        old = re.findall(r"\]\(([^\s)]+)\)", source)
        old = [s for s in old if not s.startswith(("https:", "http:", "#"))]
        new = [
            "../research/evidence/prediction-reference-portable-20261201/bounded-input-impact.json",
            "../research/evidence/prediction-reference-portable-20261201/replay-dependencies.json",
            "../research/evidence/prediction-reference-portable-20261201/feature-replica-parity.json",
            "../static/models/explorer.json",
            "../research/evidence/prediction-reference-portable-20261201/E-PREDICTION-REFERENCE-02/report.md",
        ]
        if len(old) != 5:
            errors.append("Canonical methodology link set changed")
        else:
            for a, b in zip(old, new):
                source = source.replace("](" + a + ")", "](" + b + ")")
            if source.encode() != (ROOT / "handoffs/BLOG-PREDICTION-METHODOLOGY.md").read_bytes():
                errors.append("Methodology differs beyond five allowed link destinations")
            else:
                proof = "Canonical bytes plus exactly five link substitutions equal portable bytes"
    result = {"passed": not errors, "copied_files": len(manifest["files"]),
              "local_links_and_fragments_checked": checked,
              "methodology_proof": proof, "errors": errors}
    if args.output:
        args.output.write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result, indent=2))
    raise SystemExit(bool(errors))


if __name__ == "__main__":
    main()
