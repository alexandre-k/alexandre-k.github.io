#!/usr/bin/env python3
"""Stamp local CSS and JS asset URLs in index.html with 8-char SHA-256 content hashes.

Usage:
    python3 scripts/stamp-cache.py [target_dir]

Updates `<target_dir>/index.html` idempotently:
- Adds/updates `?v=<hash>` on every local stylesheet and script tag.
- Adds/updates a `<script type="importmap">` so ES module imports inside `site.js`
  and `assets/app.js` resolve to the exact same hashed URLs (preserving singletons
  like `App.page` while keeping source files clean for Node tests).
"""

import hashlib
import json
import re
import sys
from pathlib import Path

STYLESHEETS = [
    "assets/style.css",
    "assets/redesign.css",
]

CLASSIC_SCRIPTS = [
    "assets/data.js",
    "assets/i18n.js",
    "assets/globe.js",
]

# Ordered topologically so transitive dependencies are hashed before importers.
MODULE_DEPS = {
    "assets/portfolio.js": [],
    "assets/app.js": ["assets/portfolio.js"],
    "assets/ai-providers.js": [],
    "assets/key-vault.js": [],
    "assets/llm-connect.js": ["assets/ai-providers.js"],
    "assets/version.js": [],
    "site.js": ["assets/app.js", "assets/ai-providers.js", "assets/key-vault.js", "assets/llm-connect.js"],
}

IMPORTMAP_ENTRIES = [
    "assets/app.js",
    "assets/portfolio.js",
    "assets/ai-providers.js",
    "assets/key-vault.js",
    "assets/llm-connect.js",
]


def file_digest(path: Path, dep_hashes: list[str]) -> str:
    h = hashlib.sha256()
    h.update(path.read_bytes())
    for dep_hash in dep_hashes:
        h.update(b"\0")
        h.update(dep_hash.encode("ascii"))
    return h.hexdigest()[:8]


def compute_hashes(root: Path) -> dict[str, str]:
    hashes: dict[str, str] = {}
    for rel in [*STYLESHEETS, *CLASSIC_SCRIPTS]:
        p = root / rel
        if p.is_file():
            hashes[rel] = file_digest(p, [])
    for rel, deps in MODULE_DEPS.items():
        p = root / rel
        if p.is_file():
            dep_hashes = [hashes[d] for d in deps if d in hashes]
            hashes[rel] = file_digest(p, dep_hashes)
    return hashes


def stamp_attr(html: str, tag_kind: str, attr: str, rel: str, digest: str) -> str:
    # Matches href="assets/foo.css" or href="assets/foo.css?v=deadbeef"
    pattern = re.compile(
        rf'(<{tag_kind}\b[^>]*?\b{attr}="){re.escape(rel)}(?:\?v=[0-9a-f]+)?(")'
    )
    return pattern.sub(rf"\g<1>{rel}?v={digest}\g<2>", html)


def build_importmap(hashes: dict[str, str]) -> str:
    imports = {
        f"./{rel}": f"./{rel}?v={hashes[rel]}"
        for rel in IMPORTMAP_ENTRIES
        if rel in hashes
    }
    payload = json.dumps({"imports": imports}, indent=2)
    return f'<script type="importmap">\n{payload}\n</script>'


def stamp_html(root: Path) -> dict[str, str]:
    index_path = root / "index.html"
    html = index_path.read_text(encoding="utf-8")
    hashes = compute_hashes(root)

    for rel in STYLESHEETS:
        if rel in hashes:
            html = stamp_attr(html, "link", "href", rel, hashes[rel])
    for rel in [*CLASSIC_SCRIPTS, "assets/app.js", "site.js", "assets/version.js"]:
        if rel in hashes:
            html = stamp_attr(html, "script", "src", rel, hashes[rel])

    importmap_tag = build_importmap(hashes)
    importmap_re = re.compile(
        r'<script type="importmap">[\s\S]*?</script>',
        re.MULTILINE,
    )
    if importmap_re.search(html):
        html = importmap_re.sub(importmap_tag, html, count=1)
    else:
        anchor = re.search(r'<link rel="stylesheet" href="assets/style\.css(?:\?v=[0-9a-f]+)?">', html)
        if not anchor:
            raise SystemExit("Could not find assets/style.css link anchor in index.html")
        html = html[: anchor.start()] + importmap_tag + "\n" + html[anchor.start() :]

    index_path.write_text(html, encoding="utf-8")
    return hashes


def main() -> None:
    target = Path(sys.argv[1] if len(sys.argv) > 1 else ".").resolve()
    hashes = stamp_html(target)
    for rel, digest in hashes.items():
        print(f"  {rel} -> ?v={digest}")


if __name__ == "__main__":
    main()
