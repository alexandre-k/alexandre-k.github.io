#!/usr/bin/env python3
"""Stamp local CSS and JS asset URLs in index.html with 8-char SHA-256 content hashes.

Usage:
    python3 scripts/stamp-cache.py [target_dir]

Updates `<target_dir>/index.html` idempotently:
- Adds/updates `?v=<hash>` on every local stylesheet and script tag.
- Adds/updates a `<script type="importmap">` so ES module imports inside `site.js`
  and `assets/app.js` resolve to the exact same hashed URLs (preserving singletons
  like `App.page` while keeping source files clean for Node tests).
- Maps each npm package in `.github/js-dependencies.json` (copied unchanged into
  `assets/vendor/<name>@<version>/`) by its bare name and its package.json "exports",
  so `import "page-side-agent/define"` works with no build step and a new version
  needs no change outside that file.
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
    "assets/live-sources.js": [],
    "assets/version.js": [],
    "site.js": ["assets/app.js", "assets/ai-providers.js", "assets/key-vault.js"],
}

IMPORTMAP_ENTRIES = [
    "assets/app.js",
    "assets/portfolio.js",
    "assets/ai-providers.js",
    "assets/key-vault.js",
    "assets/live-sources.js",
]


VENDOR_MANIFEST = ".github/js-dependencies.json"


def export_target(value):
    """The file an "exports" entry points a browser at, or None."""
    if isinstance(value, str):
        return value
    if isinstance(value, dict):
        for key in ("browser", "import", "default"):
            if isinstance(value.get(key), str):
                return value[key]
    return None


def vendor_imports(root: Path) -> dict[str, str]:
    """Import map entries for the vendored npm packages.

    The deploy workflows stamp a dist/ folder that has assets/vendor/ but no .github/, so
    the version list is read from this repository when the target has none.
    """
    manifest = root / VENDOR_MANIFEST
    if not manifest.is_file():
        manifest = Path(__file__).resolve().parent.parent / VENDOR_MANIFEST
    if not manifest.is_file():
        raise SystemExit(f"{VENDOR_MANIFEST} is missing, so the import map can't find the vendored packages.")
    imports: dict[str, str] = {}
    for name, version in json.loads(manifest.read_text(encoding="utf-8")).items():
        base = f"./assets/vendor/{name}@{version}/"
        pkg_file = root / "assets" / "vendor" / f"{name}@{version}" / "package.json"
        if not pkg_file.is_file():
            raise SystemExit(f"{VENDOR_MANIFEST} lists {name} {version}, but {pkg_file} is missing. Run .github/scripts/update-js-deps.sh")
        pkg = json.loads(pkg_file.read_text(encoding="utf-8"))
        exports = pkg.get("exports")
        if not isinstance(exports, dict) or not any(k.startswith(".") for k in exports):
            exports = {".": pkg.get("module") or pkg.get("main") or "index.js"}
        for key, value in exports.items():
            target = export_target(value)
            if not target:
                continue
            target = target[2:] if target.startswith("./") else target
            spec = name + key[1:]
            if "*" in key:
                # "./src/*": "./src/*" becomes a folder prefix, the only pattern import maps know.
                if key.endswith("/*") and target.endswith("/*"):
                    imports[spec[:-1]] = base + target[:-1]
                continue
            imports[spec] = base + target
    return imports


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


def build_importmap(hashes: dict[str, str], vendored: dict[str, str]) -> str:
    imports = {
        f"./{rel}": f"./{rel}?v={hashes[rel]}"
        for rel in IMPORTMAP_ENTRIES
        if rel in hashes
    }
    imports.update(vendored)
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

    importmap_tag = build_importmap(hashes, vendor_imports(root))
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
