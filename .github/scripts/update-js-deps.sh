#!/usr/bin/env bash
# Updates the JavaScript packages the site copies from npm into assets/vendor/.
#
# The site has no build step, so each package listed in .github/js-dependencies.json is
# kept as an unchanged copy of its npm release in assets/vendor/<name>@<version>/. For each
# one with a newer release on npm, this copies the new release in, removes the old copy,
# points the site's imports at the new folder, re-stamps index.html and runs the tests.
#
# Usage: .github/scripts/update-js-deps.sh
# Run it from the repository root. It writes a summary to js-update-summary.md and
# "passed", "failed" or "none" to js-update-result. Exit code 0 means it finished.
set -uo pipefail

manifest=".github/js-dependencies.json"
summary="js-update-summary.md"
result="js-update-result"
# The files that import a vendored package by its versioned folder.
importers=(site.js assets tests README.md ARCHITECTURE.md)

names="$(node -e 'console.log(Object.keys(require(process.argv[1])).join("\n"))' "./$manifest")"
updated=()
for name in $names; do
  current="$(node -e 'console.log(require(process.argv[1])[process.argv[2]])' "./$manifest" "$name")"
  latest="$(npm view "$name" version 2>/dev/null)"
  if [ -z "$latest" ]; then
    echo "Could not read the newest version of $name from npm" >&2
    exit 1
  fi
  if [ "$latest" = "$current" ]; then
    echo "$name is up to date ($current)."
    continue
  fi
  echo "Updating $name from $current to $latest"
  tmp="$(mktemp -d)"
  # npm pack checks the tarball against the integrity hash the registry publishes.
  (cd "$tmp" && npm pack "$name@$latest" --silent > /dev/null) || { echo "Could not download $name@$latest" >&2; exit 1; }
  tar xzf "$tmp"/*.tgz -C "$tmp"
  dest="assets/vendor/$name@$latest"
  rm -rf "$dest" && mkdir -p "$dest" && cp -R "$tmp/package/." "$dest/"
  rm -rf "$tmp" "assets/vendor/$name@$current"
  # Point every import and link at the new folder.
  grep -rlF --exclude-dir=vendor "$name@$current/" "${importers[@]}" 2>/dev/null | while read -r file; do
    sed -i "s#$name@$current/#$name@$latest/#g" "$file"
  done
  node -e '
    const fs = require("fs");
    const [file, name, version] = process.argv.slice(1);
    const deps = JSON.parse(fs.readFileSync(file, "utf8"));
    deps[name] = version;
    fs.writeFileSync(file, JSON.stringify(deps, null, 2) + "\n");
  ' "$manifest" "$name" "$latest"
  updated+=("$name|$current|$latest")
done

if [ ${#updated[@]} -eq 0 ]; then
  echo "none" > "$result"
  exit 0
fi

python3 scripts/stamp-cache.py . > /dev/null
tests_ok=true
node --test "tests/*.test.mjs" > tests.log 2>&1 || tests_ok=false

{
  echo "Updates the JavaScript packages the site copies from npm into \`assets/vendor/\`:"
  echo
  for entry in "${updated[@]}"; do
    IFS="|" read -r name current latest <<< "$entry"
    echo "- [$name](https://www.npmjs.com/package/$name/v/$latest): $current → $latest"
  done
  echo
  echo "Each package is copied unchanged from its npm release (checked against the registry's integrity hash), the old copy is removed, and the site's imports point at the new folder."
  echo
  if $tests_ok; then echo "- Tests: passed ($(grep -E '^# pass' tests.log | sed 's/# //'))"; else echo "- Tests: **failed** ($(grep -E '^# fail' tests.log | sed 's/# //')). The log is below."; fi
  echo
  echo "Nothing merges by itself. Merging this deploys the new versions to GitHub Pages and Cloudflare Pages, so read the packages' release notes and try the assistant before merging."
  if ! $tests_ok; then printf '\n<details><summary>Test log</summary>\n\n```\n%s\n```\n</details>\n' "$(grep -E '^not ok|Error|expected|actual' tests.log | head -40)"; fi
} > "$summary"
rm -f tests.log

if $tests_ok; then echo "passed" > "$result"; else echo "failed" > "$result"; fi
