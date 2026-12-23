#!/usr/bin/env bash
# Updates the JavaScript packages the site copies from npm into assets/vendor/.
#
# The site has no build step, so each package listed in .github/js-dependencies.json is
# kept as an unchanged copy of its npm release in assets/vendor/<name>@<version>/. The
# page finds each copy through the import map that scripts/stamp-cache.py writes into
# index.html from that same file, so the version number lives in one place.
#
# For each package, this picks the version to use: the one named on the command line,
# or else the newest release on npm that every other listed package accepts (for
# example, page-side-agent asks for connect-llm-provider "^0.5.0"). When that differs
# from the copy in assets/vendor/, it copies the release in, removes the old copy,
# updates .github/js-dependencies.json, re-stamps index.html and runs the tests.
#
# Usage, from the repository root:
#   .github/scripts/update-js-deps.sh                          # newest of each
#   .github/scripts/update-js-deps.sh page-side-agent@0.2.4    # this one at 0.2.4
# It writes a summary to js-update-summary.md and "passed", "failed" or "none" to
# js-update-result. Exit code 0 means it finished.
set -uo pipefail

manifest=".github/js-dependencies.json"
summary="js-update-summary.md"
result="js-update-result"
# Files that might still name a vendored package by its versioned folder.
importers=(index.html site.js assets tests README.md ARCHITECTURE.md _headers)

# Versions asked for on the command line: name@version (a scoped @name@version works too).
declare -A pinned=()
for arg in "$@"; do
  name="${arg%@*}"
  version="${arg##*@}"
  if [ -z "$name" ] || [ "$name" = "$arg" ] || [ -z "$version" ]; then
    echo "Give each package as name@version, not \"$arg\"" >&2
    exit 1
  fi
  pinned["$name"]="$version"
done

names="$(node -e 'console.log(Object.keys(require(process.argv[1])).join("\n"))' "./$manifest")"
for name in "${!pinned[@]}"; do
  if ! grep -qxF "$name" <<< "$names"; then
    echo "$name is not listed in $manifest" >&2
    exit 1
  fi
done

# The versions of $1 on npm within the range $2, one a line, oldest first.
versions_in_range() {
  npm view --prefer-online "$1@$2" version --json 2>/dev/null \
    | node -e 'let s="";process.stdin.on("data",d=>s+=d).on("end",()=>{if(!s.trim())return;const v=JSON.parse(s);for(const x of [].concat(v))console.log(x)})'
}

# First each package on its own: the version asked for, else npm's latest.
declare -A wanted=()
for name in $names; do
  if [ -n "${pinned[$name]:-}" ]; then
    wanted["$name"]="${pinned[$name]}"
  else
    wanted["$name"]="$(npm view --prefer-online "$name" version 2>/dev/null)"
  fi
  if [ -z "${wanted[$name]}" ]; then
    echo "Could not read the newest version of $name from npm" >&2
    exit 1
  fi
done

# Then the ranges the listed packages ask of each other.
notes=()
for dependent in $names; do
  deps="$(npm view --prefer-online "$dependent@${wanted[$dependent]}" dependencies --json 2>/dev/null)"
  [ -z "$deps" ] && continue
  while IFS=$'\t' read -r dep range; do
    [ -z "$dep" ] && continue
    grep -qxF "$dep" <<< "$names" || continue
    fits="$(versions_in_range "$dep" "$range")"
    if [ -n "${pinned[$dep]:-}" ]; then
      grep -qxF "${pinned[$dep]}" <<< "$fits" \
        || notes+=("$dependent ${wanted[$dependent]} asks for $dep $range, but $dep ${pinned[$dep]} was asked for.")
      continue
    fi
    newest="$(tail -n 1 <<< "$fits")"
    if [ -z "$newest" ]; then
      echo "No release of $dep on npm matches $range, which $dependent ${wanted[$dependent]} asks for" >&2
      exit 1
    fi
    if [ "$newest" != "${wanted[$dep]}" ]; then
      notes+=("$dep stays at $newest, the newest that $dependent ${wanted[$dependent]} accepts ($range). npm's newest is ${wanted[$dep]}.")
      wanted["$dep"]="$newest"
    fi
  done < <(node -e 'const d=JSON.parse(process.argv[1]||"{}");for(const[k,v]of Object.entries(d))console.log(k+"\t"+v)' "$deps")
done

updated=()
for name in $names; do
  current="$(node -e 'console.log(require(process.argv[1])[process.argv[2]])' "./$manifest" "$name")"
  target="${wanted[$name]}"
  if [ "$target" = "$current" ] && [ -f "assets/vendor/$name@$current/package.json" ]; then
    echo "$name is up to date ($current)."
    continue
  fi
  echo "Updating $name from $current to $target"
  tmp="$(mktemp -d)"
  # npm pack checks the tarball against the integrity hash the registry publishes.
  # --prefer-online skips npm's cached package list, so a release from minutes ago is found.
  if ! (cd "$tmp" && npm pack --prefer-online "$name@$target" --silent > /dev/null); then
    rm -rf "$tmp"
    # A release can be listed a few minutes before it can be downloaded. Keep the current
    # copy and try again on the next run, unless this version was asked for by name.
    if [ -n "${pinned[$name]:-}" ] || [ ! -f "assets/vendor/$name@$current/package.json" ]; then
      echo "Could not download $name@$target" >&2
      exit 1
    fi
    echo "Could not download $name@$target yet; keeping $current." >&2
    notes+=("$name $target is listed on npm but could not be downloaded yet, so $name stays at $current. Run the workflow again later.")
    continue
  fi
  tar xzf "$tmp"/*.tgz -C "$tmp"
  dest="assets/vendor/$name@$target"
  rm -rf "$dest" && mkdir -p "$dest" && cp -R "$tmp/package/." "$dest/"
  rm -rf "$tmp"
  [ "$current" != "$target" ] && rm -rf "assets/vendor/$name@$current"
  # Point any remaining link at the new folder (the import map is rebuilt below).
  grep -rlF --exclude-dir=vendor "$name@$current/" "${importers[@]}" 2>/dev/null | while read -r file; do
    sed -i "s#$name@$current/#$name@$target/#g" "$file"
  done
  node -e '
    const fs = require("fs");
    const [file, name, version] = process.argv.slice(1);
    const deps = JSON.parse(fs.readFileSync(file, "utf8"));
    deps[name] = version;
    fs.writeFileSync(file, JSON.stringify(deps, null, 2) + "\n");
  ' "$manifest" "$name" "$target"
  updated+=("$name|$current|$target")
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
    IFS="|" read -r name current target <<< "$entry"
    echo "- [$name](https://www.npmjs.com/package/$name/v/$target): $current → $target"
  done
  for note in "${notes[@]}"; do echo "- $note"; done
  echo
  echo "Each package is copied unchanged from its npm release (checked against the registry's integrity hash), the old copy is removed, and the import map in \`index.html\` points at the new folder."
  echo
  if $tests_ok; then echo "- Tests: passed ($(grep -E '^# pass' tests.log | sed 's/# //'))"; else echo "- Tests: **failed** ($(grep -E '^# fail' tests.log | sed 's/# //')). The log is below."; fi
  echo
  echo "Nothing merges by itself. Merging this deploys the new versions to GitHub Pages and Cloudflare Pages, so read the packages' release notes and try the assistant before merging."
  if ! $tests_ok; then printf '\n<details><summary>Test log</summary>\n\n```\n%s\n```\n</details>\n' "$(grep -E '^not ok|Error|expected|actual' tests.log | head -40)"; fi
} > "$summary"
rm -f tests.log

if $tests_ok; then echo "passed" > "$result"; else echo "failed" > "$result"; fi
