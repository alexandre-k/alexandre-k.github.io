#!/usr/bin/env bash
# Copies the newest agent runtime from cognizant-ai-labs/agentic-web into runtime/,
# rebuilds the network files with that version's build script, and runs the site's tests.
#
# Usage: .github/scripts/update-agent-runtime.sh <agentic-web checkout>
# Run it from the repository root. It changes runtime/, the generated agent files and
# .github/agent-runtime-version, and writes a summary to update-summary.md.
# Exit code 0 means it finished (whether or not anything changed); the summary says
# whether the build and the tests passed.
set -uo pipefail

upstream="$1"
skill="$upstream/skills/agentify-website"
summary="update-summary.md"
version_file=".github/agent-runtime-version"

if [ ! -f "$skill/runtime/index.js" ]; then
  echo "No runtime at $skill/runtime" >&2
  exit 1
fi

commit="$(git -C "$upstream" rev-parse HEAD)"
date="$(git -C "$upstream" log -1 --format=%cs)"

rm -rf runtime && cp -R "$skill/runtime" runtime || { echo "Could not copy the runtime" >&2; exit 1; }
printf '%s %s\n' "$commit" "$date" > "$version_file"

build_ok=true
node "$skill/scripts/build_network.mjs" portfolio.hocon --manifest agent-manifest.json > build.log 2>&1 || build_ok=false
tests_ok=true
node --test "tests/*.test.mjs" > tests.log 2>&1 || tests_ok=false

{
  echo "Updates \`runtime/\` to agentic-web commit \`${commit:0:7}\` (${date}), from \`skills/agentify-website/runtime\`, and rebuilds the network files with that version's build script."
  echo
  if $build_ok; then echo "- Build: passed"; else echo "- Build: **failed**. The log is below."; fi
  if $tests_ok; then echo "- Tests: passed ($(grep -E '^# pass' tests.log | sed 's/# //'))"; else echo "- Tests: **failed** ($(grep -E '^# fail' tests.log | sed 's/# //')). The log is below."; fi
  echo
  echo "Merging this deploys the new runtime to GitHub Pages and Cloudflare Pages. Before merging, open the site's preview or a local copy and try the assistant."
  if ! $build_ok; then printf '\n<details><summary>Build log</summary>\n\n```\n%s\n```\n</details>\n' "$(tail -40 build.log)"; fi
  if ! $tests_ok; then printf '\n<details><summary>Test log</summary>\n\n```\n%s\n```\n</details>\n' "$(grep -E '^not ok|Error|expected|actual' tests.log | head -40)"; fi
} > "$summary"
rm -f build.log tests.log

if $build_ok && $tests_ok; then echo "passed" > update-result; else echo "failed" > update-result; fi
