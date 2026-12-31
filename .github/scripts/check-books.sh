#!/usr/bin/env bash
# List the books in .github/books.json whose text or design changed since the copy on the
# `books` branch was built, as a JSON list for the matrix of update-books.yml:
#   [{"book": "trailgraph", "revision": "<commit>", "repo": …, "build": …, "site": …}]
#
#   .github/scripts/check-books.sh          only the books that changed
#   .github/scripts/check-books.sh --all    every book
#
# A book's revision is the newest commit that touched one of its "sources" folders, so work
# on the rest of its repository doesn't rebuild it.
set -euo pipefail
cd "$(dirname "$0")/../.."

published='{}'
if git fetch --quiet --depth 1 origin books 2>/dev/null; then
  published="$(git show FETCH_HEAD:books.json)"
fi

stale='[]'
for book in $(jq -r 'keys[]' .github/books.json); do
  entry="$(jq --arg book "$book" '.[$book]' .github/books.json)"
  repo="$(jq -r .repo <<<"$entry")"
  branch="$(jq -r .branch <<<"$entry")"
  newest=''
  for folder in $(jq -r '.sources[]' <<<"$entry"); do
    commit="$(gh api "repos/$repo/commits?sha=$branch&path=$folder&per_page=1" --jq '.[0] | .commit.committer.date + " " + .sha')"
    if [[ "$commit" > "$newest" ]]; then newest="$commit"; fi
  done
  revision="${newest##* }"
  if [[ ! "$revision" =~ ^[0-9a-f]{40}$ ]]; then
    echo "No commit found for $book in $repo" >&2
    exit 1
  fi
  current="$(jq -r --arg book "$book" '.[$book] // ""' <<<"$published")"
  echo "$book: newest ${revision:0:7}, on the site ${current:0:7}" >&2
  if [ "${1:-}" = "--all" ] || [ "$revision" != "$current" ]; then
    stale="$(jq -c --arg book "$book" --arg revision "$revision" --argjson entry "$entry" \
      '. + [{book: $book, revision: $revision, repo: $entry.repo, build: $entry.build, site: $entry.site}]' <<<"$stale")"
  fi
done
echo "$stale"
