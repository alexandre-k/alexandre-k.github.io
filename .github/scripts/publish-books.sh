#!/usr/bin/env bash
# Put freshly built books on the `books` branch, which the deploy workflows copy into /docs.
#
#   .github/scripts/publish-books.sh <built> '<list from check-books.sh>'
#
# <built>/<book>/ holds the web edition of each book in the list. The branch keeps a single
# commit, so old PDFs and fonts don't pile up in the repository's history.
set -euo pipefail
built="$(realpath "$1")"
list="$2"
cd "$(dirname "$0")/../.."

work="$(mktemp -d)"
published='{}'
expected=''
if git fetch --quiet --depth 1 origin books 2>/dev/null; then
  expected="$(git rev-parse FETCH_HEAD)"
  git archive "$expected" | tar -x -C "$work"
  published="$(cat "$work/books.json")"
fi

for book in $(jq -r '.[].book' <<<"$list"); do
  for file in index.html search.json book.css cover.jpg; do
    [ -s "$built/$book/$file" ] || { echo "The build of $book has no $file" >&2; exit 1; }
  done
  compgen -G "$built/$book/*.pdf" > /dev/null || { echo "The build of $book has no PDF" >&2; exit 1; }
  rm -rf "${work:?}/docs/${book:?}"
  mkdir -p "$work/docs"
  cp -r "$built/$book" "$work/docs/$book"
done
jq --argjson list "$list" '. + ($list | map({(.book): .revision}) | add)' <<<"$published" > "$work/books.json"

message="Books: $(jq -r 'to_entries | map(.key + " " + .value[0:7]) | join(", ")' "$work/books.json")"
export GIT_INDEX_FILE="$work.index"
git --git-dir="$(git rev-parse --absolute-git-dir)" --work-tree="$work" -C "$work" add --all --force .
commit="$(git commit-tree "$(git write-tree)" -m "$message")"
git push --force-with-lease="refs/heads/books:$expected" origin "$commit:refs/heads/books"
echo "$message"
