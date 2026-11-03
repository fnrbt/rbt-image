#!/usr/bin/env bash
# Fetch a URL list (default real-urls.txt) into a directory (default tests/corpus/real, kept
# in git; re-run only to refresh). Files that fail to download are reported and skipped.
#   fetch-real.sh [list] [outdir]
set -u
here=$(cd "$(dirname "$0")" && pwd)
list=${1:-$here/real-urls.txt}
out=${2:-$here/../../tests/corpus/real}
mkdir -p "$out"
grep -v '^#' "$list" | while IFS=$'\t' read -r name url; do
    [ -n "$name" ] || continue
    if curl -sSfL -A "Mozilla/5.0 (X11; Linux x86_64) rbt-image-corpus" --max-time 60 -o "$out/$name" "$url"; then
        echo "ok   $name $(stat -c %s "$out/$name")"
    else
        echo "FAIL $name $url"; rm -f "$out/$name"
    fi
done
