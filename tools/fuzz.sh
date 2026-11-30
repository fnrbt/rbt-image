#!/usr/bin/env bash
# Fuzz pass: for each format, run iterations in chunks (each a separate process bounded by
# a time limit, so a hang only loses its chunk), resuming from tests/.cache/fuzz/<f>.state.
#   tools/fuzz.sh <iterations per format> [formats...]   (default: all seven formats and rendition = Rendition.make on every format)
# Set HEAVY to a wrapper (e.g. "~/Dev/browser/tools/heavy.sh -t 1800 -m 4").
# Exit 0 when no format reported a crash, hang or allocation beyond its budget.
set -uo pipefail
repo=$(cd "$(dirname "$0")/.." && pwd)
total=${1:?iterations}; shift
formats=${*:-png jpeg gif bmp ico webp heic rendition}
seed=${FUZZ_SEED:-1}
chunk=${FUZZ_CHUNK:-5000}
out=$repo/tests/.cache/fuzz
bin=$repo/tests/Rbt.Image.Tests/bin/Release/net10.0/Rbt.Image.Tests.dll
mkdir -p "$out"
status=0
for f in $formats; do
    next=0
    [ -f "$out/$f.state" ] && next=$(sed -n 's/^next=//p' "$out/$f.state")
    while [ "$next" -lt "$total" ]; do
        to=$((next + chunk)); [ $to -gt "$total" ] && to=$total
        ${HEAVY:-} dotnet "$bin" fuzz "$f" --seed "$seed" --from "$next" --to "$to" --out "$out" >> "$out/$f.log" 2>&1
        rc=$?
        [ $rc -ne 0 ] && status=1
        new=$(sed -n 's/^next=//p' "$out/$f.state" 2>/dev/null)
        # A chunk killed by the time limit wrote no state: skip past it so the pass ends.
        if [ -z "$new" ] || [ "$new" -le "$next" ]; then echo "chunk $next..$to of $f died (rc=$rc)" >> "$out/$f.log"; new=$to; status=1
            sed -i "s/^next=.*/next=$new/" "$out/$f.state" 2>/dev/null || echo "next=$new" > "$out/$f.state"; fi
        next=$new
    done
    tail -1 "$out/$f.log"
done
exit $status
