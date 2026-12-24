#!/bin/sh
# Brings a newer Lyn C into this folder: sh host/update.sh PATH_TO_LYN_C NEW_TAG
# Each file is merged from three sides: Lyn C as it was taken, as it is now, and as it is here. What doesn't fit is left in
# the file between <<<<<<< and >>>>>>>, and named at the end. Then: read host/CHANGES.md, make test, and set FROM below.
set -eu
FROM=v0.4.0
here=$(cd "$(dirname "$0")" && pwd)
[ $# -eq 2 ] || { sed -n '2,4p' "$0"; exit 1; }
from=$1 to=$2
git -C "$from" rev-parse -q --verify "$to^{commit}" >/dev/null || { echo "$from has no tag $to"; exit 1; }
work=$(mktemp -d)
trap 'rm -r "$work"' EXIT
clash=""
for f in "$here"/*.c "$here"/*.h; do
    n=$(basename "$f")
    git -C "$from" show "$FROM:src/$n" > "$work/old" 2>/dev/null || continue # a file of this port only
    git -C "$from" show "$to:src/$n" > "$work/new" 2>/dev/null || { echo "$n is gone from Lyn C"; continue; }
    cmp -s "$work/old" "$work/new" && continue
    git merge-file "$f" "$work/old" "$work/new" || clash="$clash $n"
    echo "$n"
done
[ -z "$clash" ] || { echo "By hand:$clash"; exit 1; }
