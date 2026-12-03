#!/usr/bin/env bash
#
# Compare the buckets of a running instance with a run of the whole TAs over
# a copy of its cache, PER-CA-REVALIDATION.md, Phase 4: what partial runs left
# must be what a whole run gives. The instance is only read.
#
# Usage:
#   perf/live-check.sh ROOT WORK_DIR BIN
#
#   ROOT      root of the running instance (cache/rpki.sqlite and tals/)
#   WORK_DIR  where the copy, the run's log and the bucket dumps go
#   BIN       a build of validate-tas-bench of the same version as the instance
#
# The copy is validated as of the moment it's taken, with --reconsidered, as
# instances started with --allow-overclaiming are; set FLAGS to change that.
# It prints how many current buckets differ, apart:
#   - in payloads or publication points, which must be none;
#   - in issues, which must be none too;
#   - only in the entry, the manifest and CRL keys, the object count or the
#     next change: a whole run rebuilds a bucket from the newest manifest with
#     the same objects, a partial run doesn't (decision 6).
# A fetch that commits while the copy is taken can make a few buckets differ.
set -euo pipefail
ROOT=$1
WORK=$2
BIN=$3
FLAGS=${FLAGS:---reconsidered}

rm -rf "$WORK"
mkdir -p "$WORK/cache"
cp -r "$ROOT/tals" "$WORK/tals"
python3 - "$ROOT/cache/rpki.sqlite" "$WORK/cache/rpki.sqlite" <<'PY'
import sqlite3, sys
src = sqlite3.connect(f'file:{sys.argv[1]}?mode=ro', uri=True)
dst = sqlite3.connect(sys.argv[2]); src.backup(dst); dst.close()
PY
NOW=$(date +%s)

dump() {
    python3 - "$1" > "$2" <<'PY'
import hashlib, sqlite3, sys
c = sqlite3.connect(f'file:{sys.argv[1]}?mode=ro', uri=True)
h = lambda v: '-' if v is None else (hashlib.sha1(v).hexdigest()[:12] if isinstance(v, bytes) else str(v))
for row in c.execute('''SELECT ta_name, ski, pps, roas, aspas, spls, bgps, gbrs, state,
                               entry, mft_key, crl_key, object_count, next_change
                        FROM ca_buckets WHERE valid_to IS NULL ORDER BY ta_name, ski'''):
    print('\t'.join([row[0], row[1].hex()] + [h(v) for v in row[2:]]))
PY
}

dump "$WORK/cache/rpki.sqlite" "$WORK/before.txt"
# shellcheck disable=SC2086
"$BIN" "$WORK" 1 --now="$NOW" $FLAGS > "$WORK/run.log" 2>&1
dump "$WORK/cache/rpki.sqlite" "$WORK/after.txt"

python3 - "$WORK/before.txt" "$WORK/after.txt" <<'PY'
import sys
def load(p): return {tuple(l.split('\t')[:2]): l.rstrip('\n').split('\t')[2:] for l in open(p)}
a, b = load(sys.argv[1]), load(sys.argv[2])
both = a.keys() & b.keys()
payloads = [k for k in both if a[k][0:6] != b[k][0:6]]
issues   = [k for k in both if a[k][6] != b[k][6]]
other    = [k for k in both if a[k] != b[k] and a[k][0:7] == b[k][0:7]]
print(f"current buckets: {len(a)} before, {len(b)} after; gone {len(a.keys() - b.keys())}, new {len(b.keys() - a.keys())}")
print(f"differ in payloads or publication points: {len(payloads)}")
print(f"differ in issues: {len(issues)}")
print(f"differ only in the entry, manifest, CRL, object count or next change: {len(other)}")
for k in (payloads + issues)[:5]: print('  ', k[0], k[1])
PY
