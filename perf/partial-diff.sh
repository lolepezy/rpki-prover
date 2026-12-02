#!/usr/bin/env bash
#
# Compare a partial run with a full run over the same cache, the criterion of
# PER-CA-REVALIDATION.md, Phase 3: after a partial run the current buckets are
# the ones a full run gives, and so are the issues, metrics and publication
# points of the TAs, which are put together from the buckets.
#
# Usage:
#   perf/partial-diff.sh SOURCE_ROOT WORK_DIR BIN [SCENARIO...]
#
#   SOURCE_ROOT  root of an rpki-prover instance (cache/rpki.sqlite and tals/)
#   WORK_DIR     where the copies of the cache, the runs and their dumps go
#   BIN          a build of validate-tas-bench
#
# The cache is copied once into WORK_DIR/source.sqlite with its time in
# WORK_DIR/now, as perf/topdown-diff.sh does. Every scenario starts with two
# full runs that save the buckets, as of that time and a second later. Then
# the scenario changes the cache, and a copy of it is validated partially
# and another one fully, both a second later unless said otherwise.
#
# Scenarios (all of them by default):
#   noop         nothing changed, 1,000 buckets dirty: nothing is written
#   lost-mfts    the manifests of 50 CAs with shortcuts deleted, those CAs dirty
#   later        12 hours later, the buckets that are due dirty
#   removed      20 CA children taken out of their parents' manifest shortcuts,
#                the parents dirty
#   killed       lost-mfts, with the partial run stopped before it saves the
#                buckets; then a partial run with nothing dirty, which keeps
#                what the cache had before (the hazard of §3.7), and a full run
#   log          lost-mfts, with the change log telling which CAs changed, as
#                a fetch does (decision 6), and the partial run reading it
#   log-killed   log, with the first partial run stopped before it saves the
#                buckets, and another one after it: the log isn't seen until
#                a run commits, so it finds the same CAs
#
# DB_VERSION, if set, is the database version the copies are given, for a
# cache of an older version whose schema the build only adds to. With
# WIPE_SHORTCUTS set the manifest shortcuts are deleted too, for a cache whose
# shortcuts the build reads differently: the first run then validates every
# manifest in full. BASE_ROUNDS (2 by default) is how many full runs the
# scenario starts with.
#
# All runs are with --allow-overclaiming (--reconsidered), as in topdown-diff.sh.

set -euo pipefail

if [ $# -lt 3 ]; then
    sed -n '3,33p' "$0" | sed 's/^# \{0,1\}//'
    exit 1
fi

SOURCE_ROOT=$(realpath "$1")
WORK_DIR=$(realpath -m "$2")
BIN=$(realpath "$3")
shift 3
if [ $# -gt 0 ]; then
    SCENARIOS=("$@")
else
    SCENARIOS=(noop lost-mfts later removed killed log log-killed)
fi

mkdir -p "$WORK_DIR"
SOURCE_DB="$WORK_DIR/source.sqlite"

if [ ! -f "$SOURCE_DB" ] || [ ! -f "$WORK_DIR/now" ]; then
    echo "Copying $SOURCE_ROOT/cache/rpki.sqlite to $SOURCE_DB"
    rm -f "$SOURCE_DB" "$WORK_DIR/now"
    date +%s > "$WORK_DIR/now.tmp"
    python3 - "$SOURCE_ROOT/cache/rpki.sqlite" "$SOURCE_DB" <<'EOF'
import sqlite3, sys
src = sqlite3.connect(f'file:{sys.argv[1]}?mode=ro', uri=True)
dst = sqlite3.connect(sys.argv[2])
src.backup(dst)
dst.close()
EOF
    mv "$WORK_DIR/now.tmp" "$WORK_DIR/now"
fi
NOW=$(cat "$WORK_DIR/now")

sql() {
    python3 - "$1" "$2" <<'EOF'
import sqlite3, sys
c = sqlite3.connect(sys.argv[1])
c.execute('PRAGMA foreign_keys = ON')
for row in c.execute(sys.argv[2]):
    print('\t'.join(r.hex() if isinstance(r, bytes) else str(r) for r in row))
c.commit()
c.close()
EOF
}

# The current buckets, their blobs as hashes, so that a difference shows
# which part of a bucket it's in
dump_buckets() {
    python3 - "$1" > "$2" <<'EOF'
import hashlib, sqlite3, sys
c = sqlite3.connect(f'file:{sys.argv[1]}?mode=ro', uri=True)
def h(v):
    if v is None: return '-'
    return hashlib.sha1(v).hexdigest()[:12] if isinstance(v, bytes) else str(v)
print('\t'.join(['ta', 'ski', 'content_hash', 'parent_ski', 'cert_key', 'mft_key', 'crl_key', 'next_change',
                 'object_count', 'entry', 'state', 'pps', 'roas', 'aspas', 'spls', 'bgps', 'gbrs']))
for row in c.execute('''
        SELECT ta_name, ski, content_hash, parent_ski, cert_key, mft_key, crl_key, next_change, object_count,
               entry, state, pps, roas, aspas, spls, bgps, gbrs
        FROM ca_buckets WHERE valid_to IS NULL ORDER BY ta_name, ski'''):
    ta, ski, ch, parent = row[:4]
    print('\t'.join([ta, ski.hex(), ch.hex()[:16], parent.hex() if parent else '-'] + [h(v) for v in row[4:]]))
EOF
}

# run ROOT NAME NOW FLAGS...: a round of the bench, its output in $out
run() {
    local root=$1 name=$2 now=$3
    shift 3
    "$BIN" "$root" 1 --now="$now" --reconsidered --debug "$@" > "$out/$name.log" 2>&1 \
        || { echo "  $name failed, see $out/$name.log"; return 1; }
    printf "  %-14s %s; %s\n" "$name" \
        "$(grep -o 'wall=[0-9.]*s cpu=[0-9.]*s' "$out/$name.log" | head -1)" \
        "$(grep -o 'buckets=.*refused=[^ ]*' "$out/$name.log" | head -1)"
}

# compare NAME A B: the dumps of two runs
compare() {
    local name=$1 a=$2 b=$3
    local report="$out/$name.diff" f files=()
    : > "$report"
    for f in buckets.txt issues.txt metrics.txt repositories.txt; do
        if ! diff "$a/$f" "$b/$f" > "$report.part"; then
            files+=("$f")
            { echo "== $f"; cat "$report.part"; } >> "$report"
        fi
    done
    rm -f "$report.part"
    if [ ${#files[@]} -eq 0 ]; then
        echo "  $name: no differences"
    else
        different+=("$scenario:$name")
        echo "  $name: DIFFERENT in ${files[*]}, $(grep -c '^[<>]' "$report") lines, see $report"
    fi
}

# dump ROOT DIR: the current buckets; the issues, metrics and repositories
# of the TAs are in the dump of the run
dump() {
    mkdir -p "$2"
    dump_buckets "$1/cache/rpki.sqlite" "$2/buckets.txt"
}

# Validation workers leave the WAL to the main process, so it's checkpointed
# first, or the copy wouldn't have what the last run wrote
copy_root() {
    rm -rf "$2"
    mkdir -p "$2/cache"
    cp -r "$1/tals" "$2/tals"
    sql "$1/cache/rpki.sqlite" "PRAGMA wal_checkpoint(TRUNCATE)" > /dev/null
    cp "$1/cache/rpki.sqlite" "$2/cache/rpki.sqlite"
}

different=()
for scenario in "${SCENARIOS[@]}"; do
    echo "== $scenario"
    out="$WORK_DIR/out/$scenario"
    base="$WORK_DIR/run/$scenario-base"
    rm -rf "$out" "$WORK_DIR/run/$scenario-"*
    mkdir -p "$out" "$base/cache"
    cp -r "$SOURCE_ROOT/tals" "$base/tals"
    cp "$SOURCE_DB" "$base/cache/rpki.sqlite"
    if [ -n "${DB_VERSION:-}" ]; then
        sql "$base/cache/rpki.sqlite" "UPDATE metadata SET value = '$DB_VERSION' WHERE key = 'database-version'"
    fi
    if [ -n "${WIPE_SHORTCUTS:-}" ]; then
        for table in mft_shortcut_payload_children mft_shortcut_ca_children shortcuts mft_shortcut_meta; do
            sql "$base/cache/rpki.sqlite" "DELETE FROM $table"
        done
    fi

    # The buckets before the change. A first run changes some buckets that the
    # next one then gives differently, e.g. a CA under a manifest that's new
    # to the shortcuts is validated from its certificate, and from its
    # shortcut after that. The second one is what's compared against.
    rounds=${BASE_ROUNDS:-2}
    for round in $(seq 1 "$rounds"); do
        run "$base" "base-$round" "$((NOW + round - 1))"
    done
    dump "$base" "$out/first"

    later=$((NOW + rounds))
    dirty=()
    case "$scenario" in
        noop)
            dirty=(--dirty=random:1000) ;;
        lost-mfts|killed|log|log-killed)
            sql "$base/cache/rpki.sqlite" "SELECT aki FROM mft_shortcut_meta ORDER BY aki LIMIT 50" > "$out/dirty.txt"
            sql "$base/cache/rpki.sqlite" "
                DELETE FROM objects WHERE object_key IN (
                    SELECT object_key FROM manifest_meta WHERE aki IN (
                        SELECT aki FROM mft_shortcut_meta ORDER BY aki LIMIT 50))"
            dirty=(--dirty="$out/dirty.txt")
            case "$scenario" in log*)
                sql "$base/cache/rpki.sqlite" "
                    INSERT INTO object_changes (aki, kind)
                    SELECT aki, 0 FROM mft_shortcut_meta ORDER BY aki LIMIT 50"
                dirty=(--dirty=log) ;;
            esac ;;
        later)
            later=$((NOW + 12 * 3600 + rounds))
            dirty=(--dirty=due) ;;
        removed)
            # CA children with buckets of their own, spread over parents
            sql "$base/cache/rpki.sqlite" "
                SELECT c.aki, c.child_key FROM mft_shortcut_ca_children c
                JOIN certificates cert ON cert.object_key = c.child_key
                JOIN ca_buckets b ON b.ski = cert.ski AND b.valid_to IS NULL
                WHERE c.valid = 1
                ORDER BY c.child_key % 97, c.child_key LIMIT 20" > "$out/removed.txt"
            cut -f1 "$out/removed.txt" | sort -u > "$out/dirty.txt"
            while IFS=$'\t' read -r aki key; do
                sql "$base/cache/rpki.sqlite" \
                    "DELETE FROM mft_shortcut_ca_children WHERE aki = X'$aki' AND child_key = $key"
            done < "$out/removed.txt"
            dirty=(--dirty="$out/dirty.txt") ;;
        *)
            echo "Unknown scenario $scenario"; exit 1 ;;
    esac

    full="$WORK_DIR/run/$scenario-full"
    partial="$WORK_DIR/run/$scenario-partial"
    copy_root "$base" "$full"
    copy_root "$base" "$partial"
    rm -rf "$base"

    run "$full" full "$later" --dump="$out/full"
    dump "$full" "$out/full"
    rm -rf "$full"

    if [ "$scenario" = log-killed ]; then
        run "$partial" killed "$later" "${dirty[@]}" --die-before-save
        run "$partial" partial "$later" "${dirty[@]}" --dump="$out/partial"
        printf "  %-14s %s\n" "log left" "$(sql "$partial/cache/rpki.sqlite" "SELECT COUNT(*) FROM object_changes")"
    elif [ "$scenario" = killed ]; then
        run "$partial" killed "$later" "${dirty[@]}" --die-before-save
        run "$partial" stale "$later" --dirty=random:0 --dump="$out/stale"
        dump "$partial" "$out/stale"
        if diff "$out/first/buckets.txt" "$out/stale/buckets.txt" > "$out/stale.diff"; then
            echo "  stale: the buckets are the ones before the change"
        else
            different+=("$scenario:stale")
            echo "  stale: DIFFERENT from before the change, see $out/stale.diff"
        fi
        run "$partial" whole "$later" --dump="$out/partial"
    else
        run "$partial" partial "$later" "${dirty[@]}" --dump="$out/partial"
    fi
    dump "$partial" "$out/partial"
    rm -rf "$partial"

    compare partial-vs-full "$out/full" "$out/partial"
done

if [ ${#different[@]} -eq 0 ]; then
    echo "No differences"
else
    echo "Differences in: ${different[*]}"
    exit 2
fi
