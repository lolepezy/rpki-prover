# GHC 9.14 upgrade: allocation regression investigation

Context for continuing on a Linux machine (started on macOS, 2026-12-09, branch `upgrade`).
Written for Claude Code and the maintainer; read it whole before doing anything.

## Goal

Not "upgrade to 9.14 at any cost". The goal is to understand **why code built by
GHC 9.14 allocates ~2x and uses ~35% more CPU** than the same code built by
GHC 9.10, i.e. which optimisations stop firing, and where.

## TL;DR of what is known

| compiler (same source, `validate-tas-bench`) | wall median | CPU/run | alloc/run | GC CPU |
|---|---|---|---|---|
| 9.10.3, master freeze (old libs)            | 1.56-1.65 s | 8.4-8.55 s | 10.2-10.3 GB | 0.97 s |
| 9.10.3, **same lib versions as 9.14 plan**  | 1.53 s | 8.35 s | 10.3 GB | - |
| 9.12.4, same libs                           | 1.71 s | 8.78 s | 10.5 GB | 0.99 s |
| 9.14.1, same libs                           | 1.98-2.11 s | 10.9-11.6 s | **20.6 GB** | 1.14 s |

- Measured on an Apple M2 Pro (macOS, SentinelOne active), `-N8`, steady-state
  runs only (runs 3..8 of each process, 3-4 processes per variant, variants interleaved).
- Validation output is **identical** across all compilers (`--dump` diff).
- **Libraries are ruled out**: 9.10.3 built with exactly the 9.14 plan's
  non-boot library versions behaves like plain 9.10.3. The only remaining
  differences are the compiler and its boot packages
  (base 4.20→4.22, text 2.1.3→2.1.5, time 1.12.2→1.14, deepseq 1.5.0→1.5.1,
  ghc-internal, ghc-prim, ghc-bignum 1.3→1.4, template-haskell; bytestring and
  containers versions are the same).
- **GC is not the story**: the extra ~10 GB/run is mutator allocation; GC CPU
  rises only ~0.15 s while total CPU rises ~3 s.
- The slowdown is spread over all TAs (~25-35% each), so it is likely in shared
  hot code (object deserialisation / ASN.1 / crypto / validation core), not in
  one TA-specific path.
- **9.12.4 is fine**, so the regression appeared between 9.12 and 9.14.
- Not yet checked: 9.14.2 (released 2026-11-30); was being installed when work moved.

## Branch state (`upgrade`)

Uncommitted changes made for 9.14 (commit them together with this file):

1. `cabal.project`:
   - `with-compiler: ghc-9.14.1` (try 9.14.2 too; use `-w ghc-X.Y.Z` to override).
   - `allow-newer: True` was replaced. **`allow-newer: True` is a no-op** (cabal
     parses it as a package named `True`). `allow-newer: all` is harmful: it
     lets `http2-5.4.14` pick `network-control-0.2` / `http-semantics-0.5`,
     which do not compile with it. Now scoped: `strict-tuple:base, cborg:base,
     lzma:base, file-embed-lzma:base, file-embed-lzma:template-haskell,
     serialise:base`. (9.12.4 and 9.10.3 need none of them; they are harmless there.)
   - Swagger pins removed (`swagger2 == 2.8.9`, `servant-swagger == 1.2.1`,
     `insert-ordered-containers == 0.2.6`); keeping them on 9.14 needed six
     more bound overrides.
   - Added `crypton >= 1.1 && < 2`: without it the solver silently goes to
     `tls-1.9` / `crypton-1.0.6` (memory-based `ByteArrayAccess`, breaks
     `RPKI/Orphans/Store.hs`). Added `crypton-x509 >= 1.9 && < 1.10`: 1.10+
     adds ML-DSA constructors to `PubKey` (needs new `Store` instances).
2. `cabal.project.freeze` renamed to `cabal.project.freeze.9.10` (it pins
   9.10 boot packages). No new freeze yet.
3. `src/RPKI/Http/Api.hs`: import `Data.HashMap.Strict.InsOrd.Compat` (swagger2 2.9).
4. `test/src/RPKI/Orphans.hs`: `Arbitrary (NonEmpty a)` orphan under
   `#if !MIN_VERSION_QuickCheck(2,17,0)` (QuickCheck 2.17 ships it).

With 9.14.1: everything builds, all 411 tests pass.

### Reproducible library versions

The macOS numbers used Hackage index-state `2026-12-09T14:55:25Z`. Pass
`--index-state=2026-12-09T14:55:25Z` (or put `index-state:` into a
`cabal.project.local`) so the Linux plans match. After solving, check that
plans for two compilers differ only in boot packages:

```python
# python3 plan-diff.py dist-910 dist-914
import json, sys
def plan(d): return {u['pkg-name']: u['pkg-version'] for u in json.load(open(d + '/cache/plan.json'))['install-plan']}
a, b = plan(sys.argv[1]), plan(sys.argv[2])
for k in sorted(set(a) & set(b)):
    if a[k] != b[k]: print(f"{k:28} {a[k]:14} {b[k]}")
```

## Building the variants

Same source, same `cabal.project`, one builddir per compiler:

```sh
IS=--index-state=2026-12-09T14:55:25Z
cabal build validate-tas-bench pipeline-stage-bench --enable-benchmarks $IS -w ghc-9.10.3 --builddir dist-910
cabal build validate-tas-bench pipeline-stage-bench --enable-benchmarks $IS -w ghc-9.14.2 --builddir dist-914
# 9.12.4 / 9.14.1 likewise if needed
cabal list-bin validate-tas-bench --enable-benchmarks -w ghc-9.14.2 --builddir dist-914
```

`common shared` uses `-O2 -funbox-strict-fields -Wall`; the benches add
`-threaded -rtsopts`. Nothing exotic.

System packages (Debian/Ubuntu): `rsync libz-dev libexpat1-dev liblzma-dev libgmp-dev`
(see DEVELOPER.md), plus `linux-perf` for profiling.

## The benchmark

`perf/ValidateTAsBench.hs` runs `validateMultipleTAs` over an existing cache
(no fetching), N times in one process. Runs 1-2 are warm-up (run 1 also writes),
compare runs 3+. Output per run:
`[run N] wall=… cpu=… … allocated_this_run=…MB max_live=… max_mem_in_use=…`.

### Data

Use **the same cache as on macOS** so numbers are comparable: the stopped
`fix-ta-validity-period` instance's cache (DB version 69, last validation
2026-11-21 22:23Z), copied to `~/tmp/rpki/upgrade/pristine/rpki.sqlite*` on the Mac
(3.0 GB) and the 5 RIR TALs in `~/tmp/rpki/upgrade/tals/`. Copy both to the Linux
machine. Always validate with `--now=1795300200` (2026-11-21 22:30Z), or
manifests expire and results drift.

For `pipeline-stage-bench`: `~/tmp/arin-snapshot.xml` and `~/tmp/ripe-snapshot.xml`
on the Mac (RRDP snapshots).

### Runner (bash version of the macOS script)

```bash
#!/bin/bash
# run-bench.sh <binary> <repeats> [extra flags...]; resets the cache from pristine/ every time
set -e
R=~/tmp/rpki/upgrade
BIN=$1; shift; REPEATS=$1; shift
rm -f $R/cache/rpki.sqlite $R/cache/rpki.sqlite-*
cp --reflink=auto $R/pristine/rpki.sqlite* $R/cache/
/usr/bin/time -v $R/bin/$BIN $R $REPEATS --now=1795300200 "$@" \
    +RTS -N8 -A24m -AL128m -M3g -T -RTS 2>&1 \
  | grep -v -E "Falling back|Fallback|AIA of the child"
```

Interleave variants and summarise steady-state runs:

```bash
for i in 1 2 3; do for v in ghc910 ghc914; do ./run-bench.sh bench-$v 8 > runs/$v-$i.txt 2>&1; done; done
for v in ghc910 ghc914; do
  cat runs/$v-*.txt | awk -v v=$v '
    /^\[run/ { r = $2; sub("]", "", r); if (r >= 3) { split($3, w, "="); split($4, c, "="); W += w[2]; C += c[2]; n++; take = 1 } else take = 0 }
    /allocated_this_run/ && take { match($0, /allocated_this_run=[0-9]+/); A += substr($0, RSTART + 19, RLENGTH - 19) }
    END { printf "%s n=%d wall=%.3fs cpu=%.2fs alloc=%.0fMB\n", v, n, W/n, C/n, A/n }'
done
```

Correctness check between builds: `./run-bench.sh bench-X 1 --dump=$PWD/dump-X`, then `diff -r`.

## Rules for this work

- **Cap memory** of every long run (`+RTS -M3g` or similar) and check max RSS
  on a small run first; an uncapped run once took a laptop down.
- Don't run the real `rpki-prover` with `--once` (shutdown hangs); use daemon mode and kill it.
- Manual runs live in `~/tmp/rpki/<branch>`; don't reuse another instance's root or live cache.
- Compare **allocation** first: it is deterministic and noise-free. Wall/CPU second.

## Plan: where do the extra 10 GB come from?

Steps roughly in order of cost; stop when the culprit is clear.

1. **Re-check on Linux with 9.10.3 vs 9.14.2.** If 9.14.2 is fine, find the fix
   in the 9.14.2 changelog and stop there. Also run `-N1` once: is the 2x the same
   single-threaded?
2. **Narrow the stage.** `pipeline-stage-bench <snapshot.xml> [limit]` prints
   allocation per stage (base64, SHA-256, ASN.1 parse + prevalidate + serialise
   via `store`, LZ4) single-threaded with no DB. If one stage doubles, the problem
   is there (shared with validation: ASN.1 decoding, `store` serialisation, crypton).
   If nothing doubles, the regression is in the validation path (reading/
   deserialising from SQLite, `TopDown`, signature checks, `Reporting`/metrics).
3. **perf (Linux only, cheap).** `perf record -F 999 -g -- <bench> … +RTS -N1`
   for both builds, then `perf report --no-children --sort sym` and compare the top
   symbols (GHC symbols are z-encoded, e.g. `rpkizmprover…_RPKIziValidation…_info`).
   New entries such as `stg_ap_*`, `stg_PAP`, dictionary methods (`$fOrd…`,
   `$fStore…`, `$w$c…` missing) or `newByteArray#`-heavy callers point at lost
   specialisation, unboxing or worker/wrapper.
4. **Ticky-ticky for allocation by function.** Local package first (no deps rebuild):
   ```sh
   cabal build validate-tas-bench --enable-benchmarks -w ghc-9.14.2 --builddir dist-914-ticky --ghc-options='-ticky -ticky-allocd'
   <bench> ~/tmp/rpki/upgrade 3 --now=1795300200 +RTS -N1 -rticky-914.txt -RTS
   ```
   Same for 9.10.3, then diff the per-closure `Alloc` column (sort by allocation,
   match closures by name). If the totals differ but rpki-prover's own closures don't,
   the extra allocation is in dependencies: add a `cabal.project.local` with
   ```
   package *
     ghc-options: -ticky
   ```
   in a separate builddir (rebuilds the whole tree; separate store hashes).
5. **Core diff of the hot modules found in 3/4.** Build just those modules with
   `-ddump-simpl -dsuppress-all -dsuppress-uniques -ddump-to-file
   -ddump-simpl-stats -Wall-missed-specialisations` under both compilers
   (`{-# OPTIONS_GHC … #-}` in the module, or `--ghc-options` for the package) and
   diff. Look for: missing `$s` specialisations, dictionaries passed at runtime,
   lost worker/wrappers (boxed `Int`/`Word8` in loops), join points turned into
   closures, `INLINE`/`INLINABLE` unfoldings no longer exposed across packages
   (`-fexpose-overloaded-unfoldings`/`-fspecialise-aggressively` behaviour), changed
   rule firing (`-ddump-rule-firings`). Then check whether 9.14 flags restore it
   (e.g. `-fspecialise-aggressively -fexpose-all-unfoldings` on the package) to
   confirm the mechanism.
6. **Boot-library isolation** (if nothing in the rpki-prover code changed): on 9.14,
   try `--constraint='text == 2.1.3'` (text is reinstallable) and, with
   `--allow-newer=time:base`, `--constraint='time == 1.12.2'`. If alloc drops, it's
   the library, not the optimiser.
7. Check the GHC issue tracker / 9.14 release notes for known allocation or
   specialisation regressions once the mechanism is known; produce a minimal
   reproducer if it is a GHC bug.

## Paths on the Mac (for reference)

- Bench root: `~/tmp/rpki/upgrade` (`pristine/`, `tals/`, `bin/bench-ghc910`,
  `bench-ghc910-newlibs`, `bench-ghc912`, `bench-ghc914`, `runs/`, `dump-*`).
- 9.10.3 baseline was built from a worktree of HEAD; on Linux just use
  `-w ghc-9.10.3 --builddir dist-910` on this branch (same source and project).
