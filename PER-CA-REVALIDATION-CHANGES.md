# Per-CA revalidation — change reports

One section per phase of [PER-CA-REVALIDATION.md](PER-CA-REVALIDATION.md), in the
structure of its §8.2.

## Phase 1 — Buckets from full validation

Branch `per-ca-validation`, on master `a8ffe373`, not committed yet. Validation now
produces one bucket per CA and saves the buckets with their history. Nothing reads
them yet; Phase 2 does. Phase 0 (the Linux B0) is in the plan's §7.5.

### 1. Size

| File | Added | Removed | Group |
|---|---|---|---|
| `src/RPKI/Validation/TopDown/Bucket.hs` (new) | 208 | – | production |
| `src/RPKI/Validation/TopDown.hs` | 102 | 80 | production |
| `src/RPKI/Validation/TopDown/Context.hs` | 92 | 25 | production |
| `src/RPKI/Store/Database.hs` | 156 | 1 | production |
| `src/RPKI/Store/SQLite.hs` | 46 | 0 | production |
| `src/RPKI/Workflow.hs` | 24 | 3 | production |
| `src/RPKI/AppState.hs` | 12 | 0 | production |
| `rpki-prover.cabal` | 1 | 0 | production |
| `test/src/RPKI/Validation/TopDownSpec.hs` | 210 | 9 | tests |
| `test/src/RPKI/Store/DatabaseSpec.hs` | 125 | 1 | tests |
| `perf/ValidateTAsBench.hs` | 104 | 38 | bench |
| `perf/topdown-diff.sh` | 22 | 2 | bench |

Against the budget of §8.1:
- **Production:** 641 added and 109 removed, against ~650.
- **Tests:** 335, against ~300.
- **Bench and scripts:** 126, against ~80, more than half over. The bench's timing
  became a helper that `--save` shares. `--tas` was needed for the per-TA B0, and the
  R6 check of publication points runs in every round. `topdown-diff.sh` gained a way
  to run two builds of different database versions over one cache.

New things:
- **Module `RPKI.Validation.TopDown.Bucket`:**
  - types `BucketKey`, `CaEntry`, `BucketPPs`, `CaBucket` and `BucketBuilder`;
  - `PayloadBuilder`, moved from `Context`;
  - `newBucketBuilder`, `mergeBuilderInto`, `builtPayloads`, `builtPPs`,
    `mergedPayloads` and `bucketContentHash`;
  - `becomingValid`, moved from `TopDown`, which still exports it.
- **`Context`:**
  - `withCaBucket`, `claimBucket` and `rememberManifest`;
  - `TopDownContext.bucket` replaces `payloadBuilder` and `earliestNotValidAfter`;
  - `TopDownContext.buckets`, the TA's finished buckets.
- **`TopDown`:** `TopDownResult.buckets`, and `validateCa` returns `Set VIssue`.
- **`Database`:**
  - types `BucketBase`, `BucketWrites` and `SavedBuckets`;
  - functions `getCurrentBucketHashes`, `prepareBucketWrites`, `saveBuckets`,
    `getBucketHashesAt`, `getBucketChangesSince` and `deleteClosedBuckets`;
  - `currentDatabaseVersion` is 70.
- **`AppState`:** `newWorldVersionAfter` and `nextWorldVersion`.
- **Tables:**
  - `ca_buckets`, with the five indexes of §3.5;
  - `ca_claimants`, unused until Phase 3;
  - `ta_sync`.
- **Log lines,** in the validation worker:
  - debug: `Buckets: N written, M replaced or deleted, hashed in X ms.`;
  - error: `The buckets of [TAs] were written by another run since this one started, they are left as they are.`
- **Bench:**
  - flags `--tas=` and `--save`;
  - a `buckets=` line, and the check `publication points of the buckets are the TAs'` in every round;
  - `buckets.txt` in `--dump`.
- **`topdown-diff.sh`:** `BASE_DB_VERSION` and `NEW_DB_VERSION`. It leaves `buckets.txt`
  out of the comparison.
- No new options or metrics.

### 2. Reading order

1. The data: [Bucket.hs:65](src/RPKI/Validation/TopDown/Bucket.hs#L65) `CaBucket`, with
   `CaEntry` above it and `BucketBuilder` below.
2. R1–R3 in one place: [Context.hs:263](src/RPKI/Validation/TopDown/Context.hs#L263)
   `withCaBucket`.
3. Where it's used:
   - [TopDown.hs:316](src/RPKI/Validation/TopDown.hs#L316) `validateCa`;
   - [TopDown.hs:486](src/RPKI/Validation/TopDown.hs#L486) `validateChildrenOf`, the claim
     (R2).
4. R3 at the entry of a CA child: [TopDown.hs:1321](src/RPKI/Validation/TopDown.hs#L1321)
   `entryWith` and its use at line 1367.
5. Stable issue paths, decision 7:
   [TopDown.hs:1455](src/RPKI/Validation/TopDown.hs#L1455) in `collectPayloads`.
6. R5 and R6: [TopDown.hs:227](src/RPKI/Validation/TopDown.hs#L227) `validateTA`.
7. Storage and C3: [Database.hs:1121](src/RPKI/Store/Database.hs#L1121) to line 1256, and
   the tables at [SQLite.hs:634](src/RPKI/Store/SQLite.hs#L634).
8. Saving:
   - [Workflow.hs:600](src/RPKI/Workflow.hs#L600) `runValidation`: the base read before
     validating, the hashes checked before the transaction, the save inside it;
   - [Workflow.hs:166](src/RPKI/Workflow.hs#L166): monotonic versions.

### 3. Existing functions that behave differently

| Function | Before | After | Rule |
|---|---|---|---|
| `validateCa` | Validated in the caller's state | In a `runValidator` of its own with a fresh bucket builder. A CA that claims a key keeps its state in its bucket, returns the issues at its entry scope, and throws errors without their state. One that doesn't claim hands everything to the caller, as before. | R1–R3 |
| `validateChildrenOf` (in `validateCaNoFetch`) | Marks the AKI visited | Also records the claim (SKI and certificate key) | R2 |
| `validCaChild` (in `validateChildObject`) | `entryFor` saw the child's issues in its own state | Gets the child's entry-scope issues as an argument | R3 |
| `collectPayloads` | Children under `ObjectFocus` of the manifest key | Children in the scope of the CA; the manifest's focus is only around the manifest and CRL checks | decision 7 |
| `validateTA` | Payloads from the TA's builder, validations from its state | Payloads are `mergedPayloads` of the buckets. Validations are the TA's own state plus the buckets' states. The earliest change includes the buckets' ones. | R5, R6 |
| `validateCaNoLimitChecks` | Publication points and pending count TA-wide | Also into the bucket | §3.1 |
| `markAsUsed` | Counts the TA's tree size | Also the bucket's object count | §3.1 |
| `markAsUsedByHash` | Returned nothing | Returns the key, for the claim | R2 |
| `rememberNotValidAfter` | TA-wide earliest change | The bucket's | §3.1 |
| `manifestFullValidation`, `onlyCollectPayloads` | – | Remember the manifest and the CRL in the bucket | §3.1 |
| `runValidation` | Saves the version | Reads the bucket base first, checks the hashes before the transaction, saves the buckets in it, and logs | §3.5, C3 |
| `deleteOldestVersionsIfNeeded`, `deleteStaleContent` | Delete versions | Also delete bucket rows that no remaining version needs | §3.5 |
| `triggeredValidationLoop` | `newWorldVersion` | `newWorldVersionAfter` the latest stored version | C3 |

Mechanical changes:
- `PayloadBuilder` and `becomingValid` moved to `Bucket`.
- `getChildPayloads` and `validateFromTACert` discard the issues `validateCa` returns.
- The tests read the bucket's `nextChange` instead of `earliestNotValidAfter`.

### 4. Invariants

| Invariant | Enforced in | Pinned by |
|---|---|---|
| R1: what a CA finds is in its bucket, except what a CA under it claims | `withCaBucket` | TopDownSpec "Keeps what is found under a CA in its own bucket" |
| R2: no claim, no bucket; everything goes to the caller | `withCaBucket`, `claimBucket` | TopDownSpec "Folds a CA that loses the claim…", and the pending CA in the first test |
| R3: entry-scope issues go back to the caller and are stored only in the child's bucket | `withCaBucket`, `entryWith` | TopDownSpec "Gives back what a CA reports in the scope it was entered with". On real data: `topdown-diff` shows identical troubled and clean shortcut entries. |
| R5, R6: a TA is its own state plus its buckets | `validateTA` | `topdown-diff`, all scenarios; the bench's R6 check of publication points |
| An unchanged bucket writes no row | `prepareBucketWrites` | DatabaseSpec "…write only what changed"; bench round 3 writes 0 |
| C3: compare-and-set per TA | `saveBuckets` | DatabaseSpec "…written by another run since" and "…a version that isn't newer" |
| C3: versions only increase | `nextWorldVersion` | DatabaseSpec "Should make versions newer than the latest one" |
| Pruning keeps what the remaining versions need | `deleteClosedBuckets` | DatabaseSpec, its pruning part |
| Decision 7: entry scopes don't contain manifest keys | `collectPayloads` | TopDownSpec "The child is entered in the scope of the root, not of its manifest"; the churn measurement in §6 |

### 5. Differences from master

**Intended: issue paths** (decision 7, plan §5).
- An issue about an object under a manifest shortcut no longer has the manifest's
  object key in its path.
- This is visible in `/api/validations` and the UI.
- The test is the assertion of decision 7 above.

**`topdown-diff.sh`,** with master as the base, over the copy of the master cache of
1 Dec 14:11:
- **Before decision 7:** no differences in any of the seven scenarios (live, cold,
  later, full, cold-strict, lost-mfts, earlier).
- **With it:** `full` and the first round of `cold`, which use no shortcuts, show no
  differences.
- In the other rounds only `issues.txt` differs:
  - the number of issues is the same;
  - every issue matches one in master whose path has some `ObjectFocus` elements
    removed;
  - payloads, metrics, used objects, repositories, snapshot candidates and shortcuts
    are identical.
- That check is `issue_paths.py`, in this session's scratchpad. It should move to
  `perf/` if it's needed again.

| Scenario | Issues per round | Matched with dropped foci |
|---|---|---|
| live | 287 | all |
| cold | 263 | round 1 identical, round 2 all |
| later | 6,739 | all |
| cold-strict | 279 | all |
| lost-mfts | 337 | all |
| earlier | 7,949 | all |

### 6. Numbers

**Real churn,** the reason for decision 7:
- **Setup:**
  - buckets of a settled run over the 14:11 copy;
  - one run over a copy taken 43 minutes later, seeded with those buckets.
- **Before decision 7:**
  - 42,092 rows were written;
  - 41,447 of the replaced buckets differed only in `entry`;
  - all of RIPE and APNIC was rewritten. Their hubs get new manifests 1.6 and 6.4 times
    an hour, plus the manifests of the TAs and intermediates above them.
- **With it:** 632 rows written.
  - 526 of them have a new manifest of their own CA, which is the inherent cost.
  - 20 have a new entry, from reissued certificates.

**Storage:**
- A full set of current buckets is 41 MB of blobs: entries 13 MB, publication points
  10.8 MB, payloads 9.9 MB, state 7.4 MB.
- The first save writes 56,575 rows in 1.6–2.0 s.
- An unchanged round writes nothing, and saving takes 90–100 ms.

**CPU,** with master and Phase 1 run interleaved:
- **Setup:** fresh copies of the cache, `--now` fixed, `+RTS -N8`. Medians of rounds 2
  and 3 of three repetitions; round 1 includes the first save.
- **"Validation"** is `validateMultipleTAs`. Its columns come from the run before
  decision 7, which doesn't change the work done.
- **"Worker"** is `--save`, i.e. `runValidation`: everything a worker does except
  starting the process.

| TA set | Validation, master | Validation, Phase 1 | Worker, master | Worker, Phase 1 | Worker change |
|---|---|---|---|---|---|
| all | 12.7 s CPU, 2.45 s wall | 15.6 s, 2.88 s | 13.3 s, 2.86 s | 16.1 s, 3.50 s | +21% |
| RIPE | 4.4 s | 5.7 s | 4.7 s | 5.9 s | +26% |
| ARIN | 4.4 s | 5.0 s | 4.6 s | 5.4 s | +18% |
| APNIC | 3.2 s | 4.1 s | 3.6 s | 4.2 s | +18% |
| AFRINIC | 1.1 s | 1.0 s | 1.05 s | 1.17 s | +12% |

- **This misses the proposed target** for Phases 1 and 2 (at most 5% above B0).
- **Allocation** is up 22% (all TAs, 10.3 → 12.6 GB per round), and the RTS peak is up
  about 200 MB (608 → 823 MB).

Where it goes, all TAs, from builds with parts switched off. This is a separate
interleaved run, after decision 7, so master's figure differs from the table above:

| Build | Validation CPU | Over master |
|---|---|---|
| master | 13.19 s | – |
| Phase 1 | 15.21 s | +2.02 s |
| … without the content hash | 13.85 s | +0.67 s |
| … and without verified resources in the entry | 13.56 s | +0.38 s |

- **The content hash costs about 1.35 s CPU and 1.5 GB of allocation per all-TA
  round.**
  - About 0.3 s of it is forcing the verified resources of every CA. Validation
    leaves them as unevaluated intersections when no leaf needs them.
  - Most of the rest is `Store` serialising 72 MB to hash it, 14 times that in
    allocation: ROAs 21.8 MB, entries 19.9 MB, publication points 15.9 MB, state
    14.8 MB. SHA-256 adds about 0.2 s; `cryptohash-sha256` doesn't use the CPU's
    SHA extensions.
- **The rest of the bucket machinery costs 3%:** builders, a `runValidator` per CA, and
  aggregation (about 120 ms).
- **Phase 2 takes work out of the same path:**
  - the per-TA payload blobs, which the worker still serialises in Phase 1;
  - the unique VRP counts;
  - the main process's re-read of every TA after each run (340–440 ms in B0).
- **Phase 4 makes most runs partial,** and those hash only the buckets they rerun.

### 7. Where bugs would hide

- **The claimed/unclaimed split.** Everything rests on the claim being recorded exactly
  when a CA goes on to `validateManifests`.
  - A CA whose certificate isn't in the cache can't record a claim. In production
    that can't happen; such a CA would stay in its parent's bucket.
- **R3.** Only hosted CA children validated in full have issues at their entry scope.
  - If scoping ever changes, e.g. `subScope`, the troubled/clean decisions could drift.
  - `topdown-diff` catches it: the shortcut tables encode those decisions.
- **Concurrency.**
  - A CA's leaves are accepted from several threads into its builder
    (`atomicModifyIORef'`, STM); child CAs get builders of their own.
  - A builder is read only after the CA's body has returned, and `forInPool` has
    waited for all its tasks by then.
- **Hash determinism.**
  - `Store` encodes maps and sets in order, and every list in a builder becomes a set
    or a map before hashing. Hashes are computed on the validating thread.
  - If something order-dependent got in, unchanged rounds would write rows. Round 3
    writing 0 is the check.
- **C3.** A refused TA is only logged in Phase 1; marking it unsynced is Phase 4.
- **Timeouts.**
  - A timed-out TA has `buckets = Nothing` and writes nothing, so its stored buckets
    stay. That pre-empts nothing: decision 2 is open, and Phase 1 doesn't read buckets.
  - The same goes for a TA whose validation failed (`Left`): its buckets are saved as
    produced, while master serves no payloads for it. Phase 2 has to decide this
    (decision 2) before serving payloads from buckets.
- **Not tested:**
  - `runValidation` in a live instance (only through the bench's `--save`);
  - the one-line pruning call in `deleteOldestVersionsIfNeeded`;
  - a TA timeout with buckets.

### 8. Leftovers

- `ca_claimants` is created but unused until Phase 3.
- **Two copies of publication points and pending counts.** The TA-wide ones are for the
  repository limit and the timeout path; the bucket's are what's stored. This lasts
  until Phase 4 derives `TaValidationResult` from the buckets.
- **Payloads are serialised twice:** `validation_outcomes` keeps its payload columns
  until Phase 2.
- `getBucketHashesAt` and `getBucketChangesSince` return hashes only; Phase 2 adds the
  payloads.
- **The entry stores verified resources, and they cost about 0.3 s per all-TA round to
  force.** Phase 3 could instead recompute them on resume from the chain of
  certificates.
- **Options for the hash, for the maintainer:**
  - hash ROAs by object key instead of by VRPs: the payload of a ROA is a function of
    its object, and a new object always comes with a new manifest;
  - leave verified resources out of the entry;
  - a faster hash function.
  - Together, perhaps 0.6 s of the 2.8 s.

## Phase 2 — Payloads are read from buckets

Branch `per-ca-validation`, on top of Phase 1, not committed yet. The worker no longer
stores payloads per TA, and the main process serves what the buckets have.
- **The main process** keeps a `BucketIndex`. After every run it applies what changed
  since the version the index has.
- **The HTTP API** reads payloads from the buckets of a version.

Decision 2 was taken for this phase: a TA that times out keeps its buckets, and one
whose validation fails loses them.

### 1. Size

Both phases are uncommitted, so these are net changes against the Phase 1 numbers
above:

| File | Added | Removed | Group |
|---|---|---|---|
| `src/RPKI/BucketIndex.hs` (new) | 90 | – | production |
| `src/RPKI/Workflow.hs` | 136 | 90 | production |
| `src/RPKI/Store/Database.hs` | 74 | 37 | production |
| `src/RPKI/AppState.hs` | 10 | 2 | production |
| `src/RPKI/Store/SQLite.hs` | 6 | 5 | production |
| `src/RPKI/Validation/TopDown.hs`, `Bucket.hs` | 7 | 1 | production |
| `src/RPKI/Worker.hs`, `app/Main.hs`, `rpki-prover.cabal` | 4 | 4 | production |
| `test/src/RPKI/Store/DatabaseSpec.hs` | 120 | 19 | tests |
| `perf/ValidateTAsBench.hs` | 37 | 2 | bench |

Against the budget of §8.1:
- **Production:** about 330 added and 140 removed, against ~550 and ~200.
- **Tests:** 120, against ~250.

New things:
- **Module `RPKI.BucketIndex`:**
  - types `RtrBucket` and `BucketIndex`;
  - functions `emptyBucketIndex`, `toRtrBucket`, `applyBucketChanges`,
    `loadBucketIndex` and `assembleTa`.
  - A bucket's VRPs are packed, and are slices of its TA's concatenated vectors, so
    the main process keeps one copy. The index also keeps each TA's unique VRP
    count, recounted only when the TA changes.
- **`AppState.bucketIndex`,** an `MVar`.
- **`Workflow`:**
  - `catchUpBucketIndex`, exported for the tests;
  - `rtrPayloadsOf` and `uniqueVrpCountsState`.
- **`Database`:**
  - `BucketChanges`;
  - `getBucketChangesSince` now gives payloads, and everything when there's no
    version. It replaces Phase 1's hash-only version.
  - `bucketPayloadsAt`, internal.
- **Schema:**
  - `validation_outcomes` loses `roas`, `spls`, `aspa`, `bgps` and `gbrs`;
  - `ca_buckets` stores payloads by type (`roas`, `aspas`, `spls`, `bgps`, `gbrs`)
    instead of one `payloads` blob, so that `/api/aspa` and the like read only the
    rows that have some;
  - `currentDatabaseVersion` is 71.
- **Worker input:** `ValidationParams` loses `allTaNames`. It was only needed for the
  unique VRP counts.
- **Log lines, main process:**
  - debug `Brought the bucket index up to version V, changed TAs: [...], took X ms.`;
  - info `The validator saved version V before it failed, it is served.`;
  - info `The bucket index of version V is older than the oldest version kept, reading all buckets.`;
  - `Last cached version …` now also says how many buckets it read.
- **`Re-read payloads, took X ms.`** keeps its name, so that B0 and B2 compare. It
  now covers building the RTR payloads, the unique VRP counts, saving them and
  completing the version.
- **Bench:**
  - `payloads read back from the buckets are the TAs'`, in every round;
  - `VRPs of the version read in X ms`.

### 2. Reading order

1. [BucketIndex.hs:34](src/RPKI/BucketIndex.hs#L34) `BucketIndex`, and
   `applyBucketChanges` below it.
2. [Database.hs:1240](src/RPKI/Store/Database.hs#L1240) `BucketChanges` and
   `getBucketChangesSince`: C2's read, and when it gives up (pruned).
3. [Workflow.hs:801](src/RPKI/Workflow.hs#L801) `catchUpBucketIndex`, then
   `rtrPayloadsOf` and `uniqueVrpCountsState`.
4. [Workflow.hs:362](src/RPKI/Workflow.hs#L362): what the main process does after a
   run. That's `reportError`, the failure path that serves a version the worker saved,
   and `publish`.
5. [Workflow.hs:752](src/RPKI/Workflow.hs#L752) `loadStoredAppState`, under the lock of
   the index.
6. [Database.hs:1057](src/RPKI/Store/Database.hs#L1057): the payload readers of a
   version and `bucketPayloadsAt`.
7. [Workflow.hs:589](src/RPKI/Workflow.hs#L589) `runValidation`: what the worker saves
   now.

### 3. Existing functions that behave differently

| Function | Before | After | Rule |
|---|---|---|---|
| `runValidation` (worker) | Saved per-TA payloads and validations, and the unique VRP counts | Saves per-TA validations only; payloads are in buckets | §3.5, §3.6 |
| `validateTA` | A failed TA had no payloads and its buckets as produced | A failed TA has no buckets | decision 2 |
| `saveValidationVersion` | `PerTA (Payloads, ValidationState)` | `PerTA ValidationState` | §3.5 |
| `getVrps`, `getVrpsForTA`, `getRoas`, `getAspas`, `getSpls`, `getBgps`, `getGbrs` | Latest `validation_outcomes` row per TA at or before the version | Buckets valid at the version, active TAs. A TA without ROAs is absent from `getRoas`, rather than present and empty. | §3.5 |
| After a successful run (main) | `getRtrPayloads` re-read every TA | Catches the index up and rebuilds the changed TAs. Counts unique VRPs, then saves them with SLURM and the limit problems. | §3.6, C2 |
| After a failed run (main) | Wrote the version with `saveValidationVersion`, deleting what the worker may have saved | Adds the problems to the version's common row. Catches the index up, and serves what the worker saved before it died. | C2 |
| `loadStoredAppState` | `getRtrPayloads` of the last version | Loads the index under its lock; skips if the first run got there first | C2 |

Mechanical: `allTaNames` is gone from `ValidationParams` and `runValidation`.

### 4. Invariants

| Invariant | Enforced in | Pinned by |
|---|---|---|
| The index applied over skipped versions equals a fresh load | `applyBucketChanges`, `getBucketChangesSince` | DatabaseSpec "Should bring the bucket index up to date over versions it skipped" |
| An index older than the oldest kept version reads everything again | `getBucketChangesSince` returning Nothing, `catchUpBucketIndex` | DatabaseSpec "Should read all buckets again when the version of the index is pruned" |
| The version readers return what the buckets of the version have, active TAs only | `bucketPayloadsAt` | DatabaseSpec "Should read payload getters with fallback and active TA filtering", now on buckets |
| What the API and RTR serve is what validation found | readers, `toRtrBucket`, `assembleTa` | Bench: read-back `True` in every round. Live: identical output to master. |
| The start-up load and a catch-up don't interleave | the index's `MVar` | by construction; not tested |

### 5. Differences from master

- **`topdown-diff.sh`,** Phase 1 against Phase 2, all seven scenarios: no differences.
  Against master the only differences are still decision 7's issue paths.
- **Bench, three rounds:** everything read back from the buckets equals the TAs'
  validation results, in every round. That covers the readers behind the HTTP API
  and the index behind RTR.
- **Live:**
  - The Phase 2 instance ran from a copy of the master cache, next to the master
    instance.
  - At the same moment (16:18 UTC) they served identical sets: `vrps.csv`
    (1,056,559 lines), `vrps-unique.csv` (1,041,276), `/api/aspa` (4,424),
    `/api/bgpsec` (3), `/api/spls` (0) and `/api/gbrs` (1).
  - `rtrclient` (rtrlib 0.8.0) synced from its RTR server. At one stable version, its
    export equals `vrps-unique.csv` of that version: 1,041,278 VRPs.
  - `rtrclient` prints ASNs above 2³¹ as negative numbers, which looked like 17
    missing VRPs until unwrapped.
- **Intended differences:**
  - A timed-out TA keeps serving its previous payloads; master served none until its
    next run (decision 2).
  - A version the worker saved before failing is now served.
- **Restarts:** a restart loaded 56,580 buckets in 258–401 ms and served the last
  version straight away.

### 6. Numbers

**Live, B2 against B0.** Same machine, same flags, same 39 minutes (1 Dec 17:40–18:19
UTC). The Phase 2 instance runs from a copy of the master cache taken at 16:18.

| | master (B0) | Phase 2 |
|---|---|---|
| Main process CPU | 36.1 s/h | 23.5 s/h |
| Main process RSS | median 344 MB (292–430) | 373 MB, flat |
| Main process time to apply a version | median 390 ms, p90 437 (`Re-read payloads`) | median 273 ms, p90 380: catch-up 74 ms plus publish 185 ms |
| The worker's version transaction | 302–450 ms | 2–22 ms |
| Bytes written per version | median 2.45 MB, p90 5.18 MB | median 0.09 MB, p90 0.88 MB; a median of 59 bucket rows |

Single-TA validation workers, median CPU and wall time:

| TA | master | Phase 2 |
|---|---|---|
| AFRINIC | 1,138 ms, 779 ms | 895 ms, 492 ms |
| LACNIC | 2,490 ms, 1,132 ms | 2,367 ms, 875 ms |
| APNIC | 3,227 ms, 1,274 ms | 3,427 ms, 1,082 ms |
| ARIN | 4,294 ms, 1,680 ms | 4,576 ms, 1,478 ms |
| RIPE | 4,402 ms, 1,634 ms | 5,009 ms, 1,514 ms |

- Small TAs are cheaper: the version transaction no longer reads the other TAs' VRPs
  for the unique counts, nor writes payload blobs.
- Big TAs are 6–14% dearer: the content hash of Phase 1 costs more than the work
  Phase 2 removes.
- Every worker finishes sooner.
- The total validation CPU per hour (master 215 s/h at 49 runs/h, Phase 2 234 s/h at
  45 runs/h) depends on which TAs the fetches triggered, so it doesn't compare across
  instances; the per-TA medians above do.

**Offline, worker level** (`--save`, interleaved, as in Phase 1):

| TA set | master | Phase 2 | Phase 1 |
|---|---|---|---|
| all | 13.4 s CPU, 2.89 s wall | 15.6 s (+16.5%), 3.03 s | +21%, +22% wall |
| RIPE | 4.6 s | 5.7 s (+24%) | +26% |
| ARIN | 4.6 s | 5.1 s (+12%) | +18% |
| APNIC | 3.3 s | 4.0 s (+21%) | +18% |
| AFRINIC | 0.97 s | 1.13 s (+16%) | +12% |

The bench's single-TA `--save` runs keep master's unique counts, so they understate
what Phase 2 saves live.

**Memory of the index.**
- 35 MB live for 56,575 buckets, measured in the bench.
- About 15 MB of it is the TAs' VRP vectors, which RTR's payloads share.
- The first version kept separate vectors per bucket, at 59 MB. Live, that showed as
  +48% RSS, so it was replaced by offsets.
- With `--with-rtr` the main process also keeps RTR's sorted unique VRPs and diff
  history, as master does with it. The comparison above is without RTR on either
  side.

**Reading a version.**
- `getVrps` of a whole version takes about 0.6 s.
- A historical `/api/vrps.csv` (35 MB) takes 1.2 s, against 0.9 s on master.

### 7. Where bugs would hide

- **The catch-up query (C2).** Correctness rests on three things: current rows with
  `valid_from > A`, closed rows with `valid_to > A` that have no current row, and
  "A older than the oldest kept version means read everything again".
  - Both cases are tested.
  - The pruning bound in `getBucketChangesSince` uses `MIN(version)` of
    `validation_outcomes`. That's right only as long as pruning never deletes rows
    newer than the oldest kept version, which `deleteClosedBuckets` ensures.
- **Active TAs.** The readers and the index join `trust_anchors.active`. A TA removed
  from the configuration keeps its rows; the main process doesn't serve them, which
  is what master does.
- **The index's slices.** A bucket's VRPs are `(offset, count)` into its TA's vectors.
  They're valid only together with the `perTa` entry they were cut from; both are
  replaced in one `applyBucketChanges`. The catch-up test compares a catch-up over
  skipped versions with a fresh load.
- **A version saved by a worker that then failed.**
  - It's served now. Its common row gets the worker's problems, the SLURM problems and
    the counts.
  - Not tested end to end: killing a worker between its commit and its reply takes a
    tight race, and Phase 4's kill test covers it.
- **The start-up lock.** `loadStoredAppState` and the first catch-up both take the
  index's `MVar`. The load skips if the first run got there first. There's no test
  for the race.
- **Order of payloads.** `getRoas` groups rows per TA in an unspecified order and keeps
  the first ROA of a key. In valid data a ROA is in one bucket.
- **Performance traps.** `getRoas` once appended to lists, which is quadratic over
  RIPE's 23k buckets; a historical `vrps.csv` took 5.3 s. It's fixed, and the bench
  now times a forced `getVrps`.

### 8. Leftovers

- `getRtrPayloads` is unused now; it's kept because the plan lists it.
- The bucket publication points, pending counts and next changes aren't in the index
  yet. Phase 4 derives `TaValidationResult` from them.
- `/api/aspa`, `/api/bgpsec`, `/api/spls` and `/api/gbrs` scan `ca_buckets` and take
  50–100 ms, against 2–42 ms. The index could serve the latest version's ASPAs and
  BGPsec from memory if that matters.
- **The content hash still costs the worker about 16%** (§6). As agreed, it's left for
  after Phase 2.
- **`rtrclient` prints ASNs above 2³¹ as negative numbers.** Unwrap them when comparing
  its export with the API.

## Phase 3 — Partial validation in the worker

Branch `per-ca-validation`, commits `81f41385..f959fd6e` on top of Phase 2. A TA can be
validated as `SomeCas`: some of its CAs, resumed from their buckets, with what changed
under them. Nothing in the workflow asks for it yet; the bench and the tests do.

Decisions taken for this phase (2026-12-01): 1, the existing owner wins, in every run,
with `ca_claimants` and follow-up rounds; 3, the bucket keeps a digest of its CRL's
revoked serials; 6, a change log that the worker reads the dirty keys from, with new
manifests compared with the bucket. Phase 3 came before the hash cost of Phase 1.

### 1. Size

`git diff --numstat faab27b5..4f667ae2` (the later fix and the replay add ~40 lines):

| File | Added | Removed | Group |
|---|---|---|---|
| `src/RPKI/Validation/TopDown.hs` | 318 | 57 | production |
| `src/RPKI/Store/Database.hs` | 157 | 30 | production |
| `src/RPKI/Validation/TopDown/Context.hs` | 126 | 13 | production |
| `src/RPKI/Validation/TopDown/Partial.hs` (new) | 83 | – | production |
| `src/RPKI/Validation/TopDown/Bucket.hs` | 79 | 4 | production |
| `src/RPKI/Workflow.hs` | 74 | 7 | production |
| `src/RPKI/Store/Types.hs`, `SQLite.hs` | 42 | 4 | production |
| `Util.hs`, `Types.hs`, `Shortcuts.hs`, `Messages.hs`, `Reporting.hs`, `Main.hs`, cabal | 23 | 8 | production |
| `test/src/RPKI/Validation/TopDownSpec.hs` | 332 | 25 | tests |
| `test/src/RPKI/Store/DatabaseSpec.hs`, `RevalidationSpec.hs` | 88 | 15 | tests |
| `perf/partial-diff.sh` (new) | 266 | – | bench |
| `perf/ValidateTAsBench.hs` | 94 | 20 | bench |

Against the budget of §8.1:
- **Production:** about 900 added and 125 removed, against ~600, plus ~350 that §8.1
  gives Phase 4 for decision 6. The phase took on decision 6's worker side, its
  fetch side (the log is written by `insertPreparedObject`), decision 3, and follow-up
  rounds; without them the partial path itself is ~550.
- **Tests:** ~420, against ~450.
- **Bench and scripts:** ~360, against ~120. `partial-diff.sh` is a new script: one
  build, a partial run against a full one, which `topdown-diff.sh` (two builds)
  doesn't do.

New things:
- **Module `RPKI.Validation.TopDown.Partial`,** pure: `resolveDirty`,
  `withoutDirtyAncestors`, `storedChildren`, `goneBuckets`, `rootBucket`,
  `changedKeys`.
- **`Bucket`:** `TaBuckets` (`AllBuckets`, `SomeBuckets`), `RevalidationScope`,
  `StoredBucket`, `BucketDetails`, `Claimant`, `BucketManifest`; `CaEntry.viaShortcut`.
- **`Context`:** `PartialRun`; `TopDownContext` gets `storedBuckets`, `partial`,
  `parentSki` and `claimants`; `keepUnchangedChild`, `restartRun`, `newRound`.
- **`TopDown`:** `validatePartially`, `validateRounds`, `RunKind`, `RunOutcome`;
  `TopDownResult.claimants`.
- **`Database`:** `getCurrentBuckets` (replaces `getCurrentBucketHashes`),
  `issuersOfSki`, `getCaShortcutByKey`, `getChangeLogHead`, `getObjectChanges`;
  `BucketBase` gets `seenSeq`, `buckets` and `claimants`; `BucketWrites` gets
  `claimants` and `seenSeq`.
- **`Store.Types`:** `ObjectChange`, `ChangeDigest`; `PreparedObject.change`.
- **`Workflow`:** `ValidationRequest` (`ValidateWhole`, `ValidateChanged`,
  `ValidateSome`), `RunBase`, `readRunBase`. `runValidation` takes requests.
- **`Util.revokedSerialsDigest`.**
- **Schema:** table `object_changes(seq AUTOINCREMENT, aki, kind, digest)`;
  `ta_sync.seen_seq`; `ca_buckets.mft_digest` and `crl_digest`; `ca_claimants` is
  written now. `MftShortcutMeta` and `MftShortcut` get `contentDigest`, `CrlShortcut`
  `revokedDigest`. `currentDatabaseVersion` is 74.
- **Log lines:** info `Validated N CA(s) of TA 'X', M gone, took T ms` for a partial
  run.
- **Bench:** `--dirty=FILE|random:K|due|log`, `--die-before-save`; `gone=` in the
  bucket line; `dirty: …, read the buckets in X ms`.
- **Script:** `perf/partial-diff.sh` with scenarios noop, lost-mfts, later, removed,
  killed, log and log-killed; `DB_VERSION`, `WIPE_SHORTCUTS`, `BASE_ROUNDS`.

### 2. Reading order

1. [Bucket.hs:102](src/RPKI/Validation/TopDown/Bucket.hs#L102) `TaBuckets`,
   `RevalidationScope`, `Claimant` and `StoredBucket`: what a run reads and gives.
2. [Partial.hs:22](src/RPKI/Validation/TopDown/Partial.hs#L22): steps 2 and 6 of
   §3.4 and decision 6's `changedKeys`, all pure.
3. [Context.hs:93](src/RPKI/Validation/TopDown/Context.hs#L93) `PartialRun`, then
   `markAsUsed`, `keepUnchangedChild` (step 4), `restartRun` and `newRound`.
4. [TopDown.hs:429](src/RPKI/Validation/TopDown.hs#L429) `validatePartially`: steps
   2, 3 and 5.
5. [TopDown.hs:348](src/RPKI/Validation/TopDown.hs#L348) `validateRounds`: §3.3's
   follow-up rounds, and how the rounds add up to a `RunOutcome`.
6. [TopDown.hs:240](src/RPKI/Validation/TopDown.hs#L240) `validateTA`: R6 over the
   validated and the untouched buckets.
7. [TopDown.hs:752](src/RPKI/Validation/TopDown.hs#L752) `ownedByAnother` and the
   claimant in `validateChildrenOf`; the skip in `getChildPayloads` at
   [TopDown.hs:1804](src/RPKI/Validation/TopDown.hs#L1804).
8. [Database.hs:461](src/RPKI/Store/Database.hs#L461) `logChange` in
   `insertPreparedObject`, then `getCurrentBuckets`, `prepareBucketWrites` and
   `saveBuckets` (claimants, `seen_seq`, pruning the log).
9. [Workflow.hs:615](src/RPKI/Workflow.hs#L615) `ValidationRequest` and
   `readRunBase`: one read transaction for the log head, the buckets and the changes.

### 3. Existing functions that behave differently

| Function | Before | After | Rule |
|---|---|---|---|
| `validateChildrenOf` | The first certificate with a SKI claims it | A key with a bucket stays with the certificate that claimed it; another one is a claimant | decision 1, §3.3 |
| `validateTA` | One pass; publication points and pending CAs from the run's TVars | Rounds; they come from the buckets, validated and untouched | §3.3, R6 |
| `validateChildObject.validCaChild` | A child CA's certificate counted in its own bucket | Counted in the parent's, as from a shortcut | object counts independent of the path |
| `markAsUsed` | A bucket counts the objects the whole run visits first in it | In a partial run, the ones that round visits first in it | §3.4, step 5; §3.3 |
| `insertPreparedObject` | Stores an object and its indexes | Also appends its AKI and digest to `object_changes` | decision 6 |
| `makeMftShortcut` | — | Keeps the manifest's content digest and the CRL's revoked-serials digest | decisions 3, 6 |
| `saveBuckets` | Writes buckets and the head | Also the TA's claimants and `seen_seq`; prunes the log | §3.3, decision 6 |
| `runValidation` | Validated every TA whole | Takes a `ValidationRequest` per TA, reads them with `readRunBase` | §3.4, decision 6 |
| `NextUpdateTimeIsInThePast`, `ThisUpdateTimeIsInTheFuture` | Carried the time of validation | Don't; the message no longer says "(current time is …)" | bucket content stable over time |

Mechanical: `withCaBucket` takes whether the CA is from its shortcut, `prepareBucketWrites`
takes claimants and `seen_seq` per TA, `validateMultipleTAs` the bases and scopes, and
`Main` passes no requests.

### 4. Invariants

| Invariant | Enforced in | Pinned by |
|---|---|---|
| A partial run, then the current buckets, equals a full run over the same cache | the whole path | `partial-diff.sh`, 7 scenarios; TopDownSpec "Validates only the CA that changed, as a full run does", the removed and escalation tests compare buckets with a full run |
| A child is kept only if it isn't dirty, has the same certificate and would be entered the same way | `keepUnchangedChild` | "Keeps a child only if it would be entered the way it was" |
| A CA that doesn't claim its key starts the run again from its parent; the TA's, from the whole TA | `validatePartially` | "Starts from the parent of a CA that doesn't claim its key" |
| What isn't validated or kept under a validated CA is gone, unless validated elsewhere | `goneBuckets` | "Works out where to start and what is gone"; "Finds a child CA removed from the manifest gone" |
| A key stays with its owner; a claimant gets it when the owner is gone, in full and partial runs | `ownedByAnother`, `validateRounds` | "Leaves a key with the certificate that claimed it"; "Gives a claimant the key …" ×2 |
| A bucket's object count doesn't depend on the path or on a restart | `markAsUsed`, `validCaChild`, the resume's pre-mark | the full-run comparisons above |
| A run that doesn't commit leaves the log unseen | `seen_seq` written only in `saveBuckets` | `partial-diff.sh` log-killed |
| Stored objects are logged once, with their AKI and digest | `insertPreparedObject` | "Logs what is stored, with the digests of manifests" |
| The log is kept from what the active TA furthest behind has seen | `saveBuckets` | DatabaseSpec "Should keep the change log from what every active TA has seen" |
| A re-issued manifest or CRL with the bucket's digest doesn't make the CA dirty | `changedKeys` | "Makes dirty what changes in the log" |
| A partial run writes what it validated and deletes what it found gone, nothing else | `prepareBucketWrites`, `saveBuckets` | DatabaseSpec "Should write what a partial run validated and delete what it found gone" |

### 5. Differences from master

- **Intended:**
  - The update-time errors lost "(current time is …)". Two full runs a second apart
    rewrote 82 buckets because of it.
  - Two certificates with one SKI in a TA: the one with the bucket wins, not the
    first one there. A replaced certificate (same key, new object) gets its key in a
    follow-up round, with the same buckets as master's single pass.
- **`partial-diff.sh`,** over the master cache of 1 Dec 14:11 relabelled to version 74
  with its shortcuts wiped and three full base rounds (`WIPE_SHORTCUTS=1
  BASE_ROUNDS=3`): noop, lost-mfts, later, removed, killed, log and log-killed all
  give no differences. The killed scenario's middle run, with nothing dirty, leaves
  the buckets as before the change, as §3.7 says it would; a full run repairs them.
- **`topdown-diff.sh`** wasn't run against Phase 2 or master for this phase: the
  database version and the shortcut format changed, so the two builds can't share
  a cache copy. The full runs of `partial-diff.sh` write nothing in a third round.

### 6. Numbers

B3 is in §7.5 of the plan. In short, with the bench's `-N16`:

| Run | Buckets validated | Wall | CPU | Read the buckets |
|---|---|---|---|---|
| whole, all TAs | 56,575 | 3.10 s | 24.3 s | 197 ms |
| 1 random CA | 1 | 0.66 s | 1.76 s | 367 ms |
| 1,000 random CAs | 1,001 | 0.74 s | 2.45 s | 384 ms |
| 10,000 random CAs | 10,087 | 1.51 s | 9.81 s | 406 ms |
| replay, median of 122 30 s windows | 1 | 0.71 s | 2.15 s | 310 ms |

- **The validation of a few CAs takes milliseconds;** the rest is fixed: reading all
  bucket details (~370 ms), decision 5's aggregation of the untouched buckets' states
  and publication points (0.65 s CPU, 444 MB allocated), `markAsValidated` (~270 ms,
  as in master's F) and GC (~60% of the CPU).
- **The crossover** with a whole run is at about two thirds of a TA's CAs dirty, at
  random.
- **What it means for Phase 4:** 15 windows an hour with changes, at ~2.5 s CPU each
  plus a worker start, is ~40–50 s/h, against B0's 209 s/h of whole runs; the periodic
  full pass comes on top. The fixed cost, not the CAs, decides the savings.
- The bug of `3900ef92` (a CA on the way to a dirty one was kept) was found by B3:
  10,000 dirty keys validated 2,965 buckets. The bench now counts the dirty CAs that
  weren't validated; it's 0 in every run above.

### 7. Where bugs would hide

- **The skip (`keepUnchangedChild`).** A wrong "equal" keeps a stale subtree. It
  compares the whole entry, so a change of scopes, resources, overclaiming, depth or
  the way in makes the child validated. Tested by the full-run comparisons; not
  tested: a CA certificate listed by two parents, where the stored parent differs
  and the child is validated again from the second one.
- **Restarts and rounds.** A restart forgets the claims and the per-run counts but
  keeps objects marked as used and the publication points; a follow-up round gets
  new claims and counts. A mistake shows as object counts or warnings that differ
  from a full run. Tested by the escalation and claimant tests.
- **The log's completeness.** Every store goes through `insertPreparedObject`, but
  deletions aren't logged: a manifest that the cache cleanup deletes (lost-mfts)
  doesn't make its CA dirty. Phase 5.1 (cleanup by liveness) is what stops that.
  Unparsed objects aren't logged either; a new object on a manifest comes with a new
  manifest, which is.
- **Digests.** A new manifest with the bucket's digest is skipped while the bucket's
  manifest is valid; its expiry makes the bucket due. If `manifestContentDigest`
  missed something that matters for validation, a CA would stay stale until it's
  due. It covers every entry but the CRL, whose revoked serials have their own digest.
- **Aggregation.** A partial TA's validations and publication points come from the
  stored states of untouched buckets, read in the transaction that read the head; C3
  refuses the write if anything changed since. The aggregation is compared in
  `partial-diff.sh` (issues, metrics, repositories).
- **Not tested:** a CA under two TAs, a TA with more than 50,000 changes in the log,
  and `--save` with `--die-before-save` (unsupported).

### 8. Leftovers

- **Phase 4** wires it in: `ValidationParams` carries the requests, the main process
  asks for `ValidateChanged`, C1 at start-up, and `TaValidationResult` from the index.
- **The fixed cost of a partial run** (§6) is what decides Phase 4's savings, and
  needs a decision before Phase 4 (plan, §9).
- **The hash cost** from Phase 1 is still there.
- **`descendantsOf`** wasn't added: `goneBuckets` walks the stored parents in memory.
- **Objects under kept CAs aren't marked as used,** so the cache cleanup needs the full
  pass more often than its 24 h until Phase 5.1.

## Phase 3, continued — the fixed cost of a partial run

Commits `6350bdda..a2f37a2e`, on top of the Phase 3 report. B3 showed that a partial
run of a few CAs cost ~2 s CPU before it validated anything, and the maintainer asked
to cut that before Phase 4. Four steps, each measured on its own with a run of one
random CA (bench, `-N16`, medians of 3 rounds):

| Step | Commit | Wall | CPU | Allocated | Read the buckets |
|---|---|---|---|---|---|
| Phase 3 as reported | `7cd3ff17` | 0.66 s | 1.76 s | 900 MB | ~370 ms |
| 1. No marking of used objects when every TA is partial | `6350bdda` | 0.40 s | 0.97 s | 485 MB | ~370 ms |
| 2. The main process puts a TA's publication points together | `3cb31182` | (with 3) | | | |
| 3. The worker doesn't put a TA's validations together | `b56af747` | 0.17 s | 0.18 s | 36 MB | ~370 ms |
| 4. A partial run reads only the buckets it needs | `a2f37a2e` | 0.15 s | 0.15 s | ~0 | ~0–75 ms |

Decision 5 is revisited by steps 2 and 3, see the plan (§5).

### 1. Size

`git diff --numstat 7cd3ff17..a2f37a2e`, about 690 lines added and 270 removed:

| File | Added | Removed | Group |
|---|---|---|---|
| `src/RPKI/Validation/TopDown/Partial.hs` | 145 | 34 | production |
| `src/RPKI/Validation/TopDown.hs` | 117 | 82 | production |
| `src/RPKI/BucketIndex.hs` | 107 | 23 | production |
| `src/RPKI/Store/Database.hs` | 98 | 36 | production |
| `src/RPKI/Workflow.hs` | 52 | 22 | production |
| `src/RPKI/Validation/TopDown/Bucket.hs` | 42 | 9 | production |
| `Context.hs`, `Prometheus.hs`, `SQLite.hs` | 27 | 17 | production |
| `test/src/RPKI/Store/DatabaseSpec.hs`, `TopDownSpec.hs` | 68 | 29 | tests |
| `perf/ValidateTAsBench.hs` | 47 | 30 | bench |

New things:
- **`Bucket`:** `BucketSummary` and `bucketSummary`; `SomeBuckets` gets the stored hashes
  of the buckets it validated; `BucketDetails` has only the entry.
- **`Partial`:** `StoredBuckets` (`storedFromMap`, `storedFromDb`, `afterRound`,
  `parentOfStored`), and monadic `resolveDirtyM`, `withoutDirtyAncestorsM`,
  `withAncestorsM`, `goneBucketsM` under the pure ones. `changedKeys` no longer takes
  the due buckets.
- **`BucketIndex`:** `TaTotals`, `countSummary`, `taSummary`; slices keep the next change
  instead of anything else; `applyBucketChanges` takes the replaced summaries.
- **`Database`:** `getStoredBuckets`, `getStoredChildren`, `getRootBucket`,
  `getDueBuckets`, `getBucketIssuesAt`, `getBucketMetricsAt`; `BucketChanges.replaced`.
  `getCurrentBuckets` reads no buckets for the TAs validated partially.
- **Schema:** `ca_buckets.metrics`, the metrics apart from the issues in `state`.
  `currentDatabaseVersion` is 76.
- **`updatePrometheus`** takes the counts of the buckets per TA and per repository.

### 2. Reading order

1. [Partial.hs](src/RPKI/Validation/TopDown/Partial.hs) `StoredBuckets`: how a partial
   run reads buckets, and a follow-up round on top of them.
2. [BucketIndex.hs](src/RPKI/BucketIndex.hs) `TaTotals` and `countSummary`, then
   `applyBucketChanges`.
3. [Workflow.hs](src/RPKI/Workflow.hs), the success path of a run: `withBuckets` and
   the Prometheus counts from the index; `readRunBase`.
4. [Database.hs](src/RPKI/Store/Database.hs) `getValidationsPerTA`, `getMetricsPerTA`
   and `getValidationOutcomes`: R6 in the readers.
5. [TopDown.hs](src/RPKI/Validation/TopDown.hs) `validateTA` (what the worker gives),
   `validateRounds` and `validatePartially` over the store.

### 3. Existing functions that behave differently

| Function | Before | After | Rule |
|---|---|---|---|
| `validateMultipleTAs` | Marked the objects every run visited | Only if a TA was validated whole | cache cleanup needs the full pass anyway (Phase 5.1) |
| `validateTA` | Gave a TA's validations, publication points and pending CAs from its buckets | Gives what isn't in a bucket | R5, R6, §3.6 |
| `runValidation` | Saved a TA's validations with its buckets' | Saves what isn't in a bucket | R5 |
| `getValidationsPerTA`, `getMetricsPerTA`, `getValidationOutcomes` | The rows of the TAs | The rows and the buckets of the version | R6 |
| The main process after a run | Took publication points, next change and pending CAs from the worker | Adds the index's totals of the TA | §3.6 |
| `updatePrometheus` | Counts from the run's metrics | Plus the counts of the TAs' buckets from the index | §3.6 |
| `getCurrentBuckets` | All buckets, with entries for partial TAs | All buckets for whole TAs, none for partial ones | §3.4, step 1 |

### 4. Invariants

| Invariant | Enforced in | Pinned by |
|---|---|---|
| A TA's totals in the index, caught up over versions, equal a fresh load | `countSummary`, `applyBucketChanges`, `getBucketChangesSince` | DatabaseSpec "Should bring the bucket index up to date over versions it skipped", now with publication points and metrics in the buckets |
| What the main process puts together of a TA is what its buckets have | `taSummary` | bench: "the summaries of the TAs read back are their buckets'", `True` in every round |
| A TA read through the readers is its row and its buckets | the readers | DatabaseSpec "Should read payload getters with fallback and active TA filtering" |
| A partial run gives the buckets, issues, metrics and summaries a full run gives | everything above | `partial-diff.sh`, all 7 scenarios after every step |
| A partial run reads the buckets it touches | `StoredBuckets`, the Database lookups | B3: reads of ~0–75 ms; "dirty CAs that weren't validated: 0" |

### 5. Differences from master

- **Behaviour:** none intended. `/api/validations`, `/api/metrics` and the UI read the
  same issues and metrics, now put together when they're read.
- **Cost moved to readers:** a request for a version's validations or metrics decodes
  the states or metrics of all its buckets, a few hundred ms. They're user requests;
  Prometheus doesn't read them.
- **`partial-diff.sh`,** all seven scenarios, no differences, after steps 2, 3 and 4.
  Its dump now takes issues, metrics and the main process's summaries through the
  readers and the index.

### 6. Numbers

B3 again over the same base (rebuilt at version 76), the same runs and flags as in
§7.5, medians of 3 rounds:

| Run | Buckets validated | Wall before → after | CPU before → after | Allocated after | Read the buckets after |
|---|---|---|---|---|---|
| whole, all TAs | 56,575 | 3.10 → 3.12 s | 24.3 → 24.1 s | 13.1 GB | 190 ms |
| 1 random CA | 1 | 0.66 → 0.15 s | 1.76 → 0.15 s | ~0 | 73 ms |
| 10 | 10 | 0.75 → 0.15 s | 1.95 → 0.15 s | ~0 | 73 ms |
| 100 | 101 | 0.69 → 0.16 s | 1.84 → 0.21 s | 30 MB | 85 ms |
| 1,000 | 1,001 | 0.74 → 0.20 s | 2.45 → 0.62 s | 243 MB | 69 ms |
| 10,000 | 10,087 | 1.51 → 1.30 s | 9.81 → 9.98 s | 5.6 GB | 80 ms |
| the 10 CAs with most leaves | 10 | 1.07 → 0.68 s | 4.70 → 2.54 s | 1.2 GB | 0 ms |
| replay, median of 122 30 s windows | 1 | 0.71 → 0.155 s | 2.15 → 0.161 s | | 310 → 0 ms |
| replay, p90 | | 0.83 → 0.29 s | 2.48 → 0.61 s | | |

- **The replay's 122 windows** took 50 s CPU instead of 280 s. At 15.3 windows an hour
  with changes, partial runs would be ~6 s CPU an hour of validation, plus starting a
  worker for each.
- **The read of ~70 ms** in the random runs is the bench's own full read of the buckets
  before it, to pick them, being collected: with dirty keys from a file, or in the
  replay, reading the buckets takes 0–1 ms.
- **Every run** validated every dirty CA.

### 7. Where bugs would hide

- **The counted totals in the index.** A catch-up subtracts what the replaced buckets
  had at the index's version. A missed row would leave a total wrong until a reload;
  a pruned version reloads everything (C2). The catch-up test compares with a fresh
  load, with publication points and metrics that change between versions.
- **The store of a partial run.** It reads in separate transactions during the run;
  if another writer changes the TA's buckets meanwhile, C3 refuses the run's write.
  A partial run that turns into a run of the whole TA reads all keys to find what's
  gone; that path isn't covered by a test or a scenario.
- **The readers.** A TA's row and its buckets must not both have the same metrics, or
  they'd count twice: the worker saves only what isn't in a bucket, and the database
  version was bumped so that no older row is read this way.

### 8. Leftovers

- What's left of a worker run is starting it (F, ~0.6 s wall on Linux) and its
  version transaction; Phase 5.5 (small runs in the main process) would remove both.
- Full runs still mark every object, ~0.5 s.
- History note: the commits from `874eb26a` on were rewritten before pushing, to undo
  trailing whitespace an edit helper had stripped from untouched lines. The content
  is the same; the old history is on branch `per-ca-validation-ws-backup`.

## The HTTP API with buckets

Commits `f69b7df7..bbb3b58a`. Payloads, issues and metrics of a version are read from
its buckets since Phase 2 and the fixed-cost work, which made the endpoints that read
the database slower. Measured with three instances on copies of the same cache, the
same flags and `+RTS -M3g`: the long-running master, a fresh master and the branch;
medians of 7 requests (`apitime-*.txt` in `~/tmp/rpki/per-ca-validation/api`).

| Endpoint | master | branch before | branch after |
|---|---|---|---|
| `vrps.csv` (latest, memory) | 197 ms | 267 ms | 257 ms |
| `vrps.csv?version=` current | 816 ms | 1022 ms | 247 ms |
| `vrps.csvext` | 5.1 s | 5.5 s | 2.95 s |
| `aspa` | 11 ms | 69 ms | 19 ms |
| `bgpsec`, `spls`, `gbrs` | 3 ms | 55 ms | 0 ms |
| `validations` | 22 ms | 62 ms | 9 ms |
| `metrics` | 1 ms | 181 ms | 1 ms |
| UI `/` (gzipped) | 87 ms | 294 ms | <1 ms |

- **Partial indexes** (`f69b7df7`): every reader of a version went through all bucket
  rows, history included; one index per payload column, issues and metrics, named in
  the query.
- **`vrps.csvext`** (`01f13f3a`): one query per ROA for its locations (~435k) became
  batches that keep the location `pickLocation` picks, and each ROA's URI and TA are
  encoded once. Same rows as master.
- **The main page** (`382ac248`) is rendered once a version is published, by a thread
  next to the HTTP server, and kept gzipped. What it shows of the repositories and
  the system is as of the version.
- **The current version from memory** (`bbb3b58a`): `/api/metrics` from what the page
  was rendered with, and `?version=` of the current version as without a version.
- **The live heap** (`f128963d`, `65aac957`): the in-memory VRP endpoints were ~60 ms
  slower because GC copied a live heap of 106 MB against master's 58 MB (`-hT`, minimum
  over samples). Found with an info-table (`-hi`) and a retainer (`-hr`) profile:
  - The strict `fromDistinctAscList` of containers 0.7 forces only every other value
    (`next (State1 l stk) (kx, x) = State0 (Push kx x l stk)`). Half the slices of the
    index were thunks that kept their bucket: after a load a copy of its VRPs, after a
    catch-up a view of the TA's previous VRP arrays. The slices are now evaluated
    before they go into the map; the catch-up test checks it with `GHC.Exts.Heap`.
    106 -> 82 MB.
  - Counting the unique VRPs through the payloads kept them there (~13 MB), for RTR
    and the validity API. Without either they are counted apart and dropped. 82 ->
    68.5 MB.
  - What's left over master is the index: its maps, slices and keys, ~10 MB.

  | In memory | master | before | after |
  |---|---|---|---|
  | `vrps.csv` | 191 ms | 249 ms | 216 ms |
  | `vrps-unique.csv` | 250 ms | 298 ms | 266 ms |

- **Left:** reading the VRPs of an older version reads ~49k bucket rows instead of 5
  per-TA ones (~1 s).


## Phase 4 — Per-CA triggers in the workflow

Commits `e64f9d71..ffd9bebe`. The workflow asks for partial runs: a fetch, or an object
that expires or becomes valid, asks for the CAs of the TA that changed; the worker finds
them in the change log and the due buckets (decision 6, already in Phase 3). Partial
validation is on by default, `--no-partial-validation` turns it off.

### 1. Size

`git diff --numstat 70a4717f..f690e2fc`, about 520 lines added and 170 removed:

| File | Added | Removed | Group |
|---|---|---|---|
| `src/RPKI/Workflow.hs` | 134 | 51 | production |
| `src/RPKI/Store/Database.hs` | 77 | 30 | production |
| `src/RPKI/Workflow/Shared.hs` | 72 | 44 | production |
| `src/RPKI/Validation/TopDown/Partial.hs` | 49 | 5 | production |
| `src/RPKI/Validation/TopDown/Bucket.hs` | 26 | 2 | production |
| `Prometheus.hs`, `Worker.hs`, `TopDown.hs`, `Config.hs`, `Fetcher.hs`, `BucketIndex.hs`, `Main.hs` | 54 | 9 | production |
| `SharedSpec.hs`, `TopDownSpec.hs`, `DatabaseSpec.hs` | 106 | 30 | tests |
| `perf/ValidateTAsBench.hs` | 1 | 1 | bench |

New things:
- **`ValidationRequest`** moves to `Bucket` and gets a `Semigroup`: two requests for a TA
  are one that asks for both, the whole TA when one is whole or they can't be combined.
- **`WorkflowShared.tasToValidate`** is a `Map TaName ValidationRequest`;
  `ValidationParams` carries the requests to the worker.
- **`Due`** is a record: the periodic moment, moved only by a run of the whole TA, and
  the moment of the next validity change.
- **`TaValidationResult`** gets `validatedWhole` and `unaskedBuckets`; `TopDownResult`
  gets `validatedWhole`.
- **The safety net:** `Partial.unaskedChanges`, `RunBase.asked`, `Database.BucketContent`,
  `bucketContent` and `getBucketContents`, and the gauge
  `rpki_prover_full_validation_unasked_changes{trustanchor}`.
- **`BucketSummary.objectCount`** and `TaTotals.objectCount`, for the limits of a TA.
- **`StoredBucket.hasIssues`.**
- **`ValidationConfig.partialValidation`** and `--no-partial-validation`.

### 2. Reading order

1. [Shared.hs](src/RPKI/Workflow/Shared.hs): `Due`, `dueAfterValidation`,
   `revalidateWhenDue`, `requestRevalidation`.
2. [Workflow.hs](src/RPKI/Workflow.hs) `runAll`: `partialAllowed`,
   `triggeredValidationLoop` and `waitForTasToValidate`; after a run that succeeded, the
   limits of a TA, the gauge and the moments of the TAs.
3. [Workflow.hs](src/RPKI/Workflow.hs) `readRunBase` (`asked`) and `runValidation`, the
   safety net.
4. [Partial.hs](src/RPKI/Validation/TopDown/Partial.hs) `unaskedChanges`, and
   `changedKeys` with `hasIssues`.
5. [Database.hs](src/RPKI/Store/Database.hs) `BucketContent`, `getBucketContents`, and
   the queries of `getBucketChangesSince`.

### 3. Existing functions that behave differently

| Function | Before | After | Rule |
|---|---|---|---|
| `requestRevalidation` | Added TAs to a set | Merges requests per TA | Phase 4 |
| `revalidateFor` (fetcher) | Asked for the TAs of the repository | Asks for their changed CAs | decision 6 |
| `revalidateWhenDue` | Asked for a TA when either moment came | The changed CAs at a validity change, the whole TA at the periodic moment | Phase 4 |
| `dueAfterValidation` | Every validation replaced the moment | Only a whole run moves the periodic one | Phase 4 |
| `fetchTaCertificates` | Asked for the TAs | Asks for them whole | §3.4 |
| The validation loop | Every run whole | As asked; the first run, the retry after a failure, the one-off mode, `--no-incremental-validation` and `--no-partial-validation` whole | §3.4, C1 |
| `adjustFetchers` after a run | All the TAs | Not a TA that went over its limits in a partial run | §3.4 |
| `readRunBase` | Read the change log for the TAs asked for their changes | For every TA with buckets, for the safety net | Phase 4 |
| `changedKeys` | A manifest or CRL with the bucket's digest never made a CA dirty | It does when the bucket has issues | found live, see 7 |
| `getBucketChangesSince` | Went by the TA's name | Named indexes on `valid_from` and `valid_to` | §3.6 |

### 4. Invariants

| Invariant | Enforced in | Pinned by |
|---|---|---|
| A TA is validated whole at least every `revalidationInterval` | `Due.periodic`, moved only when `validatedWhole` | SharedSpec "Is due whole an interval after the last validation of all of it", "Revalidates whole again an interval later" |
| A validity change asks for the changed CAs, the periodic moment for the whole TA | `revalidateWhenDue` | SharedSpec, the first and fourth cases |
| Partial runs give the buckets a full run gives | Phases 3 and 4 | `partial-diff.sh`, 7 scenarios; the live check below |
| What a whole run changes in payloads, issues or publication points that nothing asked for is counted | `unaskedChanges`, `BucketContent` | TopDownSpec "Tells the changes of a full run that nothing asked for"; DatabaseSpec "Should read back what a bucket has as it was written" |
| A re-issued manifest or CRL makes a CA with issues dirty | `changedKeys` | TopDownSpec "Makes dirty what changes in the log" |
| The object count of a TA in the index is its buckets' | `countSummary` | DatabaseSpec "Should bring the bucket index up to date over versions it skipped" |

### 5. Differences from master

- **Behaviour:** the same payloads, compared every hour (B4). A TA is validated in part
  between whole runs, which come at least every 15 minutes.
- **Logs:** `Validating TAs [...], world version V, whole: [...], the CAs that changed:
  [...]`; a whole run logs the buckets nothing asked for (warning) and the ones rebuilt
  with the same content (debug).
- **Prometheus:** `rpki_prover_full_validation_unasked_changes{trustanchor}`.
- **Option:** `--no-partial-validation`. Without it partial runs are on, which the live
  comparison needs. The plan left open whether every run should stay whole by default
  until the 24 h comparison has passed; that's for the maintainer.
- **Not as planned:** the main process doesn't keep a priority set of
  `(next_change, TA, SKI)`. It keeps the earliest next change per TA, from the index, and
  the worker reads the due buckets (`getDueBuckets`) with the change log, which decision
  6 made the simpler way.

### 6. Numbers

**B4, the first hour** (2026-12-03 05:38–06:40). The branch at `f690e2fc` in
`~/tmp/rpki/per-ca-validation/live4`, against a master instance started the day before,
both with `--cpu-count 8 --allow-overclaiming +RTS -M3g`; CPU of the main process and of
its workers from `/proc`, worker CPU by kind from the logs. It runs on for 24 h.

| | branch | master |
|---|---|---|
| CPU, main process | 31.6 s/h | 34.9 s/h |
| CPU, workers | 200.2 s/h | 341.1 s/h |
| CPU, total | 231.8 s/h | 376.0 s/h |
| of which validation workers | 76.3 s/h | 207.0 s/h |
| validation runs | 48 in 62 min: 4 whole, 44 partial | 45/h, of the TAs fetched |
| CPU of a validation run | partial: median 212 ms, p90 1.2 s; whole (all 5 TAs): 15.5 s | median 4.2 s |
| RSS of the main process, median | 307 MB | 369 MB |

- **Where the validation CPU goes now:** the four whole runs an hour are 62 of the
  76 s/h. All TAs come due together, since they were all validated at start-up. A longer
  interval for them is Phase 5.2, after cleanup by liveness (5.1).
- **A partial run** validates a median of 2 CAs of a TA (p90 43).
- **The main process per version:** index catch-up median 0 ms (p90 3 ms, was ~110 ms
  before `baa7259c`); publishing 109 ms; rendering the main page 250 ms.
- **Outputs,** compared every hour: equal at the start; at 06:38 one VRP was only on the
  branch, from a ROA the branch had fetched from CNNIC at 06:38:07 and master hadn't
  fetched yet.
- **The safety net:** no bucket changed in content without a change asking for it; the
  whole runs rebuilt 4,737 buckets with the same content (re-issued manifests, ~1,200
  per run).

**Partial and full runs give the same buckets.**
- `partial-diff.sh`, all seven scenarios, on the Phase 4 build: no differences.
- On the live instance, a copy of its cache validated whole once by the bench
  (`b4/live-check.sh`), compared with the buckets the partial runs left: no difference in
  payloads, issues or publication points, at three points: after 45 minutes of partial
  runs; after killing a validation worker 100 ms into a partial run (the retry, whole,
  reported nothing unasked) and the main process during a run (its worker didn't
  commit; the restart validated whole); and after the first hour of B4. Each time a
  few hundred buckets differed only in their manifest and CRL keys, object count or next
  change.

### 7. Where bugs would hide

- **Missing triggers.** Anything that changes what a bucket gives without an object
  change in the log or a validity change. The safety net counts it at every whole run.
  The first live runs found one, fixed in `9b4c09f2`: a CA that had fallen back from a
  manifest with a smaller number kept the error while the next manifest, with the same
  objects, didn't make it dirty.
- **Buckets built from an older manifest.** By design (decision 6) a re-issued
  manifest or CRL with the same digest doesn't make a CA dirty. Its bucket keeps the old
  manifest and CRL keys, object count and next change until the old manifest expires
  and the bucket is due. A whole run rebuilds such buckets (hundreds per run, logged
  apart). Phase 5.1, cleanup by liveness, has to keep the new manifest of such a CA too.
- **Entries.** A CA under a parent with a new manifest is entered from its certificate,
  and from its shortcut by the run after. Its bucket's entry differs until its parent
  is validated again; the safety net leaves the entry out.
- **The limits of a TA** after a partial run count the objects of the buckets, not the
  TA certificate outside them, and the repositories of the TA.
- **Failed runs.** The retry is whole, so a failed partial run doesn't depend on the
  change log being retried right; `log-killed` covers that path offline.

### 8. Leftovers

- **Per-version cost of the main process.** Index catch-up is 2–4 ms; publishing is
  ~100 ms, most of it the total unique VRP count, which sorts all the VRPs; rendering
  the main page is ~250 ms. With versions every minute or so that's ~20 s/h. Keeping
  each TA's sorted unique VRPs in the index (~12 MB) would make the total a merge.
- **The default of `--no-partial-validation`**, for the maintainer.
- **B4 over 24 h,** running; the sampler and `b4-summary.sh` are in
  `~/tmp/rpki/per-ca-validation/b4`.
- **Whole runs of all the TAs at once** cost 15.5 s CPU every 15 minutes, most of the
  validation CPU now.
- **Phase 5.**

## After Phase 4 — two wake-ups, stable paths and Phase 5.2

Commits `4637462e..181aad16`, on the branch after the Phase 4 report. They came out of
the first 12 hours of B4:
- the safety net's first report was a false positive;
- looking into it showed the fetcher didn't apply the rule the worker finds changed CAs
  with;
- the safety net's later reports were issue paths that depend on how a CA is entered.

Then Phase 5.2, as the maintainer decided on 2026-12-03: whole runs every hour, with
Phase 5.1 deferred.

### 1. Size

`git diff --numstat 9d385f6b..181aad16`, about 190 lines of production code added and
70 removed:

| File | Added | Removed | Group |
|---|---|---|---|
| `src/RPKI/Workflow/Revalidation.hs` | 55 | 4 | production |
| `src/RPKI/Validation/TopDown.hs` | 46 | 28 | production |
| `src/RPKI/Workflow.hs` | 33 | 28 | production |
| `src/RPKI/Config.hs` | 22 | 0 | production |
| `app/Main.hs` | 12 | 2 | production |
| `Fetcher.hs`, `Partial.hs`, `Shared.hs`, `Bucket.hs` | 20 | 10 | production |
| `RevalidationSpec.hs`, `SharedSpec.hs`, `TopDownSpec.hs` | 113 | 28 | tests |
| `perf/live-check.sh` (new) | 69 | – | scripts |

New things:
- **`Revalidation.pendingChanges` and `changedSinceBuckets`:** what a run of a TA would
  find changed for a CA, for the fetcher.
- **`Partial.maxLoggedChanges`,** moved out of `readRunBase`.
- **`RunBase.logHead`.**
- **`TopDown.focusOnCa`.**
- **`Config.partialValidationAllowed`,** moved out of `runAll`, and
  `Config.wholeValidationEvery`.
- **`ValidationConfig.wholeValidationInterval`** and `--whole-validation-interval`,
  1 hour by default.
- **`perf/live-check.sh`:** the check of a running instance against a whole run of a
  copy of its cache, which was a script in `~/tmp` until now.

### 2. Reading order

1. [Revalidation.hs](src/RPKI/Workflow/Revalidation.hs): the module comment,
   `manifestVerdict`, `pendingChanges`, `changedSinceBuckets`; then `revalidateFor` in
   [Fetcher.hs](src/RPKI/Workflow/Fetcher.hs).
2. [Workflow.hs](src/RPKI/Workflow.hs) `runValidation`: `checked` and `lateKeys` in the
   safety net.
3. [TopDown.hs](src/RPKI/Validation/TopDown.hs):
   - `focusOnCa` and its two callers, `validateCa` and `validateCaNoFetch`;
   - `manifestFullValidation` (`join $ uniqueFocusOn ...`, and `hasIssues` moved out of
     `processChildren`);
   - `validateChildObject`, `findAndValidateCrl` and `validateLocationForShortcut`.
4. [Config.hs](src/RPKI/Config.hs) `wholeValidationEvery`, and where the workflow uses
   it: `wholeInterval` in `runAll`, and `withWorkflowShared`.

### 3. Existing functions that behave differently

| Function | Before | After | Rule |
|---|---|---|---|
| `manifestVerdict` | `SameAsShortcut` when the manifest lists what the shortcut lists | Also only when a run wouldn't validate the CA again by its bucket: no issues in it, and a new CRL revokes the same serials | decision 6, C4 |
| `runValidation`, the safety net | Asked: the changes up to the log head the run started from | Also the ones logged until the run ends | Phase 4 |
| `manifestFullValidation` | The children were validated under the manifest's focus | In the scope of the CA; the manifest's focus is only around the checks of the manifest and its CRL | decision 7 |
| `validateCa`, `validateCaNoFetch` | A CA from its certificate was in the path by its location | By its certificate's key, as from its shortcut; the TA certificate stays where its TAL says | decision 7, 2026-12-03 |
| `validateChildObject`, `manifestFullValidation`, `findAndValidateCrl` | An object validated in full was in the path by its location | By its key | decision 7, 2026-12-03 |
| `validateLocationForShortcut` | Reported multiple locations under an extra location focus | In the scope of the object, as for one validated in full | decision 7 |
| The periodic moment: `revalidateWhenDue`, `dueAfterValidation`, `withWorkflowShared` | `revalidationInterval`, 15 minutes | `wholeValidationEvery`: 1 hour with partial validation, `revalidationInterval` without it | Phase 5.2 |

Mechanical: `maxLoggedChanges` and `partialAllowed` moved; the warnings of `TopDownSpec`
cleared.

### 4. Invariants

| Invariant | Enforced in | Pinned by |
|---|---|---|
| A fetch wakes the validation for a CA that a run would validate again | `changedSinceBuckets` in `manifestVerdict` | RevalidationSpec "Asks the buckets whether a run would validate the CA again", "Tells whether a new manifest is a reason to revalidate" |
| Everything under a CA is in the same path however the CA is entered | `focusOnCa`; the keys in `validateChildObject`, `manifestFullValidation` and `findAndValidateCrl` | Not in a unit test. The live reproduction below gives no differences in content; `partial-diff.sh` 7/7 |
| A TA is validated whole at least every `wholeValidationEvery` | `Due.periodic` | SharedSpec "Is validated whole less often when it can be validated in part", and the Phase 4 cases |

### 5. Differences from master

- **Issue paths:** an object validated in full is in the path by its key, as master
  already put objects from shortcuts.
  - `/api/validations` and the UI show a key as a link to the object's URL, the same
    link as a location, so they look the same.
  - Where master put a manifest's location around the issues of its children (full
    validation only), there's none now.
  - An object without a location, which master put in by its hash, is shown the same
    way: the API finds its hash from the key.
- **Whole runs** come every hour with partial validation on, every 15 minutes with it
  off. `--whole-validation-interval` sets the hour.
- **The fetcher** wakes the validation for a re-issued manifest of a CA with issues.
  Master doesn't. On the live cache that's 85 manifests in 12 hours, about 7 an hour at
  most.

### 6. Numbers

**What the safety net reported in B4** (the Phase 4 build): 344 buckets in 8 reports
from 12:55 to 15:56, almost all 44 LACNIC ones and 70 RIPE ones, again and again.
- Payloads were never different: a whole run over a copy of live4 at 18:20 left every
  bucket as the partial runs had, in payloads, issues and publication points.
- The LACNIC ones are under the registro.br hub (3,703 children). A new certificate of
  the hub came from LACNIC's repository at 15:42:22, and the partial run three seconds
  later validated 3,708 CAs.
- **Reproduced offline:** two runs of all of LACNIC over one copy of the live cache, one
  with the hub's manifest shortcut removed so that its children are entered from their
  certificates.

| Build | Buckets that differ in issues | In the entry |
|---|---|---|
| Phase 4 | 43 | 3,706 |
| Manifest focus around its checks only (`14f65376`) | 23 | 3,686 |
| Keys everywhere (`0ec8c857`) | 0 | 3,683, by `viaShortcut` (see 8) |

**The first report** (08:54, one LACNIC bucket) was a fetch of registro.br that committed
2 s into a whole run. The run read the new manifest, which was logged past the head it
started from.

**`partial-diff.sh`,** all seven scenarios, after `14f65376` and again after `0ec8c857`:
no differences.

**The wake-up rule** costs the fetcher, per fetch that stores manifests:
- one read of the change log since its TAs' last runs, 214 rows on the live cache;
- one bucket lookup per TA per manifest that lists what its shortcut lists.

**B4 at 12½ hours** (the Phase 4 build against master):

| | branch | master |
|---|---|---|
| Total CPU | 241 s/h | 376 s/h |
| Validation workers | 90 s/h | 216 s/h |
| Main process | 33 s/h | 38 s/h |
| RSS of the main process, median | 313 MB | 353 MB |

- Of the 90 s/h, the four whole runs an hour are about 61 (median 15.5 s each). The 44
  partial runs an hour have a median of 187 ms.
- Outputs differed at 6 of 13 hourly comparisons, by 1 to 10 VRPs each, and never at the
  next one. Three of the six were AS834, whose ROAs change in RIPE, ARIN and AFRINIC
  within hours. Two were registro.br ROAs that the branch had first and dropped first.
  The one checked in full (CNNIC, 06:38) was a fetch three minutes apart.

**B5,** the 24 h comparison of Phase 5.2, runs from 2026-12-03 18:35 UTC:
- live5 (`51c7e7a7`, from a copy of live4's cache, HTTP 41801) against the same master;
- the sampler and `b5-summary.sh` are in `~/tmp/rpki/per-ca-validation/b5`;
- live4 keeps running until B4 ends, for a three-way window.

`perf/live-check.sh` on live5 after its first run: no differences in payloads,
publication points or issues. 157 buckets differ only in their entry, manifest keys,
object count or next change.

live5's first run reported 136 buckets nothing asked for (ARIN 24, LACNIC 44, RIPE 68).
It wrote the issues of the copied cache in the new paths, so B5 counts the safety net
from its second whole run.

### 7. Where bugs would hide

- **`changedSinceBuckets`.**
  - A CA with a bucket in only one of the repository's TAs counts there only.
  - A TA past `maxLoggedChanges` counts every CA as changed, so the fetcher wakes the
    validation; the run validates that TA whole anyway.
- **`focusOnCa`.**
  - The TA certificate is told apart by `currentPathDepth == 0`, so resuming the root
    has to keep that depth.
  - A certificate whose key isn't found by its hash falls back to its location. It is in
    the cache, since it was just read from it.
- **Loops.** `vUniqueFocusOn` now compares manifest keys, not locations. Two different
  manifest objects at one URL in a loop aren't caught by the scope, but the claims are
  what stop loops (a key already claimed in the run isn't descended into again), as on
  the shortcut path.
- **A missing trigger** now lasts up to an hour, not 15 minutes. The safety net and B5
  watch for one.
- **A CRL stored in a fetch before the manifest that lists it,** with a run in between,
  doesn't make its CA dirty once the manifest comes. Decision 6 compares the log with
  the bucket, and the run consumed the CRL's row while the manifest still listed the
  old CRL. Only a whole run catches it, now within the hour. It needs the two halves of
  one publication in two fetches, which RRDP deltas don't do.

### 8. Leftovers

- **`viaShortcut` in the entry.**
  - When a parent loses its shortcut, its children are entered from their
    certificates. The next partial run that reaches them validates them again, and the
    next whole run rewrites their entries.
  - The two ways report the same now, so the field could go: a format change.
- **A re-issued certificate** changes the path of everything under it once, since it's
  in the path by its key. The subtree is validated and rewritten once. LACNIC re-issues
  the registro.br hub's certificate about once a day.
- **Phase 5.1** is deferred. It's needed only for an interval of whole runs near the
  24 h lifetime of manifests and CRLs in the cache. It would also save the ~0.5 s that
  whole runs spend marking objects.
- **Whole runs of all the TAs at once,** now 15.5 s CPU an hour.
- **The per-version cost of the main process,** ~360 ms (Phase 4 leftovers).
- **To fill in:** B4's 24 h numbers, and B5.

## Final report

This is the §8.3 report for the work up to Phase 5.2, for reading on its own. The
sections above have the details per phase.

### What it does

A validation used to go through every object of a TA. Now it validates the CAs that
changed, and keeps what every other CA gave last time. Each CA's result is stored on
its own, as a **bucket**. A whole run still comes every hour, as a safety net. The
payloads served are the same as before.

```text
 fetch worker ─────────── one transaction ─────────────▶  objects
      │                                                   object_changes (seq, AKI, kind, digest)
      ▼
 main process, revalidateFor:
   storedByFetch ─▶ manifestVerdict (the shortcut, then the bucket's rule)
      │ RevalidateNow
      ▼
   tasToValidate: TA ─▶ ValidateChanged ◀── revalidateWhenDue: a validity change in the TA's buckets
                        ValidateWhole   ◀── revalidateWhenDue: Due.periodic, every hour
                                        ◀── the first run, a new TA certificate, the retry after a failure
      │
      ▼
 validation worker, runValidation:
   readRunBase, one read transaction: log head H; ta_sync heads; changedKeys + getDueBuckets ─▶ asked
   per TA: WholeTa (validateFromTACert) or SomeCas asked (validatePartially:
           resume CAs from their entries, keep clean children, delete what's gone, claimant rounds)
   prepareBucketWrites (content hash) ─▶ the safety net (whole runs) ─▶ version transaction:
           saveBuckets (compare-and-set on ta_sync, seen_seq = H), validation_outcomes, pruning
      │ reply
      ▼
 main process:
   BucketIndex catch-up (getBucketChangesSince) ─▶ per-TA VRPs, ASPAs, BGPsec ─▶ completeVersion (SLURM)
   ─▶ RTR, HTTP;   Due per TA;   the limits of a TA;   adjustFetchers
```

### Glossary

- **Bucket:** what validating one CA gives, by (TA, SKI): its entry, manifest and CRL,
  payloads, issues, metrics, publication points, next change and object count. It holds
  nothing of the CAs under it. Table `ca_buckets`, with history by version.
- **Entry:** how validation got to a CA: the claiming certificate's key, the parent's
  SKI, path depth, scopes, verified resources, overclaiming and `viaShortcut`. A partial
  run resumes a CA from it.
- **Claim, owner:** the certificate whose bucket has a key. The existing owner wins
  (decision 1).
- **Claimant:** another certificate of the same key, waiting in `ca_claimants`. It gets
  a follow-up round of the run when the owner's bucket goes.
- **Change log:** `object_changes`. Every stored object, by the key of its issuer, with
  the digest of a manifest's objects or a CRL's revoked serials.
- **Seen:** `ta_sync.seen_seq`. The changes in the log up to there are in the TA's
  buckets.
- **Head:** `ta_sync.version`, the last version that wrote a TA's buckets. A write is a
  compare-and-set on it (C3).
- **Dirty, asked:** a CA that a partial run validates: one with a change in the log that
  its bucket doesn't have, a due bucket, or a claimant's parent (decision 6).
- **Kept:** a clean child that a partial run doesn't descend into; its bucket stays.
- **Whole run, partial run:** `WholeTa` validates the TA from its certificate. `SomeCas`
  validates the dirty CAs and what's on the way to them.
- **Due:** a bucket's next change, when one of its objects expires or becomes valid.
  Also a TA's periodic moment, when it is to be validated whole.
- **Unsynced:** a TA whose run didn't commit (C1). It's validated whole: at start-up,
  and in the retry after a failure.
- **Index:** `BucketIndex` in the main process. It holds the buckets' payloads in packed
  arrays per TA and catches up from the version it last applied (C2).
- **Safety net:** a whole run counts the buckets whose payloads, issues or publication
  points changed although nothing asked for them, a sign of a missing trigger.

### Size and benefit

The branch against master `a8ffe373`, about 60 commits:

| | Added | Removed | Budget (§8.1) |
|---|---|---|---|
| Production | 2,942 | 478 | ~2,150 added, ~200 removed |
| Tests | 1,164 | 85 | ~1,200 |
| Bench and scripts | 874 | 58 | ~200 |

- **Production is ~37% over its budget.** The overrun is the parts the plan didn't
  foresee:
  - the HTTP API reading buckets (`HttpServer.hs`, +111);
  - the change log and the safety net;
  - the claimant rounds (Phase 3);
  - the main process putting TAs together from the index instead of the worker
    (decision 5, revisited).
- **Bench and scripts are four times their budget:**
  - the bench's `--dirty`, `--replay`, `--dump`, `--save` and `--die-before-save`;
  - `partial-diff.sh` and `live-check.sh`;
  - the scripts in `perf/per-ca`.

The biggest modules:

| Module | Added | Removed |
|---|---|---|
| `TopDown.hs` | 495 | 150 |
| `Database.hs` | 494 | 44 |
| `Workflow.hs` | 387 | 126 |
| `Bucket.hs` (new) | 343 | – |
| `Partial.hs` (new) | 255 | – |
| `BucketIndex.hs` (new) | 233 | – |
| `Context.hs` | 216 | 36 |

What it bought, on one Linux host against master over the same hours:

| | master | branch | Source |
|---|---|---|---|
| Validation workers | 216 s/h | 90 s/h with whole runs every 15 min; B5 for every hour | B4 at 12½ h |
| Total CPU of an instance | 376 s/h | 241 s/h | B4 |
| Main process | 38 s/h, 353 MB | 33 s/h, 313 MB | B4 |
| A partial run | – | median 187 ms worker CPU | B4 |
| Bytes written per version | 2.45 MB median | 0.09 MB | Phase 2 |
| The version transaction | 300–450 ms | 2–22 ms | Phase 2 |

The plan's targets for Phase 4 hold: validation at 43% of B0 (target at most 60%), the
main process below master's, RSS below master's. With whole runs every hour, validation
should come to about 45 s/h, ~21% of B0 (target at most 25% for Phase 5.2); B5 measures
it.

### How to debug

**A CA's current bucket and its history.** Closed rows are kept only back to the oldest
version kept, 3 by default.

```sql
SELECT ta_name,
       datetime(valid_from / 1e9, 'unixepoch') AS valid_from,
       datetime(valid_to / 1e9, 'unixepoch')   AS valid_to,
       hex(parent_ski), cert_key, mft_key, crl_key, object_count,
       datetime(next_change / 1e9, 'unixepoch') AS next_change,
       roas IS NOT NULL AS has_roas, state IS NOT NULL AS has_issues,
       hex(substr(content_hash, 1, 6)) AS hash
FROM ca_buckets WHERE ski = x'<SKI in hex>' ORDER BY ta_name, valid_from;
```

**The change log and how far each TA is in it.**

```sql
SELECT * FROM ta_sync;
SELECT seq, hex(aki), kind, hex(digest) FROM object_changes ORDER BY seq DESC LIMIT 20;
```

**Logs,** at debug level:
- what wakes a run:
  - `... stored N new manifest(s), K of them to revalidate for, ..., decision: ...`
  - `X was due for its periodic revalidation ...`
  - `An object of X expired or became valid ...`
- what a run is: `Validating TAs [...], world version V, whole: [...], the CAs that
  changed: [...]`;
- what it did:
  - `Validated N CA(s) of TA 'x', M gone, took ...` (partial)
  - `Validated TA 'x', got N VRPs, took ...` (whole)
  - `Buckets: N written, M replaced or deleted, hashed in ...`
- the main process: `Brought the bucket index up to version V, changed TAs: [...],
  took ...`;
- the safety net: the warning `The run of all of X changed N bucket(s) that no change in
  the log or in the validity of objects asked for, e.g. [...]`, and the debug line on
  buckets built anew with what they had.

**Metrics:** `rpki_prover_full_validation_unasked_changes{trustanchor}`, the safety
net's count at the last whole run of each TA.

**Comparing a partial run with a whole one:**
- `perf/live-check.sh ROOT WORK BIN` checks a running instance against a whole run of a
  copy of its cache.
- `perf/partial-diff.sh` runs seven offline scenarios.
- `validate-tas-bench --dirty=FILE|random:K|due|log --dump=DIR` validates a cache copy
  in part and dumps the results.

**The off switch:** `--no-partial-validation`. Every run is then whole, every
`--revalidation-interval`, and the buckets are still kept and served.

### How to remove the feature

- **Partial runs only.** The buckets pay for themselves (Phase 2: bytes written, the
  version transaction, the main process), so they can stay. The quick way is to make
  `--no-partial-validation` the default. To delete the code:
  - `Partial.hs`, and `validatePartially`, `validateRounds`, `keepUnchangedChild` and
    the resuming in `TopDown.hs`;
  - `ValidationRequest` and `RevalidationScope`, and the `ValidateChanged` requests
    from fetches and validity changes;
  - `object_changes` and `ta_sync.seen_seq`;
  - the safety net;
  - `changedSinceBuckets` and `wholeValidationInterval`.

  `ca_claimants` and the claim rule stay, since whole runs use them.
- **Everything.**
  - Revert Phases 1–4: the tables `ca_buckets`, `ca_claimants`, `ta_sync` and
    `object_changes`, `BucketIndex`, and `Bucket.hs`.
  - Put the payload columns back into `validation_outcomes`.
  - Restore the readers in `Database.hs` and `HttpServer.hs`.
  - Bump the database version.
