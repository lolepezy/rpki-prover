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
