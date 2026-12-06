# Per-CA revalidation — implementation plan

Status: proposal, nothing implemented. Written 2026-12-01 against master `a8ffe373`
(database version 69). If you are picking this up in a new session, start with §9.

## 1. Goal

Today a TA is the smallest unit validation works on. A fetch that changes one CA
revalidates its whole TA. Every run then writes the TA's complete payload blobs, and
the main process reads every TA's payloads back.

The goal is to make the CA the unit instead:

- validation produces one result per CA, a **bucket**;
- a revalidation triggered by new objects re-enters only the CAs those objects can
  affect;
- the per-TA and global payload sets are put together from the buckets.

The validation rules, fetching and the RTR protocol stay as they are. The whole-TA
**full pass** stays too. It still runs every `revalidationInterval` (15 min) and for
every trigger that can't be traced to particular CAs.

## 2. Facts the design rests on

These were measured on the master cache of 18–19 Nov 2026 (`~/tmp/rpki/master`, 26 h of
data, 56,294 CAs) on the Mac, with the scripts in `perf/per-ca/` (§9). Re-run them on a
newer cache before relying on the numbers.

**The CA tree is flat.** A few CAs each hold thousands of member CAs. This plan calls
them **hubs**.

| TA | CAs | Shape |
|---|---|---|
| RIPE | 23,646 | TA → 2 intermediates → one hub with 23,409 children. 23,384 of them have no child CAs; the largest subtree under the hub is 75 CAs. |
| ARIN | 10,452 | 21 intermediates with about 500 children each. |
| APNIC | 13,566 | A hub with 7,961 children, including national-registry subtrees of 2,099, 572 and 537 CAs. |
| LACNIC | 7,206 | Two hubs, with 3,518 and 3,679 children. |
| AFRINIC | 1,502 | A hub with 1,217 children. |

**Very few CAs change at a time.** I counted CAs that got a new CA certificate, ROA or
ASPA after the first hour. This is a lower bound: replaced ROAs can't be traced back to
their CA.

- In 30 s windows the median is 1 changed CA. Only 503 of 3,048 windows had any change
  at all.
- In 15 min windows the median is 8. RIPE sees about 13 changed CAs per hour.
- Today, a window with a change walks a median of 13.6k CAs (all CAs of the TAs it
  touches).

**Per-CA sizes are uneven.** The median CA has 1–2 leaf objects (ROAs, ASPAs and other
non-CA objects). The largest has 47,287 ROAs (ARIN) and got 13 manifests in 25 h.

**Each version rewrites whole TAs.** The `roas` column alone is 2.6 MB for RIPE,
3.4 MB for ARIN and 2.0 MB for APNIC, compressed. `getRtrPayloads` then reads every TA
back in the main process.

## 3. Design

### 3.1 The bucket

A bucket is the result of validating one CA: everything validation finds directly
under that CA's manifest. Its key is **(TA name, SKI of the CA)**. The key includes the
TA because `visitedAkis` is per TA today, so the same key can be validated in two TAs.

A bucket holds:

| Field | What it is |
|---|---|
| entry | How validation got to the CA, i.e. everything `validateCa` needs to resume there: the claiming certificate's object key, the parent's SKI, path depth, `Scopes` at entry, verified resources and the overclaiming flag. |
| manifest, CRL | Object keys of the manifest and CRL used. Empty if the CA failed. |
| payloads | `Payloads` of the CA's own leaves: ROAs, ASPAs, SPLs, BGPsec, GBRs. |
| state | The `ValidationState` (issues and metrics) reported while validating this CA. |
| publication points | The CA's fetcheables, its rsync publication points, and whether it is pending (nothing fetched yet, see `validateCaNoLimitChecks`). |
| next change | The earliest expiry or becoming-valid among the objects inside it. |
| object count | Objects visited for it, for the tree-size limit. |

A bucket does not hold its child CAs' payloads. Each child's bucket points to its
parent instead. Changes therefore never move up the tree.

### 3.2 Ownership rules: what goes into which bucket

- **R1, the boundary.** A wrapper, `withCaBucket`, runs at the top of
  [validateCa](src/RPKI/Validation/TopDown.hs#L321). It gives the CA a fresh bucket
  builder and runs the CA in an isolated `runValidator`. Everything reported or accepted
  inside belongs to that CA, unless a deeper `validateCa` takes it.
  - Payloads go to the new builder, swapped into `TopDownContext.payloadBuilder`.
  - Validity times go to the new builder, swapped into `earliestNotValidAfter`.
  - The `ValidationState` is captured from the isolated run.
  - An error is re-thrown to the caller without the state. The caller's control flow
    stays the same, and its state no longer contains the subtree.
- **R2, claiming.** A bucket exists only if the CA claims its key: it reaches
  `validateChildrenOf` ([TopDown.hs:483](src/RPKI/Validation/TopDown.hs#L483)) and
  wins. A CA that stops earlier creates no bucket. That covers an invalid certificate,
  a path that is too deep, a limit, nothing fetched yet, or a lost claim. Its state,
  publication points and counts fold into the caller's bucket, the same way they fold
  into the parent's state today.
- **R3, issues at the entry scope.** `subScope` drops a focus that is already in the
  path. A hosted CA shares its parent's publication point, so issues it reports about
  itself land at the same scope as its certificate's entry in the parent.
  `entryFor` ([TopDown.hs:1305](src/RPKI/Validation/TopDown.hs#L1305)) decides from
  exactly that scope whether the certificate's manifest entry is troubled. Today these
  issues reach it through `embedState` in `validCaChild`. So:
  - the wrapper returns them to the caller;
  - `validCaChild` passes them to `entryFor` as an explicit argument;
  - they are stored only in the child's bucket.

  This keeps the troubled/clean decisions identical to master.
- **R4, metrics** are never handed back. They stay in the bucket where they were
  counted.
- **R5, TA-level state.** What `validateTA` reports outside any CA (downloading and
  choosing the TA certificate) belongs to the TA, and stays in `validation_outcomes`.
- **R6, aggregation.** The TA result is the TA-level state plus the `mconcat` of its
  buckets. Every merge involved is a set union or a counter sum, so this equals today's
  TA result.

### 3.3 Claims across runs (from Phase 3)

Today `visitedAkis` lives for one run: whichever certificate reaches a key first
validates its manifest. With buckets kept between runs, the current bucket is the claim:

- **The existing owner wins.** Another certificate with that SKI in the same TA loses.
  It gets the `MftAlreadyValidated` warning, as today, and is recorded in
  `ca_claimants`.
- **Waiting claimants get a turn.** When a bucket is deleted, the parents of its
  claimants become dirty. They are handled in a follow-up round of the same run, with a
  bounded number of rounds, like `validateDeferredCas` on `single-path-to-ta`.
- **Full passes use the same rule**, so full and partial runs agree. This changes
  behaviour compared with master only when two certificates in one TA share a SKI. That
  count (`repeatedAki`) was 0 in every real-data run on 2026-11-18.

### 3.4 A partial run

Each TA is validated with one of two scopes:

```haskell
data RevalidationScope = WholeTa | SomeCas (Set SKI)   -- WholeTa absorbs SomeCas
```

`WholeTa` is today's full pass, plus deleting the current buckets it didn't produce.
`SomeCas` works as follows:

1. **Load bucket metadata** for the TA, without blobs: SKI → claiming certificate,
   parent, depth, entry, content hash.
2. **Resolve the dirty keys.**
   - A key with a current bucket stays as it is.
   - A key without one is replaced by the buckets of the issuers of the certificates
     with that SKI (`certificates.ski` → `aki`). This covers new and pending CAs.
   - If there are no such buckets, the CA is unknown and the key is dropped, like
     `UnknownCa` in `manifestVerdict`.
   - Keys with a dirty ancestor are dropped too: the ancestor's run reaches them.
3. **Resume each remaining key, in the work pool.**
   - Build the `TopDownContext` from the stored entry.
   - Merge the TA certificate's publication points into `publicationPoints`, as
     `validateFromTACert` does.
   - Load the CA as `CaShort`, from `shortcuts` by the certificate key, or as `CaFull` if
     it has no shortcut.
   - Run it under the scopes stored in the entry. Issues then get the same paths as in a
     full pass.
4. **Skip clean children.** In `collectPayloads`
   ([TopDown.hs:1498](src/RPKI/Validation/TopDown.hs#L1498)), a `CaChild` is skipped
   when all of these hold:
   - the run is partial;
   - the child has a current bucket whose claiming certificate is `caShortcut.key`;
   - the child isn't dirty;
   - its recomputed entry (scopes, verified resources, overclaiming flag, depth) equals
     the stored one.

   A skipped child is recorded as **kept**. New certificates, which go through
   `validCaChild`, are always descended into.
5. **Escalate.** If a resumed CA doesn't claim, because it now fails before
   `validateChildrenOf`, rerun from its parent. That is where its state belongs (R2).
6. **Delete.** For every CA claimed in the run, look at its previous children (buckets
   with `parent_ski` = this CA). Each one that was neither claimed nor kept in this run
   is deleted together with all its descendants. Keys claimed in this run elsewhere in
   the tree are excluded.
7. **Run the claimant follow-ups** (§3.3).
8. **Output:** the buckets claimed in the run, the deletions and the TA-level state.

**Limits.** `treeSize` and the repository count still apply to the objects the run
visits, which bounds the run itself. TA-wide totals are checked afterwards by the main
process (§3.6). A TA over its limit gets `WholeTa`, which applies today's cut-off
behaviour.

**Never partial:**
- one-off mode;
- `--no-incremental-validation`, because skipping relies on shortcuts;
- the first run after start-up, and any other unsynced TA (§3.7, C1);
- a TA whose certificate changed.

### 3.5 Database storage

The buckets go into a table that keeps their history by version:

```sql
CREATE TABLE IF NOT EXISTS ca_buckets (
    ta_name      TEXT    NOT NULL,
    ski          BLOB    NOT NULL,
    valid_from   INTEGER NOT NULL,  -- version that produced this content
    valid_to     INTEGER,           -- version that replaced or deleted it, NULL = current
    parent_ski   BLOB,              -- NULL for the TA certificate
    cert_key     INTEGER NOT NULL,  -- certificate that claimed the key
    mft_key      INTEGER,
    crl_key      INTEGER,
    entry        BLOB    NOT NULL,  -- CaEntry
    next_change  INTEGER,           -- nanoseconds, like world versions
    object_count INTEGER NOT NULL,
    content_hash BLOB    NOT NULL,
    payloads     BLOB,              -- compressed Payloads, NULL when empty
    state        BLOB,              -- compressed ValidationState, NULL when empty
    pps          BLOB NOT NULL,     -- fetcheables, rsync PPs, pending flag
    PRIMARY KEY (ta_name, ski, valid_from)
);
CREATE UNIQUE INDEX IF NOT EXISTS ca_buckets_current ON ca_buckets(ta_name, ski)        WHERE valid_to IS NULL;
CREATE INDEX        IF NOT EXISTS ca_buckets_parent  ON ca_buckets(ta_name, parent_ski) WHERE valid_to IS NULL;
CREATE INDEX        IF NOT EXISTS ca_buckets_due     ON ca_buckets(next_change)         WHERE valid_to IS NULL;
CREATE INDEX        IF NOT EXISTS ca_buckets_from    ON ca_buckets(valid_from);
CREATE INDEX        IF NOT EXISTS ca_buckets_to      ON ca_buckets(valid_to)            WHERE valid_to IS NOT NULL;

CREATE TABLE IF NOT EXISTS ca_claimants (
    ta_name    TEXT    NOT NULL,
    ski        BLOB    NOT NULL,
    cert_key   INTEGER NOT NULL,
    parent_ski BLOB    NOT NULL,
    PRIMARY KEY (ta_name, ski, cert_key)
);
```

How the table is used:

- **Contents of version V:** rows with `valid_from <= V AND (valid_to IS NULL OR valid_to > V)`.
  This is the "latest at or before V" idea that `validation_outcomes` already uses per
  TA, one level down.
- **Changes since version A:** current rows with `valid_from > A` (new content), and
  rows with `valid_to > A` whose key has no current row (deletions). This is all the
  main process reads after a run. A is the last version its index applied, not
  necessarily the previous run (§3.7, C2).
- **Writing:** the run's buckets are compared by content hash with the current rows,
  read once at the start of the run. A changed bucket closes the current row
  (`valid_to = V`) and inserts a new one. An unchanged bucket writes nothing. A deletion
  only closes the current row. Everything is written in the transaction that saves the
  version, in `runValidation` ([Workflow.hs:589](src/RPKI/Workflow.hs#L589)), never
  during the run.
- **The content hash** is SHA-256 of the serialised bucket with `totalTimeMs` zeroed
  and without `validatedBy`. `validatedBy` is the version, which comes from
  `valid_from` when the row is read. All collections are maps or sets, so serialisation
  is deterministic. The `vrps` list from the builder becomes `Roas`, a map keyed by
  object.
- **Pruning:** `deleteOldestVersionsIfNeeded` computes the cut-off version as today,
  then also deletes `ca_buckets` rows with `valid_to <= cutoff`.
- **`validation_outcomes`** keeps the common rows and one row per TA per run. It loses
  the payload columns (`roas`, `spls`, `aspa`, `bgps`, `gbrs`). The per-TA
  `validations` and `metrics` become the TA-level state plus the aggregate of the TA's
  current buckets. The worker computes that aggregate from `state` for the TAs the run
  touched, so the HTTP and UI readers don't change.
- **Database version:** bump `currentDatabaseVersion` to the next free number, with no
  migration.

### 3.6 Reassembling the payload set

The main process keeps a `BucketIndex` in memory. Per TA, it maps SKI to the bucket's
payloads, publication points, pending flag and next change.

- **After each run,** including a failed one: read the changes since the version the
  index last applied (§3.5, §3.7 C2), apply them and note which TAs changed.
- **Per changed TA:**
  - rebuild `Vrps` with `toVrps` over the `mconcat` of its buckets' `Roas`;
  - rebuild ASPAs, BGPsec, SPLs and GBRs as set unions;
  - build `RtrPayloads` with `mkRtrPayloads`;
  - continue through `completeVersion`, SLURM and the prefix index as today.
- **`Roas` is a disjoint union:** it is keyed by ROA object key, and an object sits
  under one manifest. For an object listed under two manifests (`multiLocationKeys`),
  the first one wins.
- **VRPs** from several ROAs or TAs are deduplicated by `toUniqueVrps`, as today.
  `evalDiffs` stays. A reference-counted VRP index that produces RTR diffs directly is a
  Phase 5 option.
- **Unique VRP counts** move from the worker
  (`addUniqueVrpCountsToMetrics`, [Workflow.hs:632](src/RPKI/Workflow.hs#L632)) to the
  main process, which already computes `uniqueVrps`. It writes them with the common
  validations, as it does for SLURM problems.
- **The per-TA `TaValidationResult` is derived from the index** (done in Phase 3,
  to cut the fixed cost of partial runs): the union of fetcheables and rsync
  publication points, the number of pending CAs, and the earliest next change, plus
  what the worker found outside any bucket. The worker doesn't need the whole TA to
  report it.
- **At start-up** (`loadStoredAppState`), the index is loaded from the current rows:
  about 56k small blobs, the same row count the leaf-payload cache reads within its
  1.4 s full run.
- **HTTP and one-off output** read a version with the SQL in §3.5. The function
  signatures in `Database.hs` don't change.

### 3.7 Crash and failure consistency

A process can be killed at any point: the whole validator, or only the validation
worker. This section says what is on disk afterwards and what keeps buckets correct.

**What a kill leaves behind.**

| What | Written | After a kill |
|---|---|---|
| Buckets, deletions, `ca_claimants`, per-TA rows, pruning, `ta_sync` | One transaction per version, at the end of `runValidation` ([Workflow.hs:600](src/RPKI/Workflow.hs#L600)) | Exactly what the last committed version left; never half a run |
| Manifest shortcuts | During the run, by `storeShortcuts`, up to 1,000 operations per transaction ([Shortcuts.hs:302](src/RPKI/Validation/TopDown/Shortcuts.hs#L302)); the writer finishes before the version transaction (`waitBoth`, [TopDown.hs:165](src/RPKI/Validation/TopDown.hs#L165)) | Possibly ahead of the buckets, never behind |
| `validated_by_version` marks | During the run, `applyValidationSideEffects` | Possibly missing; only affects cache cleanup |
| Fetched objects | By the fetcher, before it asks for revalidation | Present |
| Revalidation requests and their scopes; `BucketIndex` | Memory only | Lost |

The database is SQLite in WAL mode with `synchronous = NORMAL`
([SQLite.hs:328](src/RPKI/Store/SQLite.hs#L328)). A killed process loses no committed
transaction. A power loss can also drop the last few commits. Because the WAL loses only
the newest commits, in order, the result is one of the same states.

**The hazard: a change absorbed by a shortcut.** Shortcuts are written during the run,
but fetch triggers compare a new manifest with the shortcut (`manifestVerdict`,
[Revalidation.hs:73](src/RPKI/Workflow/Revalidation.hs#L73)). For example:

1. A fetch brings CA X a new manifest M2 and asks for `SomeCas {X}`.
2. The worker resumes X and commits the shortcut "X → M2". Then it is killed.
3. On disk, X's bucket is still from M1 and the request is gone.
4. Nothing asks for X again:
   - the RRDP serial is past those objects, so they aren't fetched again;
   - a later fetch of the repository gets `SameAsShortcut` for X.
5. A partial run skips X, which isn't dirty, so X's bucket stays stale until the next
   full pass.

A full pass reads shortcuts only as a cache and recomputes every bucket, so it repairs
this. The rules below make sure such a full pass happens, and keep the main process's
index and concurrent writers in line with the table.

**C1. A TA whose run didn't commit is unsynced. An unsynced TA is validated only as
`WholeTa`.**
- **At start-up,** every TA is unsynced. This is why "the first run after start-up" is
  in the never-partial list (§3.4). The first run already validates every TA that has a
  cached certificate ([Workflow.hs:207](src/RPKI/Workflow.hs#L207)).
- **A failed worker:** the retry of its TAs (`again`,
  [Workflow.hs:171](src/RPKI/Workflow.hs#L171)) asks for `WholeTa`.
- **A TA that timed out,** if its buckets are kept (open decision 2).
- **A TA refused by C3.**
- **Implementation:** the main process keeps `unsynced :: TVar (Set TaName)`. Adding a
  TA requests `WholeTa` for it, and the TA leaves the set when a `WholeTa` run for it
  commits.
- Open decision 6 makes this rule unnecessary after start-up.

**C2. The index catches up from the last version it applied, not from the latest
run.**
- The worker can commit version V and die before replying, either from a crash or
  because the main process killed it at the end of its lifetime. The main process then
  reports "Validator process failed" ([Workflow.hs:369](src/RPKI/Workflow.hs#L369)) and
  never applies V. If it read only the changes of the next version, its index would
  silently miss V until a restart.
- The `BucketIndex` therefore keeps the version A it reflects. After every run, whether
  it succeeded or failed, it reads, in one read transaction:
  - current rows with `valid_from > A`, which are added or replaced;
  - the keys of rows with `valid_to > A` that have no current row, which are removed;
  - the new A: the highest version in `ta_sync`.
- If A is older than the oldest version kept by pruning, the closed rows may be gone,
  so the index reloads all current rows. Start-up is the same case with no A.
- The start-up load and the first run's catch-up are serialised by one lock, because
  `loadStoredAppState` runs concurrently with the first validation
  ([Workflow.hs:126](src/RPKI/Workflow.hs#L126)).

**C3. Each TA's version write is a compare-and-set.**
- A run decides what to write by comparing with the current rows it read at its start.
  If something else wrote that TA's buckets in between, the run's diff is against a
  stale base. It could write nothing for a bucket that has changed, or close a row it
  never saw. Two writers are possible:
  - a worker orphaned by a killed main process, which notices only on its next check,
    every 0.5 s ([Worker.hs:417](src/RPKI/Worker.hs#L417));
  - later, the in-process small runs of Phase 5.5 alongside a worker.
- A small table records each TA's head:

  ```sql
  CREATE TABLE IF NOT EXISTS ta_sync (
      ta_name TEXT    NOT NULL PRIMARY KEY,
      version INTEGER NOT NULL    -- the last version that wrote this TA's buckets
  );
  ```

- The run reads each TA's head B in the same read transaction as the bucket metadata
  and content hashes.
- Before writing anything, the version transaction checks every TA it is about to
  write. A TA whose head is no longer B, or whose B is not below V, is left out of the
  write, logged and marked unsynced (C1). The other TAs commit, and each one's head
  becomes V.
- **World versions must increase.** `newWorldVersion`
  ([AppState.hs:240](src/RPKI/AppState.hs#L240)) is the wall clock. A clock that steps
  back after a reboot would produce a V below existing `valid_from` values, which
  breaks the interval queries of §3.5. It becomes `max(now, last + 1)`, with `last`
  loaded from the database at start-up. The `B < V` check is then only a safety net.

**C4. Shortcuts are a cache, never a record of what has been validated.** Only a
committed bucket says what a CA's current result is built from. Every rule above
follows from this: whatever compares new objects with something has to compare with
the bucket, or else hand an affected TA to a full pass (C1).

## 4. Phases

Each phase can be merged on its own and is verified before the next one starts. Test
runs go in `~/tmp/rpki/<branch>`. Long runs use `+RTS -M`.

### Phase 0 — Baseline

Benchmark B0 in §7, on the machine where the later phases will be measured:
- a live master instance for 24 h, measured with `perf/per-ca/worker-cpu.py`;
- the breakdown of the fixed cost of a validation worker (§7.3);
- bytes written per version (the size of the `validation_outcomes` rows);
- how often a fetch decision is `ManyManifests`, or `newObjects` without a manifest to
  explain it.

Fill in the B0 column of §7.5. Later phases compare against it.

### Phase 1 — Buckets from full validation, no behaviour change

Code:
- **New module `RPKI.Validation.TopDown.Bucket`:** `CaEntry`, `CaBucket`,
  `BucketBuilder` and `withCaBucket` (R1–R4).
- **[Context.hs](src/RPKI/Validation/TopDown/Context.hs):**
  - `TopDownContext` gets a `bucket :: BucketBuilder`, swapped in by `withCaBucket`.
  - `acceptLeaf` and `rememberNotValidAfter` write to it.
  - `AllTasTopDownContext` collects finished buckets in an `IORef [CaBucket]`.
- **[TopDown.hs](src/RPKI/Validation/TopDown.hs):**
  - wrap `validateCa`;
  - record the claim in `validateChildrenOf`;
  - record the manifest and CRL keys in `validateManifests`;
  - record publication points and the pending flag in `validateCaNoLimitChecks`;
  - pass the entry-scope issues to `entryFor` in `validCaChild` (R3);
  - `validateTA` returns the TA-level state, and `TopDownResult` gets
    `buckets :: [CaBucket]`.
- **Workflow:** `runValidation` derives each TA's `Payloads` and `ValidationState` from
  the buckets (R6) and saves them as today.
- **Database:** add `ca_buckets` and `ca_claimants` (claimants stay unused until
  Phase 3), plus `saveBuckets :: Tx 'RW -> WorldVersion -> [CaBucket] -> [BucketKey] -> m ()`
  and `getCurrentBucketHashes`. Bump the database version.
- **Consistency (§3.7):** add `ta_sync`. `getCurrentBucketHashes` returns each TA's head
  B, read in the same transaction, and `saveBuckets` does the compare-and-set of C3.
  `newWorldVersion` becomes monotonic.
- **Bench:** [ValidateTAsBench.hs](perf/ValidateTAsBench.hs) saves buckets with
  `saveBuckets` between rounds, and `--dump` adds a sorted per-bucket file with each
  key, hash, payload count and issue count.

Tests:
- **TopDownSpec:** a CA's leaves land in its own bucket and not in its parent's; a lost
  claim folds into the parent; a pending CA folds into the parent; and the troubled
  entry of a CA child with an entry-scope issue is the same as before (R3).
- **DatabaseSpec:**
  - version view, change set, pruning, and no new row for an unchanged hash;
  - two saves from the same head B: the second one is refused for that TA, and the
    other TAs in it commit;
  - a version not above the head is refused;
  - `newWorldVersion` with the clock behind the last version returns `last + 1`.

Verification:
- `perf/topdown-diff.sh` with master as the base binary, in all scenarios: the per-TA
  dumps (payloads, issues, metrics, used objects, shortcuts) show no differences.
- Two rounds over an unchanged cache: the second writes 0 bucket rows.

### Phase 2 — Payloads are read from buckets

- Drop the payload columns from `validation_outcomes`. `saveValidationVersion` stops
  writing them. Bump the database version.
- Reimplement `getVrps`, `getVrpsForTA`, `getRoas`, `getAspas`, `getSpls`, `getBgps`,
  `getGbrs` and `getRtrPayloads` on `ca_buckets` for a version
  ([Database.hs:1046](src/RPKI/Store/Database.hs#L1046)).
- Add `BucketIndex` to the main process:
  - `reReadAndUpdatePayloads` ([Workflow.hs:403](src/RPKI/Workflow.hs#L403)) applies the
    changes since the index's version A and rebuilds `RtrPayloads` for the changed TAs
    (§3.7, C2);
  - it is also called after a failed run, because the worker may have committed before
    it died;
  - `loadStoredAppState` loads the index, under the same lock.
- Tests for the catch-up:
  - applying V1, skipping V2 and applying V3 gives the same index as loading the current
    rows;
  - with A older than the pruning cut-off, the index reloads all current rows.
- Move the unique VRP counts to the main process (§3.6).
- `outputVrps` and the HTTP endpoints keep working through the new `Database.hs`
  functions.

Verification:
- Over the same cache, the master build and the new build produce identical
  `/api/vrps.csv`, `/api/aspa` and `/api/bgpsec` output, and identical RTR PDUs
  (RtrSpec, plus a live check with an RTR client).
- The Phase 0 numbers: bytes per version and the main process's re-read time should
  drop by roughly the size of the unchanged TAs.

### Phase 3 — Partial validation in the worker

This phase is driven only from the bench and tests; nothing in the workflow calls it
yet.

- `validateMultipleTAs` takes `Map TaName RevalidationScope`.
- The `SomeCas` path follows §3.4: loading bucket metadata, resolving dirty keys,
  resuming, skipping clean children, escalating, deleting, and claims with follow-ups.
- Add the database functions `getBucketMeta`, `issuersOfSki` and `descendantsOf`
  (recursive CTE over `parent_ski`). `ca_claimants` writes go into `saveBuckets`.
- Full passes switch to the "existing owner wins" rule (§3.3).
- Bench: `--dirty=FILE` reads SKIs from a file; `--dirty=random:K` picks K random
  current buckets; `--dirty=due` uses the buckets with `next_change <= now`. These
  drive benchmark B3 (§7.3).

Tests:
- With nothing dirty, the result has no buckets and no deletions.
- A changed leaf changes one bucket.
- A child CA removed from the manifest deletes its whole subtree.
- A parent with fewer resources (reconsidered RFC) makes the affected children dirty
  and leaves the others alone.
- An expired CA certificate escalates to its parent.
- A claimant takes over when the existing owner's bucket is deleted.
- **A kill between the shortcuts and the version (§3.7).** A test hook, and the bench
  option `--die-before-save`, stop after `validateMultipleTAs` returns and before
  `runValidation` opens its transaction. After that:
  - the buckets equal those before the killed run;
  - a partial run with an empty dirty set leaves the changed CA stale, which documents
    the hazard;
  - a `WholeTa` run equals a clean full pass.

For multi-CA trees with real signatures, `ConfirmedCaSpec` and `Fixtures.hs` on
`single-path-to-ta` may be reusable (check).

Verification: new scenarios in `perf/topdown-diff.sh`. The criterion is that a partial
run followed by dumping the current buckets equals a full pass over the same cache:

| Scenario | Partial run |
|---|---|
| `partial-noop` | Random 1,000 SKIs dirty, nothing changed: no rows written. |
| `partial-lost-mfts` | The `lost-mfts` change, with those CAs dirty. |
| `partial-later` | 12 hours later, `--dirty=due`. |
| `partial-removed` | Delete the shortcut entries of 20 CA children from their parents' manifests, with the parents dirty. |
| `partial-killed` | The `partial-lost-mfts` run with `--die-before-save`, then `WholeTa`. |

Timing: a partial run of 1–10 CAs in milliseconds, apart from start-up.

### Phase 4 — Per-CA triggers in the workflow

- **Fetch updates:** `FetchUpdates.newObjects :: Bool` becomes
  `newObjectAkis :: Maybe (Set AKI)`, with `Nothing` when there are more than a cap.
  - Certificates take their AKI from `certificates.aki`.
  - Signed objects take the AKI of their EE certificate, decoded from `objects.data`.
  - A manifest that was waiting for its objects is then handled too: its objects carry
    its AKI.
- **[Fetcher.hs:404](src/RPKI/Workflow/Fetcher.hs#L404) `revalidateFor`:** the dirty
  keys are the AKIs of manifests with the `Revalidate` verdict plus `newObjectAkis`.
  - `ManyManifests` or a capped `newObjectAkis` falls back to `WholeTa` for the
    repository's TAs, as today.
  - A key can be in several TAs: one query on the `ca_buckets_current` index.
- **[Shared.hs](src/RPKI/Workflow/Shared.hs):**
  - `tasToValidate :: TVar (Map TaName RevalidationScope)`;
  - `requestRevalidation` takes the map;
  - `nextValidation` keeps `Periodic` per TA, which means `WholeTa`;
  - **only a committed `WholeTa` run moves a TA's `Periodic` moment.** Today every
    validation of a TA replaces it (`dueAfterValidation`,
    [Shared.hs:111](src/RPKI/Workflow/Shared.hs#L111), applied at
    [Workflow.hs:375](src/RPKI/Workflow.hs#L375)). RIPE and ARIN are validated 13–15
    times an hour, so their periodic pass almost never comes due. If partial runs kept
    replacing the moment, busy TAs would never get a full pass. That would break the
    safety net and, until Phase 5.1, cache cleanup. A partial run updates only
    `ValidityChange`;
  - validity changes come from the index: the main process keeps a priority set of
    `(next_change, TA, SKI)` and requests `SomeCas` for due buckets.
- **Worker:** `ValidationParams` carries the scopes. `TaValidationResult` is derived in
  the main process from the index (§3.6).
- **TA-wide limits:** after applying a version, the main process checks the totals of
  object counts and repositories per TA. If one is over, it skips `adjustFetchers` for
  that TA and requests `WholeTa`.
- **Timeouts and failures:** see open decision 2. Either way, a TA whose run didn't
  commit joins `unsynced` (§3.7, C1). The `again` retry
  ([Workflow.hs:171](src/RPKI/Workflow.hs#L171)) asks for `WholeTa`.
- **Kill test:** on a live instance, `kill -9` the worker in the middle of a partial run,
  and separately the main process. After the next run, the dumped buckets equal a full
  pass over the same cache.
- **Safety net:** a full pass logs and counts the buckets whose content it changed
  (`fullPassChangedBuckets`). That count should stay near zero; anything else points to
  a missing trigger.
- **Off switch:** `--no-partial-validation` makes every run `WholeTa` while keeping the
  buckets. It is the first thing to try when partial runs are suspected. It may stay
  the default until the 24 h comparison has passed.

Verification:
- A live instance alongside master on the same machine, for at least 24 h:
  - VRP/ASPA/BGPsec output compared with master every hour; differences must come only
    from fetch timing;
  - `fullPassChangedBuckets` stays near zero;
  - benchmark B4 (§7): CPU per hour compared with B0.

**Done 2026-12-03** (commits `e64f9d71..f690e2fc`, report in
`PER-CA-REVALIDATION-CHANGES.md`). As planned, except:
- `fullPassChangedBuckets` is `rpki_prover_full_validation_unasked_changes`. It counts
  the buckets whose payloads, issues or publication points a whole run changed that no
  change in the log or validity change asked for. A whole run also rebuilds hundreds of
  buckets from re-issued manifests with the same objects (decision 6 doesn't make their
  CAs dirty), or with CAs entered from their shortcut a run after the parent's new
  manifest; those are logged apart, they converge when the bucket is due.
- It found a missing trigger on the first day: a re-issued manifest or CRL with the
  digest of the bucket's now makes the CA dirty when its bucket has issues, which may be
  about the one replaced (a CA had fallen back from a manifest with a smaller number).
- The validity changes come from the index per TA and from `getDueBuckets` in the
  worker, not from a priority set in the main process.
- `--no-partial-validation` is not the default yet; the maintainer decides.

### Phase 5 — Cleanup, longer intervals, follow-ups

These are ordered by value. Each one is optional.

1. **Cache cleanup by liveness.** `deleteStaleContent`
   ([Database.hs:1541](src/RPKI/Store/Database.hs#L1541)) treats as live the objects of
   the current buckets: certificate, manifest and CRL keys, plus their children in the
   shortcut tables. Until then, the full pass has to run more often than
   `shortLivedCacheLifeTime` (24 h). Otherwise the manifests of untouched CAs are
   deleted, which is the `lost-mfts` scenario.
   - **Deferred, 2026-12-03, by the maintainer.** Whole runs mark every object they
     use, so an interval of an hour is far inside the 24 h. Cleanup by liveness is
     needed only for intervals near a day; it would also save the ~0.5 s of marking per
     whole run.
2. **A longer full-pass interval,** e.g. 1 h, once cleanup by liveness is in and
   `fullPassChangedBuckets` has stayed near zero.
   - **Done 2026-12-03** (`51c7e7a7`): `--whole-validation-interval`, 1 hour by default
     and only with partial validation; `--revalidation-interval` stays 15 minutes for
     the rest. The safety net's reports in B4 turned out to be issue paths, fixed first
     (decision 7). B5 runs from 2026-12-03 18:35 UTC.
3. **Leaf payloads from buckets during a full pass.** When a CA's current bucket was
   built from the same manifest and nothing in it has expired, the full pass takes its
   leaves from the bucket. This replaces `mft_leaf_payloads` on `simple-payload-cache`.
4. **Reference-counted VRP index:** RTR diffs straight from bucket changes, instead of
   `evalDiffs` over full sets.
5. **Small runs in process:** with 1–3 dirty CAs, starting the worker process dominates
   the cost.
6. **Chunking very large buckets** by object-key hash, if the large CAs start changing
   often.

## 5. Open decisions

1. **The claim rule (§3.3).** The existing owner wins, in full passes too. This is
   deterministic, but differs from master's "first one there" when two certificates in
   one TA share a SKI. Recommended.
   - **Decided 2026-12-01: as recommended,** with `ca_claimants` and follow-up rounds.
   - Found in Phase 3: a CA whose parent replaces its certificate with a new one of
     the same key loses the key to the stored owner at first, and gets it in a
     follow-up round. The buckets are master's, at the cost of validating the
     parent once more.
2. **A TA that times out or fails.** Today it gets empty payloads for that version
   (`fromValidations` in `validateTA` and `timedOut`).
   - With buckets, a timeout could instead keep the previous buckets. That means
     writing nothing for the TA and logging the error.
   - A TA certificate failure would still delete all the TA's buckets.
   - Recommended: keep the buckets on a timeout, delete on a certificate failure.
   - A kept TA is unsynced (§3.7, C1): its run may have advanced shortcuts.
   - **Decided 2026-12-01, for Phase 2: as recommended.** A TA whose validation fails
     (its certificate or its root CA) saves no buckets, so all of them are deleted;
     a TA that times out writes nothing and keeps them.
3. **Revocation through the CRL alone.** `manifestContentDigest`
   ([Util.hs:56](src/RPKI/Util.hs#L56)) skips CRL entries. A new manifest whose CRL
   revokes a CA that is still listed is therefore `SameAsShortcut`. Today the 15 min
   full pass catches it. Before lengthening the full-pass interval (Phase 5.2), make
   such a manifest `Revalidate` for its AKI.
   - **Decided 2026-12-01: the CRL digest in the bucket.** Done in Phase 3: buckets
     and CRL shortcuts keep a digest of the revoked serials, the change log keeps it
     for every new CRL, and a CRL with another one makes its CA dirty.
4. **Branch order.** `simple-payload-cache` can be merged before or after Phase 1. If
   it is merged first, Phase 1 leaves `mft_leaf_payloads` alone and Phase 5.3 replaces
   it.
5. **Where per-TA metrics are aggregated.** In the worker, from the `state` blobs of
   the TAs a run touches (this plan), or as numeric per-bucket columns summed in SQL.
   Switch only if Phase 1 measurements show the blob aggregation is slow for RIPE.
   - Decided 2026-12-01: in the worker, from the blobs.
   - **Revisited 2026-12-02,** after B3 showed it was most of the fixed cost of a
     partial run, when the maintainer asked to cut that cost first: nothing
     aggregates in the worker anymore. A TA's row in `validation_outcomes` has what
     isn't in its buckets (R5); the readers of a version add the issues and metrics
     of its buckets (R6). The main process keeps counted totals of the TAs'
     publication points, pending CAs and Prometheus counts in its index.
6. **The worker reads the dirty keys from the database, instead of the fetcher pushing
   them.**
   - **As written,** Phase 4 has the fetcher decide what changed. It compares new
     manifests with shortcuts and pushes the AKIs to the main process, in memory. C1
     (§3.7) exists to make up for exactly that.
   - **The alternative** is an append-only change log. `insertPreparedObject`
     ([Database.hs:411](src/RPKI/Store/Database.hs#L411)) writes it in the fetch's own
     transaction, both when it inserts an object and when it upgrades an unparsed copy
     to a parsed one:

     ```sql
     CREATE TABLE IF NOT EXISTS object_changes (
         seq INTEGER PRIMARY KEY AUTOINCREMENT,
         aki BLOB    NOT NULL   -- the issuer's key: certificates, CRLs, signed objects' EE certificates
     );
     -- ta_sync (§3.7) gains: seen_seq INTEGER NOT NULL
     --   changes up to here are reflected in the TA's buckets
     ```

   - **How the worker uses it:**
     - It reads H = `max(seq)` at its start.
     - A TA's dirty keys are:
       - the AKIs in `(seen_seq, H]`, mapped to the TA as in §3.4, step 2;
       - its buckets with `next_change <= now`;
       - the claimant follow-ups.
     - The version transaction sets `seen_seq = H` together with the head (C3), and
       deletes log rows below the lowest `seen_seq`.
   - **New manifests are compared with the bucket, not the shortcut.**
     - The bucket gets an `mft_digest` column: the `manifestContentDigest` of the
       manifest it was built from.
     - A new manifest with the same digest doesn't make its CA dirty, as long as the
       bucket's manifest is still valid.
     - The fetcher's own decision whether to wake the validator can use the same
       comparison.
   - **Why a new table:**
     - `objects.world_version` doesn't work. It is the fetch's version, taken when
       the fetch starts ([Fetcher.hs:145](src/RPKI/Workflow/Fetcher.hs#L145)). A long
       fetch, such as an ARIN RRDP download that takes minutes, commits after shorter
       fetches that started later. "Objects since the last validation's version" would
       then skip its objects for good.
     - `object_key` doesn't work either. An `INTEGER PRIMARY KEY` without
       `AUTOINCREMENT` reuses the largest key once that row is deleted, and the
       unparsed-to-parsed upgrade keeps the key.
     - `AUTOINCREMENT` values are assigned under SQLite's single write lock, so they
       increase in commit order. A row committed after the worker read H has a `seq`
       above H.
   - **Effects:**
     - **Failed runs are retried safely.** A failed or timed-out run leaves `seen_seq`
       where it was, so the next run sees the same changes again. A TA's dirty set only
       grows until its run commits. The descent from the dirty keys depends only on
       the buckets, which didn't change, so a retry reaches every CA the failed run
       touched.
     - **C1 is needed only at start-up,** where the configuration or the binary may
       have changed.
     - **A changed TA certificate is detected from the database:** the cert_key of the
       TA's root bucket differs from `trust_anchors.ta_cert_key`, so the TA gets
       `WholeTa`.
     - **Phase 4 gets simpler.** It no longer needs `newObjectAkis` in `FetchUpdates`
       or a scope map in the main process. `tasToValidate` stays a `Set TaName`, plus a
       `WholeTa` flag.
     - **Open decision 3 gets a natural fix.** The bucket stores a digest of its CRL's
       revoked serials, and a new CRL with a different set makes its CA dirty.
   - **Costs:**
     - One small row per stored object, written in the fetch transaction. A cold start
       writes one per object, and the first committed version prunes them.
     - `prepareObject` has to extract the AKI of every object type, not only
       certificates and manifests.
     - A cap, like `manifestUpdatesCap`, above which the TA gets `WholeTa`.
   - **Test:** with a failed run in between, the run after it gives the same buckets
     as a clean full pass, without C1.
   - **Recommended: yes.** The worker side goes into Phase 3, where the bench gets
     `--dirty=log`. The fetcher side replaces the `newObjectAkis` part of Phase 4.
   - **Decided 2026-12-01: as recommended.** Done in Phase 3, both sides: every
     `insertPreparedObject` logs, so Phase 4's fetchers need no change for it. The
     log row also has the digest, so that the comparison with the bucket needs no
     other read. A TA with more than 50,000 changes is validated whole.
7. **Issue paths under shortcut manifests. Decided 2026-12-01: stable paths.**
   - Found in Phase 1. `collectPayloads` validated the children of a manifest
     shortcut under `ObjectFocus` of the manifest's object key. Every CA's entry
     scope, and every issue path, therefore contained the keys of all its ancestors'
     manifests, and a new manifest of a hub changed the entry of every CA under it.
   - Measured on two copies of the master cache 43 minutes apart: 42,089 buckets were
     replaced, and 41,447 of them had changed only `entry`. The RIPE hub gets 1.6 new
     manifests an hour and the biggest APNIC hub 6.4. Phase 3 couldn't skip the
     children of such a hub either, since its skip check compares entries.
   - The decision: the children are collected in the scope of the CA; the manifest's
     focus stays only around the checks of the manifest and its CRL. Issue paths of
     objects under shortcut manifests lose the manifest-key element, an intended
     difference from master in `/api/validations` and the UI. With it, 632 buckets
     changed in the same 43 minutes.
   - The alternatives were leaving the scopes out of the entry and the hash, with
     Phase 3 rebuilding them from the ancestors' buckets, or accepting the churn.
   - **Extended 2026-12-03, after B4.** The full path still differed from the shortcut
     path: a manifest validated in full had its children under its location, and an
     object validated in full was in the path by its location, not its key. After a
     hub's certificate or manifest was re-issued, the issues of 44 LACNIC and 70 RIPE
     buckets flipped one way and back, and a partial run revalidated 3,708 CAs.
     - The manifest's focus is now only around its checks in both paths.
     - The maintainer chose keys everywhere: everything under the TA certificate is in
       the path by its object key. The API shows a key as the same link as a location.

## 6. Risks

- **Issue paths in partial runs.** They depend on resuming under the stored `Scopes`
  (§3.4, step 3). A mismatch shows up as duplicated or missing issues in the UI.
  `partial-*` dump equality catches it.
- **Resource propagation under the reconsidered RFC.** Comparing only the certificate
  key would miss a parent losing resources. The skip check has to compare the whole
  entry.
- **Deletion versus claims in the same run.** Deleting a subtree while one of its keys
  is claimed again elsewhere is where state can go wrong. There are dedicated tests in
  Phase 3.
- **Main-process memory.** The `BucketIndex` holds the same payloads as today's
  `RtrPayloads`, split into about 56k entries. Measure in Phase 2 against Phase 0.
- **Database version numbers** collide across branches (`simple-payload-cache` uses
  70/71, `single-path-to-ta` and `gentle-rrdp` use 70). Pick the number when merging.
- **The savings may be smaller than hoped.** §7.2 shows that the fixed cost of a worker
  run and the full-pass interval set a floor. Partial runs alone remove less than half
  of the validation CPU.

## 7. Benchmarking

### 7.1 Where validation CPU goes today

From the master instance on the Mac, 18–19 Nov 2026: 26.2 h after ARIN's first
validation with VRPs, measured with `perf/per-ca/worker-cpu.py`.

| Worker | Runs per hour | CPU s per hour | Share of worker CPU | Median CPU per run |
|---|---|---|---|---|
| validation | 40.4 | 116 | 56% | 2.9 s |
| rrdp-fetch | 1,242 | 80 | 39% | 53 ms |
| rsync-fetch | 96 | 10 | 5% | 22 ms |

**Validations per TA per hour:** ARIN 15.1, RIPE 13.2, APNIC 9.7, AFRINIC 8.2,
LACNIC 5.9.

Workers that validated a single TA, medians:

| TA | CPU per run | Max RTS heap | The TA's own validation (wall) |
|---|---|---|---|
| ARIN | 3.1 s | 504 MB | 832 ms |
| RIPE | 2.9 s | 472 MB | 684 ms |
| APNIC | 2.1 s | 476 MB | 377 ms |
| LACNIC | 1.4 s | 406 MB | 278 ms |
| AFRINIC | 0.67 s | 359 MB | 54 ms |

AFRINIC's own validation takes 54 ms, yet its worker uses 0.67 s of CPU and 359 MB of
heap. **A validation worker costs about 0.6 s of CPU and 350 MB of heap before it
validates anything.** Below, that cost is called F.

### 7.2 What partial runs can save

A model built from the numbers above:
- F ≈ 0.6 s per worker run.
- Each TA's full-pass cost is its single-TA run minus F: RIPE 2.3 s, ARIN 2.5 s,
  APNIC 1.5 s, LACNIC 0.85 s, AFRINIC 0.07 s, about 7.2 s for all five.
- Today: 40.4 runs × F = 24 s/h, plus validations per hour × per-TA cost = 88 s/h, for
  a total of 112 s/h. The measured figure is 116.

| Stage | Fixed cost | Full passes | Partial work | Total, s/h | Change |
|---|---|---|---|---|---|
| Today | 24 | 88 | – | 112 | – |
| Phase 4: a full pass per TA every 15 min | ~30 | 4 × 7.2 = 29 | ~5 | ~64 | about −43% |
| Phase 5.2: hourly full pass | ~26 | 7.2 | ~5 | ~38 | about −66% |
| Phase 5.2, with F down to 0.2 s | ~9 | 7.2 | ~5 | ~21 | about −81% |

Notes on the model:
- Phase 4's fixed cost includes the periodic runs that don't coincide with a triggered
  run.
- "Partial work" is a guess: about 40 runs an hour, each loading the TA's bucket
  metadata and validating a few CAs, at about 0.1 s each. B3 measures it.

What follows from it:
- **Partial runs alone remove less than half of the validation CPU.** The full pass
  every 15 min and the fixed cost F remain. A large saving also needs a longer full-pass
  interval (Phase 5.2, which needs cleanup by liveness, Phase 5.1) and a lower F.
- **F is about a fifth of today's validation CPU, and the largest item after Phase 4.**
  Reducing F doesn't depend on buckets. If B0 confirms it, F can be reduced on master
  before Phase 1. Candidates:
  - `addUniqueVrpCountsToMetrics` ([Workflow.hs:632](src/RPKI/Workflow.hs#L632)) reads
    the previous version's VRPs of every TA that isn't in the run. It is the likely
    reason an AFRINIC-only worker has a 359 MB heap. Phase 2 moves it to the main
    process.
  - `getPublicationPoints` and `getMultiLocationShortcutChildren` at the start of the
    run.
  - `markAsValidated`, `saveValidationVersion` and `deleteOldestVersionsIfNeeded`.
  - Starting a process of a 150 MB binary.
  - For runs of 1–3 CAs, Phase 5.5 skips the worker process entirely.
- **The Mac's endpoint security slows process start and file operations,** so F may be
  smaller on Linux. Redo B0 there before trusting the model.

### 7.3 The benchmarks

**B0, the baseline (Phase 0, master):**
- **Live, 24 h,** debug log level.
  - `worker-cpu.py LOG FROM TO` gives worker CPU by kind and by TA set.
  - Sample the main process's CPU and RSS every minute (`ps -o time=,rss= -p PID`).
  - Measure bytes written per version: the sum of the blob lengths per version in
    `validation_outcomes`.
- **The breakdown of F.** Time each step of an AFRINIC-only worker:
  - process start up to `runValidation`;
  - `getPublicationPoints` and `getMultiLocationShortcutChildren`;
  - the validation;
  - `applyValidationSideEffects`;
  - `addUniqueVrpCountsToMetrics`;
  - `saveValidationVersion` and `deleteOldestVersionsIfNeeded`;
  - sending the result back.

  Temporary debug timings on a throwaway branch are enough.
- **Offline.** Run `validate-tas-bench` for each TA alone and for all TAs, 3 rounds
  each, over a fixed copy of the cache with `--now`, the way `topdown-diff.sh` does it.
  Record CPU, wall time, allocation and `max_mem_in_use`.

**B1, Phase 1, offline:**
- the cost of building, hashing and saving buckets: the first save (about 56k rows) and
  an unchanged round (0 rows), each relative to the pass;
- a `--save` mode for the bench that also runs the version transaction, so that the
  bench covers what a worker does apart from process start.

**B2, Phase 2, offline and live:**
- bytes written per version;
- the main process's time to apply a version (catch-up and the `RtrPayloads` rebuild),
  compared with today's `Re-read payloads, took`;
- the main process's RSS;
- F without the unique VRP counts.

**B3, Phase 3, offline partial runs over a fixed copy:**
- **Dirty sets:** `--dirty=random:K` for K = 1, 10, 100, 1,000 and 10,000, and
  `--dirty=FILE` with the 10 largest CAs (`bigcas.py`). Record CPU, wall time,
  allocation, CAs visited and rows written, over 3 rounds.
- **The crossover K,** per TA, at which `SomeCas` costs as much as `WholeTa`. The cap of
  §3.4 and Phase 4 goes below it.
- **Replay.**
  - Take the dirty sets per 30 s window from the fetch versions of objects, grouped as
    `churn.py` does.
  - Run one partial run per window, over 24 h of windows, and sum the cost per hour.
  - The cache holds only the newest objects, so this validates today's state with
    yesterday's dirty sets. The cost is realistic; the results aren't historical.

**B4, Phase 4, live A/B for 24 h.** The branch runs next to master on the same host,
with the same TALs and options and its own root. Record:
- `worker-cpu.py` over the same window for both instances;
- the main process's CPU and RSS;
- the size of the database and its WAL;
- runs per hour, split into full and partial;
- `fullPassChangedBuckets`;
- outputs compared every hour;
- optionally, the delay from a fetch storing an object to the first version that
  serves it.

**B5, Phase 5.2, and 5.5 if done:** live A/B again, as B4.

### 7.4 How to measure

- **Machine:** use one machine with nothing else heavy running. Don't compare numbers
  across machines; the Mac numbers above only feed the model.
- **RTS flags:** give both builds the same `+RTS -N`, and every run `+RTS -M`. Check max
  RSS on a short run first.
- **Offline:** use a fixed copy of the cache and `--now`, 3 or more rounds. Report the
  median and p90.
- **Live:**
  - Start both instances from the same stopped cache copy, or both cold with
    `--rrdp-timeout 2700 --rsync-timeout 2700`.
  - Measure only after both have ARIN, that is, the first `Validated TA 'arin'` line
    with VRPs.
  - Use the same FROM..TO window for both logs.
  - The worker lines are logged at debug level.
- **Records:** note the git SHA, database version, cache date, `--now` and options with
  each result. Keep raw outputs in `~/tmp/rpki/<branch>/bench/`.

### 7.5 Results

| | B0, Mac, master, 18–19 Nov | B0, Linux, master, 30 Nov–1 Dec | Phase 2 | Phase 4 (B4, first 12½ h) | Phase 5.2 |
|---|---|---|---|---|---|
| Validation CPU, s/h | 116 | 209 | not comparable, depends on the run mix (see the Phase 2 report) | 90 (master in the same window: 216) | B5 running |
| Validation runs/h | 40.4 | 49.1 | | 48.3: 3.9 whole, 44.4 partial | |
| Single-TA run CPU, RIPE / ARIN | 2.9 s / 3.1 s | 4.5 s / 4.2 s | 5.0 s / 4.6 s (master in the same window: 4.4 s / 4.3 s) | a partial run 187 ms median, a whole run of all TAs 15.5 s | |
| Fixed cost per worker run (F) | ~0.6 s | ~0.6 s wall, ~1.0 s CPU (see below) | the version transaction 302–450 ms → 2–22 ms; AFRINIC-only worker 895 ms CPU, 492 ms wall | | |
| Worker max heap, RIPE-only run | 472 MB | 469 MB | 472 MB | | |
| Main process CPU, s/h | | 30.5 (9.6-day average) | 23.5 (master in the same window: 36.1) | 33.2 (master: 37.5) | |
| Main process RSS | | 425 MB | 373 MB (master: median 344, 292–430) | median 313 MB (master: 353) | |
| Bytes written per version | `roas` alone: RIPE 2.6 MB, ARIN 3.4 MB, APNIC 2.0 MB | `roas` alone: RIPE 2.4 MB, ARIN 2.7 MB, APNIC 1.85 MB, LACNIC 0.5 MB, AFRINIC 0.26 MB | median 0.09 MB, p90 0.88 MB (master: 2.45 / 5.18 MB) | | |
| Main process time to apply a version | | 340–440 ms (`Re-read payloads`) | median 273 ms, p90 380 (master: 390 / 437) | index catch-up 0 ms (p90 3), publishing 111 ms, the main page 248 ms | |

How the Linux B0 was measured (2026-12-01):
- **Live:** the long-running instance in `~/tmp/rpki/master` (0.11.1, one PR before
  `a8ffe373`, started 21 Nov, `--cpu-count 8`), `worker-cpu.py` over 30 Nov 14:00 to
  1 Dec 14:00 UTC. Other instances ran on the same 16-thread Ryzen 7 3700X, so expect
  noise. Main process CPU is utime+stime over its 9.6 days; RSS is a sample.
- **F, from the worker's own log lines,** medians of 154 AFRINIC-only workers (771 ms
  wall, 1,115 ms CPU): spawn 6 ms, before validation (publication points,
  multi-location keys, TA certificate) 101 ms, AFRINIC's validation 90 ms,
  `markAsValidated` 259 ms, the version transaction with the unique VRP counts 315 ms,
  the reply 41 ms. The same fixed steps take 100, 260–400, 315–440 and 40–150 ms in
  the other single-TA workers. The Mac model's F of 0.6 s CPU understates Linux, where
  workers run with `-N8 -A24m` and parallel GC.
- **Fetch decisions** over the same 24 h: 1,007 fetches asked for revalidation, 2,880
  didn't. Of the 1,007, 981 had manifests with the `Revalidate` verdict (835 of them
  with other new objects too), 25 were `ManyManifests` and 1 had new objects without a
  manifest to explain them.
- **Offline,** `validate-tas-bench` over a copy of the master cache of 1 Dec 14:11
  (`~/tmp/rpki/per-ca-validation/bench`), `--now` fixed, `+RTS -N8`, medians of rounds
  2–3 of 3 repetitions: all TAs 2.45 s wall / 12.7 s CPU, RIPE 1.09 s / 4.4 s, ARIN
  1.24 s / 4.4 s, APNIC 0.86 s / 3.2 s, AFRINIC 0.51 s / 1.1 s.

B3, Phase 3, offline (2026-12-02, `3900ef92` and `f959fd6e`, database version 74):
- **Setup:** the master cache of 1 Dec 14:11 relabelled to 74, shortcuts wiped, three
  full runs to converge (`~/tmp/rpki/per-ca-validation/b3/base`), `--now` fixed,
  `--reconsidered`, the bench's default `-N16` and `-M8g`. Medians of 3 rounds of
  `validateMultipleTAs` (with `applyValidationSideEffects`), without process start
  and without reading the buckets, which is given apart.

  | Run | Buckets validated | Read the buckets | Wall | CPU | GC CPU | Allocated |
  |---|---|---|---|---|---|---|
  | whole, all TAs | 56,575 | 197 ms | 3.10 s | 24.3 s | 4.8 s | 13.4 GB |
  | `random:1` | 1 | 367 ms | 0.66 s | 1.76 s | 1.07 s | 0.90 GB |
  | `random:10` | 10 | 394 ms | 0.75 s | 1.95 s | 1.16 s | 0.93 GB |
  | `random:100` | 101 | 362 ms | 0.69 s | 1.84 s | 1.06 s | 0.96 GB |
  | `random:1000` | 1,001 | 384 ms | 0.74 s | 2.45 s | 1.30 s | 1.15 GB |
  | `random:10000` | 10,087 | 406 ms | 1.51 s | 9.81 s | 2.20 s | 6.05 GB |
  | the 10 CAs with most leaves | 10 | 286 ms | 1.07 s | 4.70 s | 2.11 s | 2.17 GB |

- **Crossover,** one TA at a time: RIPE whole 8.1 s CPU, `random:1000` 1.8 s,
  `random:3000` 4.4 s, `random:10000` 6.1 s; APNIC whole 5.4 s, 1.6, 3.4 and 5.6 s.
  A partial run costs as much as a whole one at about two thirds of a TA's CAs
  dirty, spread at random. Every run validated every dirty CA.
- **Replay:** 30 s windows of the CAs with new certificates, ROAs, ASPAs, GBRs or
  BGPsec certificates (`churn.py`'s grouping) over the cache's 230 h: 15.3 windows
  an hour have changes, a median of 1 CA each, p90 2, at most 2,902. 122 windows
  spread over the 230 h, one partial round each: median 0.71 s wall and 2.15 s CPU
  (p90 2.48 s), plus 0.31 s to read the buckets. Nothing was written: the cache
  holds the newest objects only.
- **The fixed cost** of a partial run is all of it for up to ~1,000 CAs:
  - reading the entries, states and publication points of all 56k buckets,
    ~370 ms;
  - decision 5's aggregation, the TA's validations and publication points from the
    states of the buckets the run didn't touch: 0.65 s CPU, 0.22 s wall and 444 MB
    of the 900 MB allocated, measured by leaving it out;
  - `markAsValidated`, ~270 ms, as in a full run (B0's F);
  - GC, ~60% of the CPU, over the ~230 MB of stored buckets.

B3 after cutting the fixed cost (2026-12-02, `a2f37a2e`, database version 76, the
same base rebuilt at 76): a run of 1–100 random CAs 0.15–0.16 s wall and 0.15–0.21 s
CPU; 1,000 CAs 0.62 s CPU; 10,000 unchanged at ~10 s; whole runs unchanged at 24 s.
The replay's median window 0.155 s wall and 0.161 s CPU, the 122 windows 50 s CPU
instead of 280 s, and reading the buckets 0–1 ms. Details in the change report.

Proposed targets, for the maintainer to confirm:
- **Phases 1 and 2:** validation CPU no more than 5% above B0, and unchanged rounds
  write no bucket rows.
- **Phase 4:**
  - validation CPU at most 60% of B0;
  - the main process's added CPU smaller than a tenth of what the workers save;
  - main process RSS at most B0 + 20%.
- **Phase 5.2 with a lower F:** validation CPU at most 25% of B0.

## 8. Change report

The maintainer didn't write this code, and has to understand it as well as their own.
So each phase delivers a report next to its code, and the code is written so that the
report stays short.

### 8.1 How the code is written

- **Change existing functions in place.** No parallel copies of validation paths, no
  renames or reformatting of untouched code, and no refactoring beyond what a rule in
  this plan needs.
- **Follow the style of the module being changed:** effectful validators, the existing
  names, and comments that say why rather than what.
- **Name the rule at the place that enforces it:** every new invariant gets a comment
  naming its rule (R1–R6, C1–C4, a §3.4 step).
- **Small commits.** Each one builds and passes the tests, and its message says which
  rule or step it implements. Behavioural changes and mechanical ones (a parameter
  threaded through) go in separate commits.
- **A size budget per phase.** The numbers below are estimates. If a phase goes over by
  more than half, its report explains why.

| Phase | Production code, lines | Tests | Bench and scripts |
|---|---|---|---|
| 1 | ~650: new `Bucket` module ~250, TopDown and Context ~150, Database ~200, Workflow and versions ~50 | ~300 | ~80 |
| 2 | ~550 added, ~200 removed (payload readers, unique VRP counts in the worker) | ~250 | – |
| 3 | ~600: partial path ~400, Database ~150, claims ~50 | ~450 | ~120 |
| 4 | ~250, or ~350 with open decision 6 | ~200 | – |

For scale, at `a8ffe373`:
- `TopDown.hs` is 1,665 lines, `Database.hs` 1,717 and `Workflow.hs` 779;
- `src/` has 30k lines and `test/` 9k.

### 8.2 A report per phase

The reports go in `PER-CA-REVALIDATION-CHANGES.md`, one section per phase, committed
with the phase:

1. **Size.**
   - Lines added and removed per file (`git diff --numstat`), grouped into production
     code, tests, bench and docs, and compared with the budget.
   - New modules, exported functions, types, tables, indexes, queries, options, metrics
     and log lines.
2. **Reading order.** 5–10 entry points with file and line, data types first, in the
   order to read the diff.
3. **Existing functions that behave differently.** One line each: before, after, and
   the rule it implements. Mechanical changes are listed separately, so they can be
   skimmed.
4. **Invariants.** A table: the invariant, where it's enforced, and the test that pins
   it.
5. **Differences from master.**
   - Intended differences, each with the test that shows it.
   - The `topdown-diff.sh` scenarios that were run, and their results.
6. **Numbers.** The phase's benchmarks against B0 (§7.5).
7. **Where bugs would hide.** The riskiest places, why they're risky, how they're
   tested, and what isn't tested.
8. **Leftovers.** TODOs, temporary code, and what later phases remove.

### 8.3 Final report

After Phase 4, and again after any Phase 5 work:
- **A diagram of the new flow:** fetch, then the change log or the triggers, the
  worker, the partial run, `ca_buckets`, the index and RTR.
- **A glossary:** bucket, claim, kept, dirty, unsynced, head, full pass.
- **Size and benefit:** the total size per module against the budgets, and what it
  bought in numbers.
- **How to debug:**
  - SQL that shows a CA's current bucket and its history;
  - the logs and metrics to look at;
  - how to compare a partial result with a full pass (`--dirty` and `--dump` in the
    bench);
  - the off switch.
- **How to remove the feature,** if it doesn't pay off: what to delete.

## 9. Working context

This section is for whoever picks the work up in a new session or on another machine.

**State on 2026-12-03.**
- Phases 0 to 4 and Phase 5.2 are done and committed on branch `per-ca-validation`, in
  small commits; the maintainer asked for that. Phase 5.1 is deferred (§4). The
  reports, and the final report of §8.3, are in `PER-CA-REVALIDATION-CHANGES.md`.
- Phase 4's 24 h comparison with master (B4) runs from a live instance in
  `~/tmp/rpki/per-ca-validation/live4` (HTTP 41771) against a master instance in
  `~/tmp/rpki/per-ca-validation/api-master` (HTTP 41791), with the sampler and
  `b4-summary.sh` in `~/tmp/rpki/per-ca-validation/b4`. It ends 2026-12-04 05:38 UTC.
- Phase 5.2's comparison (B5) runs from `~/tmp/rpki/per-ca-validation/live5` (HTTP
  41801, build `51c7e7a7`) against the same master, from 2026-12-03 18:35 UTC, with
  `b5-summary.sh` in `~/tmp/rpki/per-ca-validation/b5`.
- After B4, the safety net's reports were issue paths, and the fetcher didn't wake the
  validation by the worker's rule; both are fixed (decision 7, extended; and the
  report section "After Phase 4").
- The HTTP API and the main process's heap were brought back to master's (see the
  report section on the HTTP API); a containers 0.7 bug kept half the index slices
  unevaluated.
- Decisions taken by the maintainer:
  - 1: the existing owner wins, with claimants and follow-up rounds;
  - 2: keep the buckets on a timeout, delete them on a failure;
  - 3: the CRL digest in the bucket;
  - 4: ignore the other branches, Phase 1 goes on master;
  - 5: aggregate in the worker, from the blobs; revisited 2026-12-02: nothing
    aggregates in the worker, the readers and the main process put TAs together;
  - 6: the change log;
  - 7: stable issue paths; extended 2026-12-03 to keys everywhere;
  - Phase 5.1 deferred, Phase 5.2 as a new option of 1 hour (2026-12-03).
- F is to be reduced after Phase 1, not before. The cost of the content hash (Phase 1,
  about +16% worker CPU after Phase 2) was accepted for now, to be optimised later.
  Phase 3 came first.
- A partial run had a fixed cost of ~2 s CPU (B3, §7.5). The maintainer asked to cut
  it before Phase 4, and it's down to ~0.2 s: no marking of used objects in partial
  runs, no aggregation in the worker (decision 5 revisited), and buckets read when a
  run needs them. What's left of the worker's cost is starting it (F).
- The database version of the branch is 76.
- Line numbers in this file are as of `a8ffe373`.

**Related branches.** They were all local on the Mac when this was written, so they
exist elsewhere only if they have been pushed.

| Branch | What it does | Overlap with this plan |
|---|---|---|
| `simple-payload-cache` | Caches the leaf payloads of each manifest (`mft_leaf_payloads`). Validation CPU −29% in the bench. DB 71. | Open decision 4. Phase 5.3 replaces it. |
| `single-path-to-ta` | Defers certificates of a key that is confirmed under other parents. DB 70. | Claims (§3.3): `validateDeferredCas` is the pattern for the follow-up rounds. |
| `shortcut-validation-context`, `key-child-index` | Validate a key's children under more than one certificate of the key. DB 68. | Claims (§3.3), and which bucket a CA's leaves go to. |
| `gentle-rrdp` | `rrdp_meta` with a compare-and-set on the serial; Retry-After. DB 70. | The same compare-and-set pattern as C3. |
| `rsync-merge` | Collapses rsync fetches into common parents; one fetch per URL at a time. | Calls `revalidateFor` with the leading fetch's version (Phase 4, decision 6). |
| `fetch-groups` | Fetch groups per delegation, with revalidation limits per group. DB 69. | Triggers (Phase 4). |

**Conventions.**
- **Test roots.** Manual runs go in `~/tmp/rpki/<branch>`, with their own copy of the
  binary and their own `tals`, `cache`, `rsync`, `tmp` and `log`. Start them as
  `./rpki-prover --rpki-root-directory ~/tmp/rpki/<branch> ...`.
  - Don't share a running instance's root, ports or cache.
  - Seed a cache from a stopped instance, or with SQLite's backup API as
    `perf/topdown-diff.sh` does.
  - Check for other instances with `pgrep -fl rpki-prover`.
- **Don't use `--once`.** It has been seen hanging after validation. Run the server,
  stop it with `kill`, then look for leftover instances and orphaned rsync workers.
- **Cap memory.** Every long run, test or benchmark gets `+RTS -M<cap>`. Anything that
  collects differences keeps only the first few. An uncapped differential test once
  grew to 97 GB.
- **No migrations.** A change to a stored format bumps `currentDatabaseVersion`. The
  cache is then dropped, and the next start is cold.
- **Cold starts and ARIN.** ARIN's RRDP snapshot is over 500 MB and sometimes slow to
  download. Use `--rrdp-timeout 2700 --rsync-timeout 2700`, and wait for
  `Fetched https://rrdp.arin.net/notification.xml` before measuring anything per TA.
- **IPv6.** `http-client` doesn't do Happy Eyeballs. On a host where IPv6 doesn't work,
  every AAAA record costs a TCP connect timeout. Check before reading fetch times.
- **Mac numbers.** The numbers in §2 and §7 come from a Mac with endpoint security,
  which makes process start and small-file operations much slower than on Linux.
  Re-measure; don't compare across machines.
- **Commits.** Commit and push only when the maintainer asks.

**Tools.**
- **`validate-tas-bench`** ([perf/ValidateTAsBench.hs](perf/ValidateTAsBench.hs)) runs
  validation rounds over an instance's cache. It has `--now`, `--dump`, `--full` and
  the limits. Phase 1 adds saving buckets; Phase 3 adds `--dirty`, `--replay` and
  `--die-before-save`.
- **[perf/partial-diff.sh](perf/partial-diff.sh)** compares a partial run with a full
  run of the same build over the same cache (Phase 3's criterion).
- **[perf/topdown-diff.sh](perf/topdown-diff.sh)** runs two builds over the same cache
  copy and reports differences in payloads, issues, metrics, used objects and
  shortcuts. Its scenarios are live, cold, later, full, cold-strict, lost-mfts and
  earlier.
- **`perf/per-ca/`** holds four scripts:
  - `tree.py`, `churn.py` and `bigcas.py` give the §2 facts for any cache, read-only;
  - `worker-cpu.py` gives worker CPU from a log (§7).

**Where to start.**
1. Read §3 and §3.7.
2. Run B0 (§7.3), which needs no code.
3. Then start Phase 1.
