# Change rate: CAs that got a new CA certificate, ROA, ASPA, GBR or BGPsec
# certificate, grouped into 30 s / 1 / 5 / 15 min windows by fetch version,
# skipping the first hour of the cache (the cold start). A lower bound: only
# objects still on current manifests can be traced to their CA.
# Also: "CAs walked per-TA" = what whole-TA revalidation walks for that window.
# Read-only.
#
#   python3 perf/per-ca/churn.py ~/tmp/rpki/master/cache/rpki.sqlite
#
# Source of the churn numbers in PER-CA-REVALIDATION.md §2.
import sqlite3, sys, collections
db = sqlite3.connect(f"file:{sys.argv[1]}?mode=ro", uri=True)
c = db.cursor()
NS = 1_000_000_000
start = c.execute("select min(world_version) from objects").fetchone()[0]
warm = start + 3600 * NS   # skip the cold start hour
# owner TA of each AKI, via the CA tree
edges = c.execute("""select cc.aki, cert.ski from mft_shortcut_ca_children cc
                     join certificates cert on cert.object_key = cc.child_key where cc.valid = 1""").fetchall()
children = collections.defaultdict(set)
for aki, ski in edges: children[bytes(aki)].add(bytes(ski))
tas = c.execute("select t.ta_name, cert.ski from trust_anchors t join certificates cert on cert.object_key = t.ta_cert_key").fetchall()
owner = {}
for ta, ski in tas:
    st = [bytes(ski)]
    while st:
        n = st.pop()
        if n in owner: continue
        owner[n] = ta
        st.extend(children.get(n, ()))
tasize = collections.Counter(owner.values())
hubs = {a for a, ch in children.items() if len(ch) >= 200}
# new non-MFT/CRL objects after warm-up, with the AKI of the CA that issued them
rows = c.execute("""
  select o.world_version, cert.aki, o.type from objects o join certificates cert on cert.object_key = o.object_key
   where o.type = 'CER' and o.world_version > ?
  union all
  select o.world_version, pc.aki, o.type from objects o join mft_shortcut_payload_children pc on pc.child_key = o.object_key
   where o.type in ('ROA','ASPA','GBR','BGPSec') and o.world_version > ?""", (warm, warm)).fetchall()
print("new objects after warm-up:", len(rows), collections.Counter(t for _,_,t in rows))
end = max(r[0] for r in rows)
for win_s in (30, 60, 300, 900):
    win = win_s * NS
    per = collections.defaultdict(set)
    for wv, aki, t in rows:
        if aki is None: continue
        per[(wv - warm) // win].add(bytes(aki))
    nwin = (end - warm) // win + 1
    dirty_tas = []; dirty_cas = []; frac = []; hubhit = 0
    for w in range(nwin):
        s = per.get(w, set())
        ts = collections.Counter(owner.get(a, '?') for a in s)
        dirty_cas.append(len(s))
        # CAs walked under TA granularity = sum of sizes of touched TAs
        walked = sum(tasize[t] for t in ts if t in tasize)
        dirty_tas.append(walked)
        if s & hubs: hubhit += 1
    nz = [i for i in range(nwin) if dirty_cas[i]]
    import statistics as st_
    print(f"window {win_s:4}s: windows={nwin} with-change={len(nz)} "
          f"dirty CAs median={st_.median([dirty_cas[i] for i in nz]) if nz else 0} p90={sorted(dirty_cas)[int(.9*nwin)]} max={max(dirty_cas)} | "
          f"CAs walked per-TA median={st_.median([dirty_tas[i] for i in nz]) if nz else 0} | windows touching a hub={hubhit}")
# per TA: dirty AKIs per hour
perh = collections.defaultdict(lambda: collections.defaultdict(set))
for wv, aki, t in rows:
    if aki is None: continue
    perh[owner.get(bytes(aki), '?')][(wv - warm) // (3600*NS)].add(bytes(aki))
for ta in sorted(perh):
    hs = [len(v) for v in perh[ta].values()]
    print(f"  {ta:8} CAs={tasize.get(ta,0):6}  distinct changed CAs/hour: median={sorted(hs)[len(hs)//2]} max={max(hs)} hours={len(hs)}")
