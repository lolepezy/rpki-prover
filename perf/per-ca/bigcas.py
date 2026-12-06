# The 10 CAs with the most leaf objects, with the number of their manifests
# and new leaves stored after the first hour. Read-only.
#
#   python3 perf/per-ca/bigcas.py ~/tmp/rpki/master/cache/rpki.sqlite
import sqlite3, sys, collections
db = sqlite3.connect(f"file:{sys.argv[1]}?mode=ro", uri=True)
c = db.cursor()
NS = 10**9
start = c.execute("select min(world_version) from objects").fetchone()[0]
warm = start + 3600*NS
leaves = dict((bytes(a), n) for a, n in c.execute("select aki, count(*) from mft_shortcut_payload_children group by aki"))
mfts = collections.defaultdict(int)
for aki, in c.execute("select m.aki from manifest_meta m join objects o on o.object_key=m.object_key where o.world_version > ?", (warm,)):
    mfts[bytes(aki)] += 1
newleaf = collections.defaultdict(int)
for aki, in c.execute("""select pc.aki from objects o join mft_shortcut_payload_children pc on pc.child_key=o.object_key
                         where o.type in ('ROA','ASPA') and o.world_version > ?""", (warm,)):
    newleaf[bytes(aki)] += 1
top = sorted(leaves.items(), key=lambda kv: -kv[1])[:10]
print("biggest CAs: leaves, manifests seen after warm-up, new surviving leaves after warm-up")
for a, n in top:
    print(f"  {a.hex()[:12]} leaves={n:6} mfts={mfts.get(a,0):4} new_leaves={newleaf.get(a,0)}")
# leaf-weighted: total leaves of CAs that got any new leaf
tot = sum(leaves.values())
print("total leaves", tot)
