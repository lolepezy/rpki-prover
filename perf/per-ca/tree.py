# Shape of the CA tree per TA: CA count, depth histogram, the biggest hubs,
# subtree sizes under the biggest hub, leaf objects per CA.
# Read-only; safe on a stopped or running instance's cache.
#
#   python3 perf/per-ca/tree.py ~/tmp/rpki/master/cache/rpki.sqlite
#
# Source of the tree table in PER-CA-REVALIDATION.md §2.
import sqlite3, sys, collections
db = sqlite3.connect(f"file:{sys.argv[1]}?mode=ro", uri=True)
c = db.cursor()
# CA tree: parent aki -> child ski (valid children only)
edges = c.execute("""select cc.aki, cert.ski, cc.valid from mft_shortcut_ca_children cc
                     join certificates cert on cert.object_key = cc.child_key""").fetchall()
children = collections.defaultdict(set)
for aki, ski, valid in edges:
    if valid: children[bytes(aki)].add(bytes(ski))
leaves = dict((bytes(a), n) for a, n in c.execute("select aki, count(*) from mft_shortcut_payload_children group by aki"))
tas = c.execute("""select t.ta_name, cert.ski from trust_anchors t join certificates cert on cert.object_key = t.ta_cert_key""").fetchall()
# manifest fetch versions per AKI
mftv = collections.defaultdict(list)
for aki, wv in c.execute("select m.aki, o.world_version from manifest_meta m join objects o on o.object_key = m.object_key"):
    mftv[bytes(aki)].append(wv)
owner = {}
depth = {}
parent = {}
for ta, ski in tas:
    ski = bytes(ski)
    stack = [(ski, 0)]
    while stack:
        n, d = stack.pop()
        if n in owner: continue
        owner[n] = ta; depth[n] = d
        for ch in children.get(n, ()):
            if ch not in owner:
                parent[ch] = n
                stack.append((ch, d+1))
# subtree sizes
size = {}
order = sorted(owner, key=lambda n: -depth[n])
for n in order:
    size[n] = 1 + sum(size[ch] for ch in children.get(n, ()) if parent.get(ch) == n)
for ta, ski in tas:
    ski = bytes(ski)
    nodes = [n for n in owner if owner[n] == ta]
    lv = sum(leaves.get(n, 0) for n in nodes)
    dd = collections.Counter(depth[n] for n in nodes)
    print(f"== {ta}: CAs={len(nodes)} leaves={lv} depth histogram={sorted(dd.items())}")
    # nodes with big fanout
    fan = sorted(((len(children.get(n, ())), depth[n], size[n], leaves.get(n,0)) for n in nodes), reverse=True)[:5]
    print("   top fan-out (children, depth, subtree size, own leaves):", fan)
    # subtree size distribution of children of the biggest fan-out node
    big = max(nodes, key=lambda n: len(children.get(n, ())))
    subs = sorted((size[ch] for ch in children.get(big, ()) if parent.get(ch) == big), reverse=True)
    if subs:
        print(f"   children of the biggest hub: n={len(subs)} largest subtrees={subs[:8]} singletons={sum(1 for s in subs if s==1)}")
    ownleaves = sorted((leaves.get(n,0) for n in nodes), reverse=True)
    print(f"   leaves per CA: top={ownleaves[:6]} median={ownleaves[len(ownleaves)//2]}")
