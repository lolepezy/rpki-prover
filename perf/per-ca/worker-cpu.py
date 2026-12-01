# Worker CPU per hour from an rpki-prover log: by worker kind, by the set of
# TAs a validation worker got, and validations per TA per hour. Uses the
# "Worker ... completed, cpuTime: ..." debug lines and the
# "Validated TA '...', got N VRPs, took T ms" lines.
#
#   python3 perf/per-ca/worker-cpu.py LOG [FROM [TO]]
#
# FROM and TO are ISO times in UTC (e.g. 2026-11-18T10:00:00). Without FROM
# the measurement starts at the first validation of ARIN that got VRPs, so
# that the cold start isn't counted. Compare two instances over the same
# FROM..TO window. Source of the baseline in PER-CA-REVALIDATION.md §7.
import re, sys, collections, statistics as st
from datetime import datetime

worker = re.compile(r'^\w+\s+\[pid \d+\]\s+(\S+ \S+)Z\s+Worker version:\d+:([a-z-]+):(\S*) completed, '
                    r'cpuTime: (\d+)ms, clockTime: (\d+)ms, maxRtsHeap: (\d+)mb')
validated = re.compile(r"^\w+\s+\[pid \d+\]\s+(\S+ \S+)Z\s+Validated TA '([\w-]+)', got (\d+) VRPs, took (\d+)ms")

rows, ta_rows = [], []
with open(sys.argv[1], errors='replace') as f:
    for line in f:
        if m := worker.match(line):
            rows.append((datetime.fromisoformat(m[1]), m[2], m[3], int(m[4]), int(m[5]), int(m[6])))
        elif m := validated.match(line):
            ta_rows.append((datetime.fromisoformat(m[1]), m[2], int(m[3]), int(m[4])))
if not rows:
    sys.exit("no worker lines: the log needs the debug level")

if len(sys.argv) > 2:
    start = datetime.fromisoformat(sys.argv[2])
else:
    start = next((t for t, ta, v, _ in ta_rows if ta == 'arin' and v > 0), rows[0][0])
end = datetime.fromisoformat(sys.argv[3]) if len(sys.argv) > 3 else rows[-1][0]
rows = [r for r in rows if start <= r[0] <= end]
ta_rows = [r for r in ta_rows if start <= r[0] <= end]
hours = (end - start).total_seconds() / 3600
print(f"window {start} .. {end} = {hours:.1f} h")

cpu, runs = collections.Counter(), collections.Counter()
for _, kind, _, c, _, _ in rows:
    cpu[kind] += c
    runs[kind] += 1
total = sum(cpu.values()) or 1
print("worker CPU by kind:")
for kind, c in cpu.most_common():
    med = st.median([r[3] for r in rows if r[1] == kind])
    print(f"  {kind:16} runs/h={runs[kind]/hours:7.1f}  cpu s/h={c/1000/hours:7.1f}  "
          f"share={100*c/total:5.1f}%  median cpu/run={med:.0f}ms")

val = [r for r in rows if r[1] == 'validation']
print("validation workers by TA set:")
for tas, n in collections.Counter(r[2] for r in val).most_common(12):
    sel = [r for r in val if r[2] == tas]
    print(f"  {tas:32} n={n:4}  cpu median={st.median(r[3] for r in sel):6.0f}ms  "
          f"clock median={st.median(r[4] for r in sel):5.0f}ms  heap median={st.median(r[5] for r in sel):.0f}mb")

per_ta = collections.Counter(ta for r in val for ta in r[2].split(','))
print("validations per TA per hour:", {ta: round(n / hours, 1) for ta, n in sorted(per_ta.items())})
took = collections.defaultdict(list)
for _, ta, _, ms in ta_rows:
    took[ta].append(ms)
print("per-TA wall time inside the worker, median / p90 ms:",
      {ta: (st.median(v), sorted(v)[int(.9 * len(v))]) for ta, v in sorted(took.items())})
print(f"validation: {len(val)/hours:.1f} runs/h, {sum(r[3] for r in val)/1000/hours:.0f} cpu s/h")
