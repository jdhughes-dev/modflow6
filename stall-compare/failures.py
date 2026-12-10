"""Describe the failed step attempts in outer-iteration CSV files.

For each workspace: simulated time reached, outer iterations, attempts, and,
for each attempt that reached OUTER_MAXIMUM, the location that controlled the
last 30 iterations, sign changes, and the mean ratio over them. Also scores
the steady-phase stall rule (same location and sign over m iterations, ratio
spread within a limit, then the Hairer-Wanner prediction).

Usage: failures.py <workspace> [<workspace> ...]
"""

import csv
import sys
from collections import Counter
from pathlib import Path

KMAX = 100
M = 8
SPREAD = 0.02
TAIL = 30


def attempts(f):
    out = []
    for r in csv.reader(open(f)):
        if len(r) < 10 or not r[4].isdigit():
            continue
        if int(r[4]) == 1:
            out.append([])
        loc = f"{r[8]}:{r[9]}"
        out[-1].append((float(r[1]), float(r[6]), loc))
    return out


def dvclose(ws, n):
    sim = (ws / "mfsim.nam").read_text()
    names = [
        line.split()[1]
        for line in sim.splitlines()
        if line.split() and line.split()[0].upper() == "IMS6"
    ]
    for line in (ws / names[n]).read_text().splitlines():
        p = line.split()
        if p and p[0].upper() in ("OUTER_DVCLOSE", "OUTER_HCLOSE"):
            return float(p[1])


def steady_stop(a, close):
    """first iteration at which the steady-phase rule stops, or None"""
    for k in range(M + 1, len(a) + 1):
        d = [x[1] for x in a[k - M - 1 : k]]
        locs = {x[2] for x in a[k - M - 1 : k]}
        if abs(d[-1]) <= close or len(locs) > 1:
            continue
        if any(x == 0.0 for x in d) or len({x > 0 for x in d}) > 1:
            continue
        r = [abs(d[i + 1] / d[i]) for i in range(M)]
        if max(r) - min(r) > SPREAD:
            continue
        rate = (abs(d[-1]) / abs(d[0])) ** (1.0 / M)
        if rate >= 1.0 or abs(d[-1]) * rate ** (KMAX - k) / (1.0 - rate) > close:
            return k
    return None


def main():
    for ws in map(Path, sys.argv[1:]):
        for n, f in enumerate(sorted(ws.glob("outer*.csv"))):
            close = dvclose(ws, n)
            att = attempts(f)
            nout = sum(len(a) for a in att)
            fails = [a for a in att if len(a) >= KMAX and abs(a[-1][1]) > close]
            print(
                f"{ws.parent.name}/{ws.name} {f.name}: totim {att[-1][-1][0]:.6g}, "
                f"{len(att)} attempts, {nout} outer, {len(fails)} failed"
            )
            for a in fails:
                tail = a[-TAIL:]
                loc, cnt = Counter(x[2] for x in tail).most_common(1)[0]
                d = [x[1] for x in tail]
                flips = sum(1 for i in range(len(d) - 1) if d[i] * d[i + 1] < 0)
                rate = (abs(d[-1]) / abs(d[0])) ** (1.0 / (len(d) - 1))
                print(
                    f"    totim {a[0][0]:<10.6g} loc {loc} ({cnt}/{TAIL}), "
                    f"{flips} sign changes, rate {rate:.3f}, last {d[-1]:.3g}"
                )
            caught = saved = false = lost = 0
            for a in att:
                k = steady_stop(a, close)
                if k is None:
                    continue
                if a in fails:
                    caught += 1
                    saved += len(a) - k
                else:
                    false += 1
                    lost += k
            print(
                f"    steady-phase m{M}: {false} false, {caught}/{len(fails)} "
                f"caught, saved {saved}, lost {lost}"
            )


if __name__ == "__main__":
    main()
