"""Score stall rules offline on the outer-iteration histories of the 'big' runs.

Each step attempt in a big run either converged before OUTER_MAXIMUM (100) or
failed at it. A rule is scored by the converged attempts it would have cut
(false stalls) and the outer iterations it would have saved on failed attempts.

Usage: evaluate.py <runs dir> [<runs dir> ...]
"""

import csv
import re
import sys
from pathlib import Path

KMAX = 100


def solutions(ws):
    """(outer csv, dvclose) for each IMS file of the simulation, in order"""
    sims = list(ws.rglob("mfsim.nam"))
    sims = [p for p in sims if (p.parent / "outer1.csv").exists()]
    if not sims:
        return []
    sim = sims[0]
    out = []
    names = re.findall(r"^\s*IMS6\s+(\S+)", sim.read_text(), re.I | re.M)
    for n, name in enumerate(names):
        m = re.search(
            r"^\s*OUTER_(?:DV|H)CLOSE\s+(\S+)",
            (sim.parent / name).read_text(),
            re.I | re.M,
        )
        csvf = sim.parent / f"outer{n + 1}.csv"
        if m and csvf.exists():
            out.append((csvf, float(m.group(1))))
    return out


def attempts(f):
    rows = list(csv.reader(open(f)))[1:]
    out = []
    for r in rows:
        if not r[4].isdigit():
            continue
        if int(r[4]) == 1:
            out.append([])
        out[-1].append(abs(float(r[6])))
    return out


def rate(d, k, m):
    # mean rate over the m iterations ending at k (1-based)
    if k <= m or d[k - m - 1] == 0.0:
        return None
    return (d[k - 1] / d[k - m - 1]) ** (1.0 / m)


def predicted_fail(d, k, m, dvclose):
    r = rate(d, k, m)
    if r is None or d[k - 1] <= dvclose:
        return False
    if r >= 1.0:
        return True
    return d[k - 1] * r ** (KMAX - k) / (1.0 - r) > dvclose


def rule_predict(m):
    def f(d, k, dvclose):
        return predicted_fail(d, k, m, dvclose)

    return f


def rule_not_improving(m):
    """predicted to fail, and the rate is no better than the window before"""

    def f(d, k, dvclose):
        if not predicted_fail(d, k, m, dvclose):
            return False
        r0 = rate(d, k - m, m)
        r1 = rate(d, k, m)
        return r0 is not None and r1 >= r0

    return f


def rule_kmin(m, kmin):
    def f(d, k, dvclose):
        return k >= kmin and predicted_fail(d, k, m, dvclose)

    return f


def envelope(d, k):
    best = float("inf")
    e = []
    for x in d[:k]:
        best = min(best, x)
        e.append(best)
    return e


def rule_envelope(m):
    def f(d, k, dvclose):
        return predicted_fail(envelope(d, k), k, m, dvclose)

    return f


def rule_no_new_minimum(m, frac):
    """the running minimum fell by less than (1 - frac) over m iterations"""

    def f(d, k, dvclose):
        if k <= m or d[k - 1] <= dvclose:
            return False
        e = envelope(d, k)
        return e[k - 1] > frac * e[k - m - 1]

    return f


RULES = {
    "predict m3": rule_predict(3),
    "predict m5": rule_predict(5),
    "predict m3, k>=10": rule_kmin(3, 10),
    "predict m3, k>=20": rule_kmin(3, 20),
    "not improving m3": rule_not_improving(3),
    "not improving m5": rule_not_improving(5),
    "envelope m10": rule_envelope(10),
    "envelope m30": rule_envelope(30),
    "no 10% new min in 20": rule_no_new_minimum(20, 0.9),
    "no 10% new min in 30": rule_no_new_minimum(30, 0.9),
}


def main():
    cases = []
    for root in sys.argv[1:]:
        for ws in sorted(Path(root).glob("*/big")):
            for csvf, dvclose in solutions(ws):
                for d in attempts(csvf):
                    failed = len(d) >= KMAX and d[-1] > dvclose
                    cases.append((ws.parent.name, d, failed, dvclose))
    nfail = sum(c[2] for c in cases)
    print(f"{len(cases)} step attempts, {nfail} failed at OUTER_MAXIMUM")
    print(f"{'rule':22s} {'false stalls':>12s} {'models':>7s} "
          f"{'caught':>7s} {'saved':>6s} {'lost':>6s}")
    for name, rule in RULES.items():
        false_stalls = 0
        fmodels = set()
        caught = 0
        saved = 0
        lost = 0
        for model, d, failed, dvclose in cases:
            k_stop = None
            for k in range(1, len(d) + 1):
                if rule(d, k, dvclose):
                    k_stop = k
                    break
            if k_stop is None:
                continue
            if failed:
                caught += 1
                saved += len(d) - k_stop
            else:
                false_stalls += 1
                fmodels.add(model)
                lost += k_stop
        print(f"{name:22s} {false_stalls:12d} {len(fmodels):7d} "
              f"{caught:4d}/{nfail:<3d}{saved:6d} {lost:6d}")


if __name__ == "__main__":
    main()
