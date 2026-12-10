"""Compare IMS outer-iteration settings under ATS on a set of Newton models.

Usage: compare.py <mf6> <outdir> <model dir> [<model dir> ...]

Each model is copied once per configuration. Every configuration gets the same
ATS file (one step per transient period to start, dtmax = perlen, dtadj 2,
dtfailadj 5) and a CSV_OUTER_OUTPUT file; the configurations differ only in
OUTER_MAXIMUM and ATS_STALL_ITERATIONS.
"""

import csv
import re
import shutil
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

CONFIGS = {
    "big": (100, 0),
    "small": (20, 0),
    "stall3": (100, 3),
    "stall5": (100, 5),
}
TIMEOUT = 900


def blocks(text, name):
    pat = re.compile(
        rf"^\s*BEGIN\s+{name}\b(.*?)^\s*END\s+{name}\b", re.I | re.M | re.S
    )
    return list(pat.finditer(text))


def ftype_files(nam, ftype):
    out = []
    for line in nam.read_text().splitlines():
        parts = line.split()
        if len(parts) >= 2 and parts[0].upper() == ftype:
            out.append(nam.parent / parts[1])
    return out


def tdis_periods(tdis):
    text = tdis.read_text()
    body = blocks(text, "PERIODDATA")[0].group(1)
    per = []
    for line in body.splitlines():
        line = line.split("#")[0].strip()
        if not line or line.upper().startswith("ITEMS"):
            continue
        v = line.split()
        per.append(float(v[0]))
    return per


def transient_periods(ws, nper):
    """Periods that are transient in any GWF model of the simulation."""
    sim = (ws / "mfsim.nam").read_text()
    if re.search(r"^\s*(GWT6|GWE6)\s", sim, re.I | re.M):
        return list(range(1, nper + 1))
    trans = set()
    for line in sim.splitlines():
        p = line.split()
        if len(p) >= 2 and p[0].upper() == "GWF6":
            for sto in ftype_files(ws / p[1], "STO6"):
                text = sto.read_text()
                # STO periods are transient unless set steady-state
                state = True
                last = 0
                for m in re.finditer(
                    r"^\s*BEGIN\s+PERIOD\s+(\d+)(.*?)^\s*END\s+PERIOD",
                    text,
                    re.I | re.M | re.S,
                ):
                    k = int(m.group(1))
                    for kk in range(last + 1, k):
                        if state:
                            trans.add(kk)
                    body = m.group(2).upper()
                    if "STEADY-STATE" in body:
                        state = False
                    elif "TRANSIENT" in body:
                        state = True
                    if state:
                        trans.add(k)
                    last = k
                for kk in range(last + 1, nper + 1):
                    if state:
                        trans.add(kk)
    return sorted(trans)


def setup(src, dst, outer_maximum, nstall):
    if "::" in str(src):
        parent, sub = str(src).split("::")
        shutil.copytree(parent, dst.parent / (dst.name + "_tree"))
        shutil.move(str(dst.parent / (dst.name + "_tree")), str(dst))
        dst = dst / sub
    else:
        shutil.copytree(
            src,
            dst,
            ignore=shutil.ignore_patterns(
                "*.hds", "*.cbc", "*.bud", "*.lst", "*.ucn", "*.grb", "*.png",
                "*.py"
            ),
        )
    sim = (dst / "mfsim.nam").read_text()
    tdis = dst / re.search(r"^\s*TDIS6\s+(\S+)", sim, re.I | re.M).group(1)
    perlen = tdis_periods(tdis)
    trans = transient_periods(dst, len(perlen))
    if not trans:
        return None
    rows = [
        f"  {k} {perlen[k - 1]:.8g} {perlen[k - 1] * 1e-6:.8g} "
        f"{perlen[k - 1]:.8g} 2.0 5.0"
        for k in trans
    ]
    (dst / "cmp.ats").write_text(
        f"BEGIN DIMENSIONS\n  MAXATS {len(rows)}\nEND DIMENSIONS\n\n"
        "BEGIN PERIODDATA\n" + "\n".join(rows) + "\nEND PERIODDATA\n"
    )
    text = tdis.read_text()
    m = blocks(text, "OPTIONS")
    if m:
        i = m[0].start(1)
        text = text[:i] + "\n  ATS6 FILEIN cmp.ats" + text[i:]
    else:
        text = "BEGIN OPTIONS\n  ATS6 FILEIN cmp.ats\nEND OPTIONS\n\n" + text
    tdis.write_text(text)

    ims_files = [
        dst / p
        for p in re.findall(r"^\s*IMS6\s+(\S+)", sim, re.I | re.M)
    ]
    for n, ims in enumerate(ims_files):
        text = ims.read_text()
        text = re.sub(r"^\s*CSV_OUTER_OUTPUT.*\n", "", text, flags=re.I | re.M)
        extra = f"\n  CSV_OUTER_OUTPUT FILEOUT outer{n + 1}.csv"
        if nstall > 0:
            extra += f"\n  ATS_STALL_ITERATIONS {nstall}"
        m = blocks(text, "OPTIONS")
        if m:
            i = m[0].start(1)
            text = text[:i] + extra + text[i:]
        else:
            text = "BEGIN OPTIONS" + extra + "\nEND OPTIONS\n\n" + text
        if re.search(r"^\s*OUTER_MAXIMUM", text, re.I | re.M):
            text = re.sub(
                r"^(\s*OUTER_MAXIMUM\s+)\S+",
                rf"\g<1>{outer_maximum}",
                text,
                flags=re.I | re.M,
            )
        else:
            m = blocks(text, "NONLINEAR")
            if m:
                i = m[0].start(1)
                text = text[:i] + f"\n  OUTER_MAXIMUM {outer_maximum}" + text[i:]
            else:
                text += (
                    f"\nBEGIN NONLINEAR\n  OUTER_MAXIMUM {outer_maximum}\n"
                    "END NONLINEAR\n"
                )
        ims.write_text(text)
    return dst


def summarize(ws):
    lst = (ws / "mfsim.lst").read_text(errors="ignore")
    outer = 0
    inner = 0
    for f in sorted(ws.glob("outer*.csv")):
        with open(f) as fh:
            rows = list(csv.reader(fh))[1:]
        outer += len(rows)
        if rows:
            inner += int(rows[-1][0])
    return {
        "normal": "Normal termination" in lst,
        "outer": outer,
        "inner": inner,
        "retries": lst.count("will be retried"),
        "stalls": lst.count("Outer iterations stopped at iteration"),
        "nocnvg": len(re.findall(r"Solution Group \d+ did not converge", lst)),
    }


def run(job):
    mf6, ws = job
    t0 = time.perf_counter()
    try:
        p = subprocess.run(
            [str(mf6)], cwd=ws, capture_output=True, text=True, timeout=TIMEOUT
        )
        timed_out = False
    except subprocess.TimeoutExpired:
        timed_out = True
    dt = time.perf_counter() - t0
    res = summarize(ws) if (ws / "mfsim.lst").exists() else {}
    res["seconds"] = round(dt, 2)
    res["timeout"] = timed_out
    return ws, res


def main():
    mf6 = Path(sys.argv[1]).resolve()
    out = Path(sys.argv[2]).resolve()
    models = sys.argv[3:]
    jobs = []
    for spec in models:
        name = Path(spec.split("::")[0]).name
        src = spec if "::" in spec else Path(spec).resolve()
        for cfg, (omax, nstall) in CONFIGS.items():
            dst = out / name / cfg
            if dst.exists():
                shutil.rmtree(dst)
            ws = setup(src, dst, omax, nstall)
            if ws:
                jobs.append((mf6, ws))
            else:
                shutil.rmtree(out / name)
                print("SKIP (no transient period)", name)
                break
    with ThreadPoolExecutor(max_workers=4) as pool:
        results = list(pool.map(run, jobs))
    with open(out / "results.csv", "w", newline="") as fh:
        w = csv.writer(fh)
        keys = ["normal", "timeout", "outer", "inner", "retries", "stalls",
                "nocnvg", "seconds"]
        w.writerow(["model", "config"] + keys)
        for ws, res in results:
            cfg = ws.name if ws.name in CONFIGS else ws.parent.name
            model = ws.relative_to(out).parts[0]
            w.writerow([model, cfg] + [res.get(k) for k in keys])
    print((out / "results.csv").read_text())


if __name__ == "__main__":
    main()
