"""Rerun 'big' cases with under-relaxation or backtracking turned off.

Each variant copies a 'big' workspace (ATS file and CSV_OUTER_OUTPUT already
set) and changes one IMS setting, or both for 'neither'.

Usage: relax.py <mf6> <outdir>
"""

import re
import shutil
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import compare

compare.TIMEOUT = 1800

ROOT = Path(__file__).parent
CASES = {
    "test1001_Peterson": ("runs2", ["norelax"]),
    "ex-gwf-sagehen": ("runs2", ["norelax"]),
    "test045_lake1tr_nr": ("runs", ["norelax", "nobt", "neither"]),
}
IGNORE = shutil.ignore_patterns(
    "*.hds", "*.cbc", "*.cbb", "*.bud", "*.lst", "outer*.csv", "*.grb", "compare"
)


def edit(ims, variant):
    text = ims.read_text()
    if variant in ("norelax", "neither"):
        text, n = re.subn(
            r"^(\s*UNDER_RELAXATION\s+)\S+", r"\g<1>none", text, flags=re.I | re.M
        )
        assert n == 1, ims
    if variant in ("nobt", "neither"):
        text, n = re.subn(
            r"^(\s*BACKTRACKING_NUMBER\s+)\S+", r"\g<1>0", text, flags=re.I | re.M
        )
        assert n == 1, ims
    ims.write_text(text)


def main():
    mf6 = Path(sys.argv[1]).resolve()
    out = Path(sys.argv[2]).resolve()
    jobs = []
    for model, (runs, variants) in CASES.items():
        src = ROOT / runs / model / "big"
        for v in variants:
            dst = out / model / v
            if dst.exists():
                shutil.rmtree(dst)
            shutil.copytree(src, dst, ignore=IGNORE)
            sim = (dst / "mfsim.nam").read_text()
            for name in re.findall(r"^\s*IMS6\s+(\S+)", sim, re.I | re.M):
                edit(dst / name, v)
            jobs.append((mf6, dst))
    with ThreadPoolExecutor(max_workers=5) as pool:
        for ws, res in pool.map(compare.run, jobs):
            print(ws.parent.name, ws.name, res, flush=True)


if __name__ == "__main__":
    main()
