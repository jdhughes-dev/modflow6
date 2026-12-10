"""Rerun 'big' cases with an implicit lake or with streams as RIV.

Variants (each copies a 'big' workspace and changes only what is listed):
  bicgstab : LINEAR_ACCELERATION BICGSTAB (control for CG models)
  implicit : IMPLICIT in the LAK options (and BICGSTAB, which it requires)
  riv      : SFR replaced by RIV at the SFR stage saved in stage/<model>
             (DRN at the streambed top for dry reaches)

Usage: convert.py <mf6> <outdir> lak|riv
"""

import re
import shutil
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import flopy

import compare

compare.TIMEOUT = 1800

ROOT = Path(__file__).parent
LAK_CASES = {
    "test045_lake1tr_nr": ("runs", ["implicit"]),
    "test045_lake1tr_dev": ("runs3", ["bicgstab", "implicit"]),
    "ex-gwf-lak-p01": ("runs2", ["implicit"]),
    "ex-gwf-lak-p02": ("runs2", ["implicit"]),
    "test045_lake2tr_xsfra_dev": ("runs3", ["bicgstab", "implicit"]),
}
RIV_CASES = {
    "test1001_Peterson": "runs2",
    "ex-gwf-sfr-p01": "runs2",
}
IGNORE = shutil.ignore_patterns(
    "*.hds", "*.cbc", "*.cbb", "*.bud", "*.lst", "outer*.csv", "*.grb", "compare"
)
DRY = 1.0e-3


def ftype_lines(nam, ftype):
    return [
        line
        for line in nam.read_text().splitlines()
        if line.split() and line.split()[0].upper() == ftype
    ]


def gwf_nam(ws):
    sim = (ws / "mfsim.nam").read_text()
    m = re.search(r"^\s*GWF6\s+(\S+)", sim, re.I | re.M)
    return ws / m.group(1)


def set_bicgstab(ws):
    sim = (ws / "mfsim.nam").read_text()
    for name in re.findall(r"^\s*IMS6\s+(\S+)", sim, re.I | re.M):
        ims = ws / name
        text, n = re.subn(
            r"^(\s*LINEAR_ACCELERATION\s+)\S+",
            r"\g<1>bicgstab",
            ims.read_text(),
            flags=re.I | re.M,
        )
        assert n == 1, ims
        ims.write_text(text)


def set_implicit(ws):
    for line in ftype_lines(gwf_nam(ws), "LAK6"):
        lak = ws / line.split()[1]
        text = lak.read_text()
        text, n = re.subn(
            r"^(\s*BEGIN\s+OPTIONS\b.*\n)", r"\g<1>  IMPLICIT\n", text, 1, re.I | re.M
        )
        if n == 0:
            text = "BEGIN OPTIONS\n  IMPLICIT\nEND OPTIONS\n\n" + text
        lak.write_text(text)


def sfr_reaches(sfr):
    text = sfr.read_text()
    body = compare.blocks(text, "PACKAGEDATA")[0].group(1)
    out = []
    for line in body.splitlines():
        v = line.split("#")[0].split()
        if not v or v[1].upper() == "NONE":
            continue
        cell = tuple(int(x) for x in v[1:4])
        rlen, rwid, rgrd, rtp, rbth, rhk = (float(x) for x in v[4:10])
        out.append((cell, rwid * rlen * rhk / rbth, rtp, rbth))
    return out


def stages(model):
    f = ROOT / "stage" / model / "sfr.stage.bin"
    hf = flopy.utils.HeadFile(f, text="STAGE", precision="double")
    by_per = {}
    for kk in hf.get_kstpkper():
        by_per[kk[1] + 1] = hf.get_data(kstpkper=kk).ravel()
    return by_per


def set_riv(ws, model):
    nam = gwf_nam(ws)
    line = ftype_lines(nam, "SFR6")[0]
    sfr = ws / line.split()[1]
    reaches = sfr_reaches(sfr)
    stage = stages(model)
    nper = len(compare.tdis_periods(
        ws / re.search(r"^\s*TDIS6\s+(\S+)", (ws / "mfsim.nam").read_text(),
                       re.I | re.M).group(1)))
    riv = ["BEGIN DIMENSIONS", f"  MAXBOUND {len(reaches)}", "END DIMENSIONS"]
    drn = list(riv)
    last = max(stage)
    for kper in range(1, nper + 1):
        s = stage[kper] if kper in stage else stage[last]
        riv += ["", f"BEGIN PERIOD {kper}"]
        drn += ["", f"BEGIN PERIOD {kper}"]
        for n, ((k, i, j), cond, rtp, rbth) in enumerate(reaches):
            if s[n] - rtp > DRY:
                riv.append(f"  {k} {i} {j} {s[n]:.10g} {cond:.10g} {rtp - rbth:.10g}")
            else:
                drn.append(f"  {k} {i} {j} {rtp:.10g} {cond:.10g}")
        riv.append("END PERIOD")
        drn.append("END PERIOD")
    (ws / "cmp.riv").write_text("\n".join(riv) + "\n")
    (ws / "cmp.drn").write_text("\n".join(drn) + "\n")
    text = nam.read_text().replace(
        line, "  RIV6 cmp.riv cmp_riv\n  DRN6 cmp.drn cmp_drn"
    )
    nam.write_text(text)
    sfr.unlink()


def main():
    mf6 = Path(sys.argv[1]).resolve()
    out = Path(sys.argv[2]).resolve()
    jobs = []
    if sys.argv[3] == "lak":
        cases = [(m, r, v) for m, (r, vs) in LAK_CASES.items() for v in vs]
    else:
        cases = [(m, r, "riv") for m, r in RIV_CASES.items()]
    for model, runs, v in cases:
        dst = out / model / v
        if dst.exists():
            shutil.rmtree(dst)
        shutil.copytree(ROOT / runs / model / "big", dst, ignore=IGNORE)
        ims = (dst / "mfsim.nam").read_text()
        cg = any(
            re.search(r"^\s*LINEAR_ACCELERATION\s+CG\b", (dst / f).read_text(),
                      re.I | re.M)
            for f in re.findall(r"^\s*IMS6\s+(\S+)", ims, re.I | re.M)
        )
        if v == "bicgstab" or (v == "implicit" and cg):
            set_bicgstab(dst)
        if v == "implicit":
            set_implicit(dst)
        if v == "riv":
            set_riv(dst, model)
        jobs.append((mf6, dst))
    with ThreadPoolExecutor(max_workers=4) as pool:
        for ws, res in pool.map(compare.run, jobs):
            print(ws.parent.name, ws.name, res, flush=True)


if __name__ == "__main__":
    main()
