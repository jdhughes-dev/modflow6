"""Compare implicit lakes and streams as RIV on non-Newton models under ATS.

For each model: a base run (ATS, OUTER_MAXIMUM 100, CSV_OUTER_OUTPUT, SFR stage
saved), then variants that each change only what is listed:
  bicgstab : LINEAR_ACCELERATION BICGSTAB (control for CG models with a lake)
  implicit : IMPLICIT in the LAK options (and BICGSTAB, which it requires)
  riv      : SFR replaced by RIV at the base-run stage at the end of each
             period, DRN at the streambed top for dry reaches (stream-only
             models without MVR or transport)

Usage: compare2.py <mf6> <outdir> <model dir> [<model dir> ...]
"""

import re
import shutil
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import flopy

import compare
import convert

compare.TIMEOUT = 900
DRY = 1.0e-3
NCELLID = {"DIS6": 3, "DISV6": 2, "DISU6": 1}


def nam_lines(nam, ftype):
    return [
        line.split()
        for line in nam.read_text().splitlines()
        if line.split() and line.split()[0].upper() == ftype
    ]


def sim_info(ws):
    sim = (ws / "mfsim.nam").read_text()
    gwf = re.findall(r"^\s*GWF6\s+(\S+)", sim, re.I | re.M)
    transport = bool(re.search(r"^\s*(GWT6|GWE6)\s", sim, re.I | re.M))
    return gwf, transport


def add_stage_output(ws, nam):
    for line in nam_lines(nam, "SFR6"):
        sfr = ws / line[1]
        text = sfr.read_text()
        text, n = re.subn(
            r"^(\s*BEGIN\s+OPTIONS\b.*\n)",
            r"\g<1>  STAGE FILEOUT cmp.stage.bin\n",
            text,
            count=1,
            flags=re.I | re.M,
        )
        assert n == 1, sfr
        sfr.write_text(text)


def sfr_reaches(sfr, nid):
    body = compare.blocks(sfr.read_text(), "PACKAGEDATA")[0].group(1)
    lines = []
    for line in body.splitlines():
        v = line.split()
        if v and v[0].upper() == "OPEN/CLOSE":
            lines += (sfr.parent / v[1].strip("'\"")).read_text().splitlines()
        else:
            lines.append(line)
    out = []
    for line in lines:
        v = line.split("#")[0].split()
        if not v or v[0].upper() == "BEGIN":
            continue
        if v[1].upper() == "NONE":
            out.append(None)
            continue
        cell = " ".join(v[1 : 1 + nid])
        rlen, rwid, rgrd, rtp, rbth, rhk = (float(x) for x in v[1 + nid : 7 + nid])
        out.append((cell, rwid * rlen * rhk / rbth, rtp, rbth))
    return out


def set_riv(base, ws, nam, nid):
    line = nam_lines(nam, "SFR6")[0]
    sfr = ws / line[1]
    reaches = sfr_reaches(sfr, nid)
    hf = flopy.utils.HeadFile(base / "cmp.stage.bin", text="STAGE", precision="double")
    stage = {}
    for kk in hf.get_kstpkper():
        stage[kk[1] + 1] = hf.get_data(kstpkper=kk).ravel()
    sim = (ws / "mfsim.nam").read_text()
    tdis = ws / re.search(r"^\s*TDIS6\s+(\S+)", sim, re.I | re.M).group(1)
    nper = len(compare.tdis_periods(tdis))
    riv = ["BEGIN DIMENSIONS", f"  MAXBOUND {len(reaches)}", "END DIMENSIONS"]
    drn = list(riv)
    s = stage[min(stage)]
    for kper in range(1, nper + 1):
        s = stage.get(kper, s)
        riv += ["", f"BEGIN PERIOD {kper}"]
        drn += ["", f"BEGIN PERIOD {kper}"]
        for n, r in enumerate(reaches):
            if r is None:
                continue
            cell, cond, rtp, rbth = r
            if s[n] - rtp > DRY:
                riv.append(f"  {cell} {s[n]:.10g} {cond:.10g} {rtp - rbth:.10g}")
            else:
                drn.append(f"  {cell} {rtp:.10g} {cond:.10g}")
        riv.append("END PERIOD")
        drn.append("END PERIOD")
    (ws / "cmp.riv").write_text("\n".join(riv) + "\n")
    (ws / "cmp.drn").write_text("\n".join(drn) + "\n")
    text = nam.read_text()
    old = [x for x in text.splitlines() if x.split()[:2] == line[:2]][0]
    nam.write_text(text.replace(old, "  RIV6 cmp.riv cmp_riv\n  DRN6 cmp.drn cmp_drn"))
    sfr.unlink()


def copy(src, dst):
    if dst.exists():
        shutil.rmtree(dst)
    shutil.copytree(src, dst, ignore=convert.IGNORE)


def main():
    mf6 = Path(sys.argv[1]).resolve()
    out = Path(sys.argv[2]).resolve()
    plans = []
    jobs = []
    for spec in sys.argv[3:]:
        src = Path(spec).resolve()
        name = src.name if src.name != "mf6gwf" else src.parent.name
        gwf, transport = sim_info(src)
        if len(gwf) != 1:
            print("SKIP (more than one GWF model)", name)
            continue
        base = out / name / "base"
        if (out / name).exists():
            shutil.rmtree(out / name)
        if compare.setup(src, base, 100, 0) is None:
            shutil.rmtree(out / name)
            print("SKIP (no transient period)", name)
            continue
        nam = base / gwf[0]
        dis = [t for t in NCELLID if nam_lines(nam, t)][0]
        has_lak = bool(nam_lines(nam, "LAK6"))
        sfrs = nam_lines(nam, "SFR6")
        has_mvr = bool(nam_lines(nam, "MVR6"))
        cg = any(
            re.search(r"^\s*LINEAR_ACCELERATION\s+CG\b", (base / f).read_text(),
                      re.I | re.M)
            for f in re.findall(r"^\s*IMS6\s+(\S+)",
                                (base / "mfsim.nam").read_text(), re.I | re.M)
        )
        if sfrs:
            add_stage_output(base, nam)
        jobs.append((mf6, base))
        if has_lak:
            variants = (["bicgstab"] if cg else []) + ["implicit"]
            for v in variants:
                ws = out / name / v
                copy(base, ws)
                if cg or v == "bicgstab":
                    convert.set_bicgstab(ws)
                if v == "implicit":
                    convert.set_implicit(ws)
                jobs.append((mf6, ws))
        elif len(sfrs) == 1 and not has_mvr and not transport:
            plans.append((base, out / name / "riv", gwf[0], NCELLID[dis]))
        elif sfrs:
            print("NO RIV (MVR, transport, or more than one SFR)", name)
    with ThreadPoolExecutor(max_workers=8) as pool:
        for ws, res in pool.map(compare.run, jobs):
            print(ws.parent.name, ws.name, res, flush=True)
    # stage runs: output control saves the end of each period (output only)
    jobs = []
    for base, ws, gwfnam, nid in plans:
        f = base / "cmp.stage.bin"
        if f.exists() and f.stat().st_size > 0:
            continue
        st = ws.parent / "stage"
        copy(base, st)
        oc = nam_lines(st / gwfnam, "OC6")[0][1]
        (st / oc).write_text(
            "BEGIN OPTIONS\n  HEAD FILEOUT cmp.hds\nEND OPTIONS\n\n"
            "BEGIN PERIOD 1\n  SAVE HEAD LAST\nEND PERIOD\n"
        )
        jobs.append((mf6, st))
    with ThreadPoolExecutor(max_workers=8) as pool:
        list(pool.map(compare.run, jobs))
    jobs = []
    for base, ws, gwfnam, nid in plans:
        f = base / "cmp.stage.bin"
        if not f.exists() or f.stat().st_size == 0:
            base = ws.parent / "stage"
        f = base / "cmp.stage.bin"
        if not f.exists() or f.stat().st_size == 0:
            print("NO RIV (no stage saved)", ws.parent.name)
            continue
        copy(ws.parent / "base", ws)
        set_riv(base, ws, ws / gwfnam, nid)
        jobs.append((mf6, ws))
    with ThreadPoolExecutor(max_workers=8) as pool:
        for ws, res in pool.map(compare.run, jobs):
            print(ws.parent.name, ws.name, res, flush=True)


if __name__ == "__main__":
    main()
