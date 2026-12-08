"""Compare a reduced transport domain in MODFLOW 6 (PR 2986) with MT3DMS ICBUND.

The DSD example (regional flow, source in a transport subdomain) with the east
edge of the subdomain moved west so the plume reaches it. Each code is run on
the full domain and on the subdomain; MT3DMS uses ICBUND = 0 outside it and
flows from MODFLOW-2005 through the LMT package.
"""

import os
import pathlib
import shutil
import subprocess
import sys

import flopy
import flopy.plot.styles as styles
import matplotlib.pyplot as plt
import numpy as np
from matplotlib import patheffects
from matplotlib.lines import Line2D

HERE = pathlib.Path(__file__).resolve().parent
WS = HERE / "runs"
MF6 = os.environ["MF6_TSP_EXE"]
MF2005 = shutil.which("mf2005")
MT3DMS = shutil.which("mt3dms")

# regional grid, in meters
nlay, nrow, ncol = 1, 130, 200
delr = delc = 25.0
top, botm = 50.0, 0.0
hk = 50.0
rech = 2.0e-4
hwest, heast = 20.0, 10.0
wel_cell, wel_rate = (100, 110), -3000.0

# transport, in days and milligrams per liter
porosity = 0.25
alh, ath = 20.0, 2.0
nyears = 10
perlen = 365.25 * nyears
nstp = 12 * nyears
csource = 100.0

# source cells and transport subdomain (end exclusive); the east edge is at
# column 100 (2,500 m) rather than 140 in the DSD example
src_rows, src_cols = (63, 67), (30, 34)
sub_rows, sub_cols = (49, 89), (20, 100)


def subdomain():
    active = np.zeros((nrow, ncol), dtype=bool)
    active[sub_rows[0] : sub_rows[1], sub_cols[0] : sub_cols[1]] = True
    return active


def source_cells():
    return [(i, j) for i in range(*src_rows) for j in range(*src_cols)]


def run(cmd, ws, ok):
    proc = subprocess.run(cmd, cwd=ws, capture_output=True, text=True)
    if ok not in proc.stdout:
        print(proc.stdout[-2000:])
        raise RuntimeError(f"{cmd} failed in {ws}")


def build_mf6(ws, subset):
    sim = flopy.mf6.MFSimulation(sim_name="tsp", sim_ws=ws, exe_name=MF6)
    flopy.mf6.ModflowTdis(
        sim, time_units="DAYS", nper=1, perioddata=[(perlen, nstp, 1.0)]
    )
    gwf = flopy.mf6.ModflowGwf(sim, modelname="gwf")
    ims = flopy.mf6.ModflowIms(
        sim,
        outer_dvclose=1e-8,
        inner_dvclose=1e-8,
        rcloserecord=1e-6,
        linear_acceleration="CG",
        filename="gwf.ims",
    )
    sim.register_ims_package(ims, [gwf.name])
    flopy.mf6.ModflowGwfdis(
        gwf, nlay=nlay, nrow=nrow, ncol=ncol, delr=delr, delc=delc, top=top, botm=botm
    )
    flopy.mf6.ModflowGwfic(gwf, strt=hwest)
    flopy.mf6.ModflowGwfnpf(gwf, icelltype=0, k=hk, save_specific_discharge=True)
    chd = []
    for i in range(nrow):
        chd.append([(0, i, 0), hwest])
        chd.append([(0, i, ncol - 1), heast])
    flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
    flopy.mf6.ModflowGwfrcha(gwf, recharge=rech)
    flopy.mf6.ModflowGwfwel(gwf, stress_period_data=[[(0, *wel_cell), wel_rate]])
    flopy.mf6.ModflowGwfoc(
        gwf,
        head_filerecord="gwf.hds",
        saverecord=[("HEAD", "LAST")],
    )

    gwt = flopy.mf6.ModflowGwt(sim, modelname="gwt")
    ims = flopy.mf6.ModflowIms(
        sim,
        outer_dvclose=1e-6,
        inner_dvclose=1e-6,
        rcloserecord=1e-6,
        linear_acceleration="BICGSTAB",
        filename="gwt.ims",
    )
    sim.register_ims_package(ims, [gwt.name])
    idomain = np.ones((nlay, nrow, ncol), dtype=int)
    if subset:
        idomain[0] = subdomain().astype(int)
    flopy.mf6.ModflowGwtdis(
        gwt,
        nlay=nlay,
        nrow=nrow,
        ncol=ncol,
        delr=delr,
        delc=delc,
        top=top,
        botm=botm,
        idomain=idomain,
    )
    flopy.mf6.ModflowGwtic(gwt, strt=0.0)
    flopy.mf6.ModflowGwtadv(gwt, scheme="TVD")
    flopy.mf6.ModflowGwtdsp(gwt, alh=alh, ath1=ath)
    flopy.mf6.ModflowGwtmst(gwt, porosity=porosity)
    flopy.mf6.ModflowGwtfmi(gwt, flow_imbalance_correction=True)
    flopy.mf6.ModflowGwtssm(gwt)
    flopy.mf6.ModflowGwtcnc(
        gwt, stress_period_data=[[(0, i, j), csource] for i, j in source_cells()]
    )
    flopy.mf6.ModflowGwtoc(
        gwt,
        concentration_filerecord="gwt.ucn",
        saverecord=[("CONCENTRATION", "LAST")],
        printrecord=[("BUDGET", "LAST")],
    )
    flopy.mf6.ModflowGwfgwt(sim, exgtype="GWF6-GWT6", exgmnamea="gwf", exgmnameb="gwt")
    sim.write_simulation(silent=True)
    run([MF6], ws, "Normal termination")
    conc = flopy.utils.HeadFile(ws / "gwt.ucn", text="CONCENTRATION").get_data()[0]
    return np.where(np.abs(conc) > 1e29, np.nan, conc)


def build_mt3dms(ws, subset):
    mf = flopy.modflow.Modflow("flow", model_ws=ws, exe_name=MF2005)
    flopy.modflow.ModflowDis(
        mf,
        nlay=nlay,
        nrow=nrow,
        ncol=ncol,
        delr=delr,
        delc=delc,
        top=top,
        botm=botm,
        nper=1,
        perlen=perlen,
        nstp=1,
        steady=True,
    )
    ibound = np.ones((nlay, nrow, ncol), dtype=int)
    ibound[0, :, 0] = -1
    ibound[0, :, -1] = -1
    strt = np.full((nlay, nrow, ncol), hwest)
    strt[0, :, -1] = heast
    flopy.modflow.ModflowBas(mf, ibound=ibound, strt=strt)
    flopy.modflow.ModflowLpf(mf, hk=hk, laytyp=0, ipakcb=53)
    flopy.modflow.ModflowRch(mf, rech=rech)
    flopy.modflow.ModflowWel(mf, stress_period_data={0: [[0, *wel_cell, wel_rate]]})
    flopy.modflow.ModflowPcg(mf, hclose=1e-8, rclose=1e-6)
    flopy.modflow.ModflowOc(mf)
    flopy.modflow.ModflowLmt(mf, output_file_name="mt3d_link.ftl")
    mf.write_input()
    run([MF2005, "flow.nam"], ws, "Normal termination")

    mt = flopy.mt3d.Mt3dms("trans", model_ws=ws, exe_name=MT3DMS, modflowmodel=mf)
    icbund = np.ones((nlay, nrow, ncol), dtype=int)
    if subset:
        icbund[0] = subdomain().astype(int)
    sconc = np.zeros((nlay, nrow, ncol))
    for i, j in source_cells():
        icbund[0, i, j] = -1
        sconc[0, i, j] = csource
    flopy.mt3d.Mt3dBtn(
        mt,
        icbund=icbund,
        prsity=porosity,
        sconc=sconc,
        cinact=1e30,
        thkmin=0.01,
        nper=1,
        perlen=perlen,
        nstp=1,
        tsmult=1.0,
        dt0=0.0,
        mxstrn=50000,
        nprs=1,
        timprs=[perlen],
    )
    flopy.mt3d.Mt3dAdv(mt, mixelm=-1, percel=0.75)
    flopy.mt3d.Mt3dDsp(mt, al=alh, trpt=ath / alh, trpv=ath / alh, dmcoef=0.0)
    flopy.mt3d.Mt3dSsm(mt)
    flopy.mt3d.Mt3dGcg(mt, mxiter=1, iter1=200, isolve=3, cclose=1e-8)
    mt.write_input()
    run([MT3DMS, "trans.nam"], ws, "Program completed")
    conc = flopy.utils.UcnFile(ws / "MT3D001.UCN").get_data()[0]
    return np.where(np.abs(conc) > 1e29, np.nan, conc)


def mt3dms_budget(ws):
    """Return the last line of the MT3DMS mass budget summary file."""
    lines = (ws / "MT3D001.MAS").read_text().splitlines()
    return lines[-1]


def mf6_budget(ws):
    pct = None
    for line in (ws / "gwt.lst").read_text().splitlines():
        if "PERCENT DISCREPANCY" in line:
            pct = float(line.split()[-1])
    return pct


def main():
    results = {}
    for code, builder in (("mf6", build_mf6), ("mt3dms", build_mt3dms)):
        for case, subset in (("full", False), ("subset", True)):
            ws = WS / f"{code}_{case}"
            shutil.rmtree(ws, ignore_errors=True)
            ws.mkdir(parents=True)
            results[(code, case)] = builder(ws, subset)
            print(f"ran {code} {case}")
    np.savez_compressed(
        HERE / "results.npz", **{f"{c}_{k}": v for (c, k), v in results.items()}
    )

    active = subdomain()
    east = sub_cols[1] - 1
    for code in ("mf6", "mt3dms"):
        full, sub = results[(code, "full")], results[(code, "subset")]
        d = np.abs(sub[active] - full[active])
        dw = np.abs(sub[:, : east - 9][active[:, : east - 9]]
                    - full[:, : east - 9][active[:, : east - 9]])
        print(f"{code}: max |subset - full| in subdomain {np.nanmax(d):.3f} mg/L; "
              f"more than 10 columns from the east edge {np.nanmax(dw):.3f} mg/L")
        print(f"{code}: east-edge column max, full {np.nanmax(full[:, east]):.2f}, "
              f"subset {np.nanmax(sub[:, east]):.2f} mg/L")
    print("mf6 subset percent discrepancy", mf6_budget(WS / "mf6_subset"))
    print("mf6 full percent discrepancy", mf6_budget(WS / "mf6_full"))
    print("mt3dms subset mass budget:", mt3dms_budget(WS / "mt3dms_subset"))
    print("mt3dms full mass budget:", mt3dms_budget(WS / "mt3dms_full"))

    plot(results)


def plot(results):
    full_edge = [patheffects.Stroke(linewidth=3.5, foreground="black"),
                 patheffects.Normal()]
    csub_color = "#00d5ff"
    levels_c = [1.0, 10.0, 50.0]
    grid = flopy.discretization.StructuredGrid(
        delc=np.full(nrow, delc), delr=np.full(ncol, delr)
    )
    x0, x1 = sub_cols[0] * delr, sub_cols[1] * delr
    y0, y1 = (nrow - sub_rows[1]) * delc, (nrow - sub_rows[0]) * delc
    xbox = [x0, x1, x1, x0, x0]
    ybox = [y0, y0, y1, y1, y0]
    titles = {"mf6": "MODFLOW 6 GWT, PR 2986 (IDOMAIN)",
              "mt3dms": "MT3DMS (ICBUND)"}

    with styles.USGSMap():
        fig, axd = plt.subplot_mosaic(
            [["mf6", "cbar"], ["mt3dms", "cbar"], ["L", "."]],
            figsize=(7.0, 6.6),
            width_ratios=[1.0, 0.03],
            height_ratios=[1.0, 1.0, 0.22],
            layout="constrained",
        )
        for letter, code in zip("AB", ("mf6", "mt3dms")):
            ax = axd[code]
            full, sub = results[(code, "full")], results[(code, "subset")]
            pmv = flopy.plot.PlotMapView(modelgrid=grid, ax=ax)
            pc = pmv.plot_array(np.where(sub >= 0.1, sub, np.nan), cmap="viridis",
                                vmin=0.0, vmax=csource)
            pc.set_in_layout(False)
            cs = pmv.contour_array(full, levels=levels_c, colors="white",
                                   linewidths=2.0)
            cs.set_path_effects(full_edge)
            pmv.contour_array(sub, levels=levels_c, colors=csub_color,
                              linewidths=1.2, linestyles="dashed")
            ax.plot(xbox, ybox, color="red", lw=1.5)
            ax.set_xlim(400.0, 3400.0)
            ax.set_ylim(950.0, 2150.0)
            ax.set_aspect("equal")
            styles.heading(ax, letter=letter, heading=titles[code])
            styles.xlabel(ax, "Distance east, in meters")
            styles.ylabel(ax, "Distance north, in meters")
        cb = fig.colorbar(pc, cax=axd["cbar"])
        cb.set_label("Concentration in the subdomain run,\nin milligrams per liter")
        ax = axd["L"]
        ax.set_axis_off()
        handles = [
            Line2D([], [], color="red", lw=1.5, label="Transport subdomain"),
            Line2D([], [], color="white", lw=2.0, path_effects=full_edge,
                   label="1, 10, and 50 mg/L, full domain"),
            Line2D([], [], color=csub_color, lw=1.2, ls="dashed",
                   label="1, 10, and 50 mg/L, subdomain"),
        ]
        leg = styles.graph_legend(ax, handles=handles,
                                  labels=[h.get_label() for h in handles],
                                  loc="center", ncol=3, borderaxespad=0.0)
        leg.set_in_layout(False)
        fig.align_labels()
        out = HERE / "pr2986_mt3dms_icbund.png"
        fig.savefig(out, dpi=200)
        print(f"wrote {out}")


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1] == "--plot":
        d = np.load(HERE / "results.npz")
        plot({tuple(k.split("_", 1)): d[k] for k in d.files})
    else:
        main()
