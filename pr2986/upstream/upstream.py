"""Upstream boundary treatments for a reduced transport domain (PR 2986).

Uniform flow from west to east through a strip. The transport domain excludes
the ten western columns, so water enters it across its west edge. Each case
applies a different treatment at the first or second column of the transport
domain, in rows 16 to 24, and is compared with a full-domain reference in which
the water entering that edge carries the source concentration.
"""

import os
import pathlib
import subprocess

import flopy
import flopy.plot.styles as styles
import matplotlib.pyplot as plt
import numpy as np

HERE = pathlib.Path(__file__).resolve().parent
WS = HERE / "runs"
MF6 = os.environ["MF6_TSP_EXE"]

# grid and flow, in meters and days
nlay, nrow, ncol = 1, 41, 100
delr = delc = 10.0
top, botm = 10.0, 0.0
hk = 50.0
hwest, heast = 11.0, 10.0
porosity = 0.25

# transport
alh, ath = 10.0, 1.0
perlen, nstp = 3000.0, 120
c0 = 100.0
cback = 50.0
icol0 = 10  # first column of the transport domain
rows = range(15, 24)  # rows of the upstream source, 16 to 24

# Darcy flux and the inflow to one cell across the west edge
qdarcy = hk * (hwest - heast) / ((ncol - 1) * delr)
qcell = qdarcy * delc * (top - botm)

# every subset case except "back" and "bullet" holds the inflow edge (column 1)
# at 0 mg/L wherever no other value is given, as the reference's upstream water
CASES = {
    "ref": "Reference: full domain,\nCNC {c0:g} mg/L west of the edge",
    "ssm1": "SSM CINFLOW {c0:g} mg/L in column 1,\nrest of column 1 at 0 mg/L",
    "cnc1": "CNC {c0:g} mg/L in column 1,\nrest of column 1 at 0 mg/L",
    "cnc2": "CNC {c0:g} mg/L in column 2,\nall of column 1 at 0 mg/L",
    "ssmrows": "SSM CINFLOW {c0:g} mg/L in column 1,\nrest of column 1 not specified",
    "bullet": "CNC {c0:g} mg/L in column 1,\nrest of column 1 not specified",
    "strt1": "Starting {c0:g} mg/L in column 1,\nrest of column 1 at 0 mg/L",
    "strt2": "Starting {c0:g} mg/L in column 2,\nall of column 1 at 0 mg/L",
    "src1": "SRC {c0:g} mg/L x inflow in column 1,\nrest of column 1 at 0 mg/L",
    "back": "Background {cb:g} mg/L,\nno boundary package",
    "cnc0_1": "Background {cb:g} mg/L,\nall of column 1 at 0 mg/L",
    "cnc0_2": "Background {cb:g} mg/L,\nall of column 2 at 0 mg/L",
}


def write_cinflow(path, rest):
    """Append the prototype SSM GRIDDATA block (flopy does not know CINFLOW)."""
    lines = ["", "BEGIN griddata", "  cinflow", "    INTERNAL FACTOR 1.0"]
    for i in range(nrow):
        vals = [1.0e30] * ncol
        vals[icol0] = c0 if i in rows else rest
        lines.append("      " + " ".join(f"{v:g}" for v in vals))
    lines.append("END griddata")
    with open(path, "a") as f:
        f.write("\n".join(lines) + "\n")


def build(name):
    ws = WS / name
    sim = flopy.mf6.MFSimulation(sim_name=name, sim_ws=ws, exe_name=MF6)
    flopy.mf6.ModflowTdis(
        sim, time_units="DAYS", nper=1, perioddata=[(perlen, nstp, 1.0)]
    )
    gwf = flopy.mf6.ModflowGwf(sim, modelname="gwf")
    ims = flopy.mf6.ModflowIms(
        sim, outer_dvclose=1e-9, inner_dvclose=1e-9, filename="gwf.ims"
    )
    sim.register_ims_package(ims, ["gwf"])
    flopy.mf6.ModflowGwfdis(
        gwf, nlay=nlay, nrow=nrow, ncol=ncol, delr=delr, delc=delc, top=top,
        botm=botm,
    )
    flopy.mf6.ModflowGwfnpf(gwf, icelltype=0, k=hk, save_specific_discharge=True)
    flopy.mf6.ModflowGwfic(gwf, strt=hwest)
    chd = [((0, i, 0), hwest) for i in range(nrow)]
    chd += [((0, i, ncol - 1), heast) for i in range(nrow)]
    flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
    flopy.mf6.ModflowGwfoc(
        gwf, budget_filerecord="gwf.cbc", saverecord=[("BUDGET", "LAST")]
    )

    gwt = flopy.mf6.ModflowGwt(sim, modelname="gwt")
    imst = flopy.mf6.ModflowIms(
        sim, outer_dvclose=1e-6, inner_dvclose=1e-8, outer_maximum=50, inner_maximum=200,
        linear_acceleration="BICGSTAB",
        filename="gwt.ims",
    )
    sim.register_ims_package(imst, ["gwt"])
    idomain = np.ones((nlay, nrow, ncol), dtype=int)
    if name != "ref":
        idomain[:, :, :icol0] = 0
    flopy.mf6.ModflowGwtdis(
        gwt, nlay=nlay, nrow=nrow, ncol=ncol, delr=delr, delc=delc, top=top,
        botm=botm, idomain=idomain,
    )
    strt = np.zeros((nlay, nrow, ncol))
    if name in ("back", "cnc0_1", "cnc0_2"):
        strt[:, :, icol0:] = cback
    if name == "strt1":
        strt[0, list(rows), icol0] = c0
    if name == "strt2":
        strt[0, list(rows), icol0 + 1] = c0
    flopy.mf6.ModflowGwtic(gwt, strt=strt)
    flopy.mf6.ModflowGwtadv(gwt, scheme="TVD")
    flopy.mf6.ModflowGwtdsp(gwt, alh=alh, ath1=ath)
    flopy.mf6.ModflowGwtmst(gwt, porosity=porosity)
    flopy.mf6.ModflowGwtssm(gwt)
    edge_rest = [((0, i, icol0), 0.0) for i in range(nrow) if i not in rows]
    edge_all = [((0, i, icol0), 0.0) for i in range(nrow)]
    source1 = [((0, i, icol0), c0) for i in rows]
    source2 = [((0, i, icol0 + 1), c0) for i in rows]
    cnc = {
        "ref": [((0, i, icol0 - 1), c0) for i in rows],
        "cnc1": source1 + edge_rest,
        "cnc2": source2 + edge_all,
        "strt1": edge_rest,
        "strt2": edge_all,
        "src1": edge_rest,
        "cnc0_1": edge_all,
        "cnc0_2": [((0, i, icol0 + 1), 0.0) for i in range(nrow)],
        "bullet": source1,
    }.get(name)
    if cnc is not None:
        flopy.mf6.ModflowGwtcnc(gwt, stress_period_data=cnc)
    if name == "src1":
        src = [((0, i, icol0), qcell * c0) for i in rows]
        flopy.mf6.ModflowGwtsrc(gwt, stress_period_data=src)
    obs = [(f"c{j}", "CONCENTRATION", (0, 19, icol0 + j)) for j in (0, 1, 10)]
    flopy.mf6.ModflowUtlobs(
        gwt, continuous={("gwt.obs", "binary"): obs}, filename="gwt.obs"
    )
    flopy.mf6.ModflowGwtoc(
        gwt, concentration_filerecord="gwt.ucn",
        saverecord=[("CONCENTRATION", "LAST")],
    )
    flopy.mf6.ModflowGwfgwt(
        sim, exgtype="GWF6-GWT6", exgmnamea="gwf", exgmnameb="gwt"
    )
    sim.write_simulation(silent=True)
    if name in ("ssm1", "ssmrows"):
        write_cinflow(ws / "gwt.ssm", rest=0.0 if name == "ssm1" else 1.0e30)
    proc = subprocess.run([MF6], cwd=ws, capture_output=True, text=True)
    if "Normal termination" not in proc.stdout:
        print(proc.stdout[-2000:])
        raise RuntimeError(name)
    conc = flopy.utils.HeadFile(ws / "gwt.ucn", text="CONCENTRATION").get_data()[0]
    obsv = flopy.utils.Mf6Obs(ws / "gwt.obs", isBinary=True).get_data()
    return conc, obsv


def main():
    res = {name: build(name) for name in CASES}
    np.savez(HERE / "results.npz", **{k: v[0] for k, v in res.items()})
    x = (np.arange(ncol) + 0.5) * delr
    y = (np.arange(nrow)[::-1] + 0.5) * delc
    with styles.USGSMap():
        fig, axes = plt.subplots(4, 3, figsize=(7.5, 7.8), sharex=True, sharey=True,
                                 layout="constrained")
        levels = np.linspace(0, 200, 21)
        for ax, (name, label) in zip(axes.flat, CASES.items()):
            c = np.ma.masked_where((np.abs(res[name][0]) > 1e29) | (res[name][0] < 0.01), res[name][0])
            cf = ax.contourf(x, y, c, levels=levels, cmap="viridis", extend="max")
            ax.contour(x, y, c, levels=[1, 10], colors="white", linewidths=0.5)
            ax.axvline(icol0 * delr, color="k", lw=0.8, ls="--")
            ax.set_aspect("equal")
            ax.set_title(label.format(c0=c0, cb=cback), fontsize=8)
        for ax in axes[-1]:
            ax.set_xlabel("x, in meters")
        for ax in axes[:, 0]:
            ax.set_ylabel("y, in meters")
        fig.colorbar(cf, ax=axes, location="bottom", shrink=0.5, aspect=30,
                     label="Concentration, in mg/L")
        fig.savefig(HERE / "upstream_maps.png", dpi=200, transparent=False)

        fig, axes = plt.subplots(4, 3, figsize=(7.5, 7.8), sharex=True,
                                 layout="constrained")
        for ax, (name, label) in zip(axes.flat, CASES.items()):
            o = res[name][1]
            for key, lab in (("C0", "column 1"), ("C1", "column 2"),
                             ("C10", "column 11")):
                ax.plot(o["totim"], o[key], label=lab)
            if name != "src1":
                ax.set_ylim(-5, 105)
            ax.set_title(label.format(c0=c0, cb=cback), fontsize=8)
        for ax in axes[-1]:
            ax.set_xlabel("Time, in days")
        for ax in axes[:, 0]:
            ax.set_ylabel("Concentration,\nin mg/L")
        h, lab = axes[0, 0].get_legend_handles_labels()
        fig.legend(h, lab, loc="outside lower center", ncol=3, fontsize=8)
        fig.savefig(HERE / "upstream_series.png", dpi=200, transparent=False)


if __name__ == "__main__":
    main()
