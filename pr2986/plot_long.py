"""Plot the subdomain runs at 40 years and the center-line profiles at 10, 20, and 40 years."""

import pathlib

import flopy
import flopy.plot.styles as styles
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import ListedColormap
from matplotlib.lines import Line2D

from compare import csource, delc, delr, ncol, nrow, sub_cols, sub_rows

HERE = pathlib.Path(__file__).resolve().parent
ROW = 68  # plume center line
YEARS = (10, 20, 40)
MAP_YEARS = 40


def load(nyears):
    name = "results.npz" if nyears == 10 else f"results_{nyears}yr.npz"
    d = np.load(HERE / name)
    return {code: d[f"{code}_subset"] for code in ("mf6", "mt3dms")}


def main():
    res = {n: load(n) for n in YEARS}
    grid = flopy.discretization.StructuredGrid(
        delc=np.full(nrow, delc), delr=np.full(ncol, delr)
    )
    x0, x1 = sub_cols[0] * delr, sub_cols[1] * delr
    y0, y1 = (nrow - sub_rows[1]) * delc, (nrow - sub_rows[0]) * delc
    xbox = [x0, x1, x1, x0, x0]
    ybox = [y0, y0, y1, y1, y0]
    yrow = (nrow - ROW - 0.5) * delc
    xc = (np.arange(ncol) + 0.5) * delr
    cmap = ListedColormap(plt.get_cmap("viridis")(np.linspace(0, 1, 256)))
    cmap.set_over("red")
    titles = {"mf6": "MODFLOW 6 GWT, PR 2986 (IDOMAIN = 0 outside)",
              "mt3dms": "MT3DMS (ICBUND = 0 outside)"}
    colors = {"mf6": "black", "mt3dms": "#d62728"}
    styles_n = {10: ":", 20: "--", 40: "-"}

    with styles.USGSMap():
        fig, axd = plt.subplot_mosaic(
            [["mf6", "cbar"], ["mt3dms", "cbar"], ["prof", "."], ["L", "."]],
            figsize=(6.0, 9.4),
            width_ratios=[1.0, 0.03],
            height_ratios=[1.0, 1.0, 0.9, 0.3],
            layout="constrained",
        )
        for letter, code in zip("AB", ("mf6", "mt3dms")):
            ax = axd[code]
            c = res[MAP_YEARS][code]
            pmv = flopy.plot.PlotMapView(modelgrid=grid, ax=ax)
            pc = pmv.plot_array(np.where(c >= 0.1, c, np.nan), cmap=cmap,
                                vmin=0.0, vmax=csource)
            pc.set_in_layout(False)
            cs = pmv.contour_array(c, levels=[1.0, 10.0, 50.0], colors="black",
                                   linewidths=0.8)
            ax.clabel(cs, fmt="%.0f", fontsize=6)
            ax.plot(xbox, ybox, color="red", lw=1.5)
            ax.axhline(yrow, color="white", lw=0.6, ls="--")
            ax.set_xlim(x0 - 100.0, x1 + 100.0)
            ax.set_ylim(y0 - 50.0, y1 + 50.0)
            ax.set_aspect("equal")
            styles.heading(ax, letter=letter,
                           heading=f"{titles[code]}, {MAP_YEARS} years")
            styles.xlabel(ax, "Distance east, in meters")
            styles.ylabel(ax, "Distance north, in meters")
        cb = fig.colorbar(pc, cax=axd["cbar"], extend="max")
        cb.set_label("Concentration, in milligrams per liter\n"
                     "(red is above the 100 mg/L source)")

        ax = axd["prof"]
        for code in ("mf6", "mt3dms"):
            for n in YEARS:
                c = res[n][code][ROW]
                ax.plot(xc, c, color=colors[code], ls=styles_n[n], lw=1.0)
        ax.axvline(x1, color="red", lw=1.5)
        ax.axhline(csource, color="gray", lw=0.6)
        ax.set_yscale("log")
        ax.set_xlim(x0, x1 + 100.0)
        ax.set_ylim(1.0, 1.0e4)
        styles.heading(ax, letter="C", heading="Concentration along the dashed line in A and B")
        styles.xlabel(ax, "Distance east, in meters")
        styles.ylabel(ax, "Concentration, in\nmilligrams per liter")

        ax = axd["L"]
        ax.set_axis_off()
        handles = [
            Line2D([], [], color="red", lw=1.5, label="Transport subdomain"),
            Line2D([], [], color="black", lw=0.8, label="Concentration contour (A, B)"),
            Line2D([], [], color=colors["mf6"], lw=1.0, label="PR 2986 (C)"),
            Line2D([], [], color=colors["mt3dms"], lw=1.0, label="MT3DMS (C)"),
        ] + [
            Line2D([], [], color="gray", lw=1.0, ls=styles_n[n], label=f"{n} years (C)")
            for n in YEARS
        ]
        leg = styles.graph_legend(ax, handles=handles,
                                  labels=[h.get_label() for h in handles],
                                  loc="center", ncol=3, borderaxespad=0.0)
        leg.set_in_layout(False)
        fig.align_labels()
        out = HERE / "pr2986_mt3dms_long.png"
        fig.savefig(out, dpi=200, transparent=False, facecolor="white")
        print(f"wrote {out}")


if __name__ == "__main__":
    main()
