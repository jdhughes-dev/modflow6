"""Run the subdomain cases of compare.py for a longer time.

Usage: python run_long.py NYEARS
"""

import shutil
import sys

import numpy as np

import compare

nyears = int(sys.argv[1])
compare.nyears = nyears
compare.perlen = 365.25 * nyears
compare.nstp = 12 * nyears

out = {}
for code, builder in (("mf6", compare.build_mf6), ("mt3dms", compare.build_mt3dms)):
    ws = compare.WS / f"{code}_subset_{nyears}yr"
    shutil.rmtree(ws, ignore_errors=True)
    ws.mkdir(parents=True)
    out[f"{code}_subset"] = builder(ws, True)
    print(f"ran {code} {nyears} years")
np.savez_compressed(compare.HERE / f"results_{nyears}yr.npz", **out)

east = compare.sub_cols[1] - 1
for code in ("mf6", "mt3dms"):
    c = out[f"{code}_subset"]
    print(f"{code}: max in subdomain {np.nanmax(c):.1f} mg/L; "
          f"centerline row 68 cols 94-99 "
          + " ".join(f"{v:6.1f}" for v in c[68, east - 5 : east + 1]))
print("mt3dms budget:", compare.mt3dms_budget(compare.WS / f"mt3dms_subset_{nyears}yr"))
