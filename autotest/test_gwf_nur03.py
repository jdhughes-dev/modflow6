"""
Backtracking of steps changed by Newton under-relaxation, for a hilly
unconfined aquifer that discharges to drains at land surface.

Cases:
  - nur_backtrack : converges in 250 outer iterations or less.
"""

import flopy
import numpy as np
import pytest
from framework import TestFramework

cases = ["nur_backtrack"]
nrow = ncol = 40
delr = delc = 250.0
thickness = 50.0
recharge = 1e-6
nouter = 250


def get_data():
    """Return land surface and hydraulic conductivity."""
    x, y = np.meshgrid(np.arange(ncol), np.arange(nrow))
    top = 100.0 + 10.0 * (
        np.sin(4.0 * np.pi * x / ncol + 2) * np.cos(3.0 * np.pi * y / nrow) + x / ncol
    )
    top += 60.0 * np.random.default_rng(2).random((nrow, ncol))
    k11 = np.where(np.sin(x / 3 + 2) * np.cos(y / 4) > 0.2, 1000.0, 0.5)
    return top, k11


def build_models(idx, test):
    name = cases[idx]
    top, k11 = get_data()
    sim = flopy.mf6.MFSimulation(sim_name=name, sim_ws=test.workspace, exe_name="mf6")
    flopy.mf6.ModflowTdis(sim)
    flopy.mf6.ModflowIms(
        sim,
        print_option="ALL",
        outer_maximum=nouter,
        outer_dvclose=1e-3,
        backtracking_number=20,
        backtracking_tolerance=1.05,
        backtracking_reduction_factor=0.1,
        backtracking_residual_limit=1e-3,
        inner_maximum=200,
        inner_dvclose=1e-6,
        rcloserecord=1e-4,
        linear_acceleration="BICGSTAB",
    )
    gwf = flopy.mf6.ModflowGwf(
        sim,
        modelname=name,
        newtonoptions="NEWTON UNDER_RELAXATION",
        save_flows=True,
    )
    flopy.mf6.ModflowGwfdis(
        gwf,
        nrow=nrow,
        ncol=ncol,
        delr=delr,
        delc=delc,
        top=top,
        botm=top - thickness,
    )
    flopy.mf6.ModflowGwfnpf(gwf, icelltype=1, k=k11)
    flopy.mf6.ModflowGwfic(gwf, strt=top + 0.01)
    flopy.mf6.ModflowGwfrcha(gwf, recharge=recharge)
    drn_spd = [
        ((0, i, j), top[i, j], delr * delc * k11[i, j])
        for i in range(nrow)
        for j in range(ncol)
    ]
    flopy.mf6.ModflowGwfdrn(gwf, stress_period_data=drn_spd)
    flopy.mf6.ModflowGwfoc(
        gwf,
        budget_filerecord=f"{name}.cbc",
        head_filerecord=f"{name}.hds",
        saverecord=[("HEAD", "ALL"), ("BUDGET", "ALL")],
    )
    return sim, None


def check_output(idx, test):
    gwf = test.sims[0].get_model()
    drn = gwf.output.budget().get_data(text="DRN")[0]["q"].sum()
    rch = recharge * delr * delc * nrow * ncol
    assert np.isclose(-drn, rch, rtol=1e-3), f"drain {-drn}, recharge {rch}"


@pytest.mark.parametrize("idx, name", enumerate(cases))
def test_mf6model(idx, name, function_tmpdir, targets):
    test = TestFramework(
        name=name,
        workspace=function_tmpdir,
        targets=targets,
        build=lambda t: build_models(idx, t),
        check=lambda t: check_output(idx, t),
    )
    test.run()
