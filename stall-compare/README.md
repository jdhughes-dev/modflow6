# ATS stall comparison scripts

Scripts used to evaluate the `ATS_STALL_ITERATIONS` prototype; not for merging.
Model directories come from modflow6-testmodels and modflow6-examples.

- `compare.py <mf6> <outdir> <model dir> ...`: copies each model per configuration
  (OUTER_MAXIMUM 100 or 20, stall check off or m = 3, 5), adds the same ATS file and
  CSV_OUTER_OUTPUT, runs them, and writes `results.csv`.
- `evaluate.py <runs dir> ...`: scores stall rules offline on the OUTER_MAXIMUM 100 histories.
- `failures.py <workspace> ...`: describes failed step attempts and scores the
  steady-phase rule (same location and sign, ratio spread 0.02 over 8 iterations).
- `relax.py`: reruns cases with under-relaxation or backtracking off.
- `convert.py`, `compare2.py`: reruns with LAK IMPLICIT, or with SFR replaced by RIV/DRN
  at a saved SFR stage.
