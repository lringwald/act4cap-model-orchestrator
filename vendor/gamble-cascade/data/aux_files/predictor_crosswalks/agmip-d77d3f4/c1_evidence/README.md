# C.1 evidence for agmip-d77d3f4

`beta_rotated.rds` (with `c1_hard`) and `report.md` regenerated 2026-12-14 by gamble-core `d1363e6`
`postprocess/model_report.R` (exported with `git archive`) on a copy of `output/prod_fits/agmip-d77d3f4`
(posterior unchanged; the fit folder's own `beta_rotated.rds` predates the `c1_hard` column). Design dump
`pixel_model_inputs_AGMIP.rds` (SHA-256 `9eb185ca…41c7`), `REPORT_PROJECT=AGMIP`.

Result: held-out McFadden 0.2949, log_lik Rhat 1.001; C.1 **hard**: 1 of 3,273 parameters (mu, `MDL_log1p_Pop`
for the outcome `CRP.PRM`, Rhat 1.11), 507 soft; 416 of 299,520 rotated rows `c1_hard` (all transitions into
CRP.PRM). The downscaling refuses this predictor unless `AGMIP_ALLOW_C1_HARD=1` (logged; results interim).
