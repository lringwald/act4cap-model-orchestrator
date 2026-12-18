# Vendored: gamble-core predictor code (read-only, hash-locked)

Prediction code for the `gamble_predictor` object (gamble-core prod line). Copied byte for byte from
the commit below with `git show <commit>:<path>`. Never edit these files here: a fix goes into
gamble-core, then this copy is replaced from the new commit and `MANIFEST.csv` is regenerated.

| Field | Value |
| :--- | :--- |
| Source repository | `lringwald/gamble-core` |
| Branch | `main` |
| Commit | `2ceb3aa1434adf8fa640f83ab36eceb5fd68b8cb` (2026-12-03: optional `lag_weights` for sub-units of one lag cell) |
| Copied | 2026-12-03 |
| Previous copy | `d1363e62c79dfd4cd8d1f957425568499fe43edd` (`lringwald/gamble-paper-zest`, branch `fix/slab-c2-max-auto`), 2026-12-01 |

`MANIFEST.csv` lists the files and their SHA-256 (line endings normalized to LF before hashing).
`scripts/gamble_core/load_gamble_predictor_code.R` recomputes the hashes before sourcing and stops on
any mismatch, then records the commit and hashes in the run manifest.

**Not vendored:** `codes/mnl_aux_func.R` and `codes/mnlogit_rcpp_sym.R` are needed only to BUILD a
predictor object (`build_gamble_predictor()`), not to `predict()` from one. Prediction uses only
the three files here (plus `data.table`, and `Rcpp`/`RcppArmadillo` for `draw = "all"` with `probs`).

**Change d1363e6 -> 2ceb3aa:** `predict()`, `gamble_design()`, `mundlak_group_means()` and `lag_columns()` gain
`lag_weights` / `weights` (default NULL = the unweighted mean of sub-unit shares per lag cell, unchanged
behaviour); `spatial_lag_composition(agg = "wmean")` now stops without a valid weight column. Callers that do not
pass the argument (LAMASUS_GLOBIOM) get the same results. `mnlogit_rcpp_sym.R` (not vendored) also changed in
that range; `mnl_aux_func.R` did not.

**Why a vendored copy and not a submodule** (decision recorded 2026-12-01; open for review): the source
commit lived on a fix branch of a private paper repository, not on gamble-core `main`. Since 2ceb3aa it is on
gamble-core `main`, so the switch to the bumped `external/gamble-core` submodule is now possible (not yet done). The pipeline
rulebook (Principle 5.4) forbids pinning a submodule to a commit outside the dependency's main or
release branch. Prediction needs three files. Once the predictor code is merged into gamble-core
`main`, replace this copy with the `external/gamble-core` submodule bumped to that commit, and point
`gamble_predictor_code_dir` in `config.R` at it.
