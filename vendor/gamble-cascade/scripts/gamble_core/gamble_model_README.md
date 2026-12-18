# `gamble_model/` — project model specs

cascadinggamble owns the **data** and the **spec**; `gamble-core` owns the **model code**.

Each project contributes a *specification*, not a pipeline:

```
scripts/<PROJECT>/gamble_model/
  spec.R    the model specification for this project  <- the file you edit
  run.R     three-line wrapper (calls the shared runner)
```

All orchestration lives in `scripts/gamble_model_run.R`, which loads the spec, applies its
environment, and delegates to `scripts/run_prior_nested_cut.R`. Nothing is duplicated per project.

## Running

```bash
Rscript scripts/gamble_model_run.R --project BIOCLIMA_CAPRI
Rscript scripts/BIOCLIMA_CAPRI/gamble_model/run.R --smoke     # equivalent
```

Flags (`--smoke`, `--from-scratch`, `--design-only`) are forwarded to the engine unchanged.

## Overriding without editing

Anything already set in the environment **wins** over the spec, and the runner prints what it kept:

```bash
NCUT_NITER=800 NCUT_CHAINS=1 Rscript scripts/AGMIP/gamble_model/run.R
```

## What belongs in a spec

The project's **deviations and model choices** — resolution, grouping key, sampler settings, and
which `gamble-core` options are enabled.

What does *not* belong: the branch's class columns, LUM lineage and organic flag. Those live in
`run_prior_nested_cut.R`'s `BRANCH_ENV` and are selected by `$branch`. Repeating them here would
create two sources of truth that drift.

## Code root

`GAMBLE_HOME` selects the model code, default `../gamble-core` (the live checkout, not the
submodule — see the header of `run_prior_nested_cut.R` for why that still matters).

## Current specs

| project | branch | resolution | grouping |
|---|---|---|---|
| `AGMIP` | AGMIP | 10 km | NUTS3 |
| `BIOCLIMA_CAPRI` | BIOCLIMA | 5 km (CAPRI native) | CAPRI_NUTS |
| `BMLEH_Los1_CAPRI` | **unconfirmed** | unconfirmed | unconfirmed |

`BMLEH_Los1_CAPRI` deliberately `stop()`s until someone confirms its branch: it is CAPRI-based but
absent from the Snakefile `MODELS` block, and a silently wrong branch yields a plausible-looking
fit against the wrong class scheme.
