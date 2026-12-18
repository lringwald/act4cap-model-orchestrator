# Act4Cap Pipeline Data & Script Lineage Document (`PIPELINE_LINEAGE.md`)

This document provides the formal, end-to-end data provenance and script execution specification for the **Act4Cap Integrated Modelling Orchestrator**, in strict compliance with the **Data Integrity Rulebook** (`data-integrity.md`) and **Data Pipelines Rulebook** (`data-pipelines.md`) from [`agent-rules-hub`](https://github.com/lringwald/agent-rules-hub).

---

## 1. Pipeline Architecture & Flow Map

```mermaid
flowchart TD
    subgraph S0 ["Stage 0: Pipeline Orchestration & Rulebook Pin Check"]
        R0["https://github.com/lringwald/agent-rules-hub\n(.rules-hub submodule, pinned)"] --> U0["tools/check_rules.sh\nR/check_rules.R\n(read-only pin check)"]
        AG[".agents/rules/ & .claude/rules/"] --> U0
        CFG["config/knobs.json\ndocs/routine_config.schema.json"] --> ORC["entrypoint.sh\nR/orchestrator.R"]
    end

    subgraph S1 ["Stage 1: Macro-Economic Model Input Sourcing"]
        RAW1["W:/ACT4CAP-model-pipeline/00_inputs/macro_models/ (Windows)\n/mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/macro_models/ (Cluster)"] --> M1["R/cascade_interface.R\n(resolve_macro_model_vintage)"]
        M1 --> V1["Resolved Macro Vintages\n(GLOBIOM, CAPRI, IMAGE, MAGNET, CLUMONDO)"]
    end

    subgraph S2 ["Stage 2: Spatial Mediation & Downscaling (Cascade Interface)"]
        V1 --> DS1["run_act4cap_cascade_downscaling()\nR/cascade_interface.R"]
        PRE["Earlier downscaling outputs\n(act4cap_downscale_stamp.json)"] -.->|Reused only with an identical stamp:\ncode state + input sha256 + settings| DS1
        ENG["vendor/gamble-cascade / /app/gamble-cascade\n(Multi-tier Constrained Downscaling Solver)"] --> DS1
        DS1 --> DPARQ["gamble-cascade/DS_ACT4CAP_AgMIP_<tag>_lu_<scenario>.parquet\nDS_ACT4CAP_AgMIP_<tag>_luc_<scenario>.parquet\n(EEA EPSG:3035 Master Grid, Atomic Parquet)"]
    end

    subgraph S3A ["Stage 3A: SWAT+ Water Quality Post-Processing"]
        DPARQ --> SW1["run_act4cap_swat_postprocess()\nR/swat_interface.R"]
        SWTK["02_postmodels/swatplus/\n(default_hru_shp/ & 0_run_pipeline.py)"] --> SW1
        SW1 --> SWCSV["water_quality/swat_plus_water_quality_summary_<tag>.csv"]
        SW1 --> SWPARQ["water_quality/swat_plus_cells_<tag>.parquet"]
        SW1 --> SWTIF["water_quality/rasters/swat_<tag>_*.tif"]
    end

    subgraph S3B ["Stage 3B: ACT4CAPbiodiversity Ecological Assessment"]
        DPARQ --> BL1["run_act4cap_biodiversity_postprocess()\nR/biodiversity_interface.R"]
        BII_DAT["vendor/ACT4CAPbiodiversity/data/bii_coefs.rda\nvendor/ACT4CAPbiodiversity/data/f_nf_share_SimU.rda\nvendor/ACT4CAPbiodiversity/data/pot_npp_SimU.rda\nvendor/ACT4CAPbiodiversity/data/agmip_lc_class.rda"] --> BL1
        CSAR_DAT["vendor/ACT4CAPbiodiversity/data/csar_coefs.rda\nvendor/ACT4CAPbiodiversity/data/eco_map_SimU.rda"] --> BL1
        GRID_MAP["data/aux_files/one_kmID_master_mapping_*.parquet\n(Master Grid ns <-> SimUID crosswalk)"] --> BL1
        BL1 --> BLBII["biodiversity/biodiversity_link_bii_summary_<tag>.csv"]
        BL1 --> BLCSAR["biodiversity/biodiversity_link_csar_summary_<tag>.csv"]
        BL1 --> BLPARQ["biodiversity/biodiversity_link_cells_<tag>.parquet"]
        BL1 --> BLTIF["biodiversity/rasters/biodiversity_<tag>_*.tif"]
        BL1 --> BLCOV["biodiversity/biodiversity_link_coverage_<tag>.csv\nbiodiversity/biodiversity_link_manifest_<tag>.json"]
    end

    subgraph S4 ["Stage 4: Unified Multi-Pillar Synthesis & Packaging"]
        SWCSV --> SYN["synthesize_act4cap_results()\nR/synthesis.R"]
        BLBII --> SYN
        BLCSAR --> SYN
        SYN --> SYNCSV["synthesis/act4cap_integrated_synthesis_<tag>.csv\n(Embedded macro_input_file & downscale_file)"]
        SYN --> CENT["03_outputs/synthesis/runs_index.csv\n(Cumulative Registry Index across all runs)"]
        SYN --> PROV["RUN_PROVENANCE.md & manifest.json\n(Includes code_lineage & inputs_provenance)"]
    end
```

---

## 2. Exhaustive Step-by-Step Lineage Specification

### Stage 0: Orchestration & Configuration
* **Executable Scripts**:
  - [`entrypoint.sh`](file:///g:/My%20Drive/R/act4cap-orchestrator/entrypoint.sh): Docker entrypoint for cluster containers; uses only the vendored gamble-cascade commit (`CASCADE_ENGINE_SOURCE=vendored`; `vendor/gamble-cascade/VENDOR_PROVENANCE.json`), places its Git LFS data files from the work drive after a sha256 check (`tools/place_lfs_data.py`, report `.lfs_placement.json`), records `.resolved_provenance`, enforces fail-closed startup checks (`exit 1` on missing scripts or unknown engine sources), and invokes `R/orchestrator.R`.
  - [`tools/check_rules.sh`](file:///g:/My%20Drive/R/act4cap-orchestrator/tools/check_rules.sh) & [`R/check_rules.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/check_rules.R): Read-only check that the `.rules-hub` checkout and `.agents/rules/` / `.claude/rules/` match the agent-rules-hub commit pinned in this repository (`--remote` also reports whether the hub's `main` is ahead; `--strict` exits 1 on drift). The pin is never moved at run time; updating it is a deliberate, committed change (data-pipelines Principle 5).
  - [`tools/gen_config.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/tools/gen_config.R): Compiles `config/knobs.json` into `docs/routine_config.schema.json`, `config/knobs.generated.sh`, and `config/config.json`, scanning `00_inputs/macro_models` and `03_outputs/downscaling` with SMB-safe directory accessibility checks (`is_accessible_dir()`).
  - [`R/orchestrator.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/orchestrator.R): Main workflow scheduler validating `RESOLUTION`, `WORK_DIR`, `BIODIVERSITY_LINK_DIR`, and per-model scenario membership before launching worker processes.
  - [`R/version_labels.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/version_labels.R): Shared naming engine (`resolve_macro_output_name()`), SMB-safe `is_accessible_dir()`, and atomic file writers (`atomic_replace_file()`, `safe_fwrite()`, `safe_saveRDS()`, `write_cell_tabular_data()`) that fail loudly rather than writing partial outputs or divergent `_<pid>` files.
* **Governing Rulebooks**:
  - `data-integrity.md` (Principle 1: Never Fabricate Data; Principle 3: Agent Verification)
  - `data-pipelines.md` (Principle 1: Stage Contracts; Principle 2: No Silent Fallbacks; Principle 9: Run Manifests)

---

### Stage 1: Macro-Economic Model Input Sourcing
* **Purpose**: Identifies, audits, and loads the macroeconomic driver files representing agricultural policy trajectories.
* **Storage Roots**:
  - Windows: `W:/ACT4CAP-model-pipeline/00_inputs/macro_models/` (or `T:/`)
  - Linux Cluster: `/mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/macro_models/`
  - Local container / repo staging: `00_inputs/macro_models/`
* **Candidate Files**:
  - Merged Multi-Model: `merged/20260916_compr_scens_merge.csv`
  - GLOBIOM Specific: `globiom/20261130_GLOBIOM_generic_output_383.csv`
  - CAPRI Specific: `capri/Biodiversity_Scenario/CAPRI_act4cap27_results_20260518.csv`
  - MAGNET Specific: `MAGNET/20260319_MAGNET_AgMIP_accelerator.csv`
* **Resolution Engine & Stage Contract**:
  - Handled by [`resolve_macro_model_vintage()`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/cascade_interface.R) and `resolve_scenarios_for_model()` in [`R/orchestrator.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/orchestrator.R).
  - Evaluated **per model** `m`. `INPUT_FILE` is required (one file, or `model=file` pairs) and is looked up only under `WORK_DIR/INPUT_DIR`; its sha256 is recorded. The former `"latest"` auto-detection was removed on 2026-12-18. Explicit unknown scenarios trigger an immediate validation error rather than silently returning empty job lists.

---

### Stage 2: Spatial Mediation & Downscaling (`gamble-cascade`)
* **Purpose**: Translates coarse regional economic balances into a mass-conserved, biophysically explicit European grid (`1km`–`200km`, default `10km`).
* **Role as Necessary Mediator**: Macro models do not have spatial topology; environmental models (SWAT+ and `ACT4CAPbiodiversity`) cannot operate on national balances.
* **Executable Scripts**:
  - Interface: [`R/cascade_interface.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/cascade_interface.R) (`run_act4cap_cascade_downscaling()`, `locate_existing_downscaling()`, `find_luc_companion()`)
  - Downscaling Engine: `vendor/gamble-cascade` (cluster `/app/gamble-cascade`)
* **Strict Scenario Matching & Output Contract**:
  - `locate_existing_downscaling()` and `find_luc_companion()` strictly match the exact `tolower(scenario)` token and never fall back across scenarios or fall back from an explicit missing `DOWNSCALE_OUTPUT` to auto-detection.
  - Supported EEA resolutions `(1, 2, 3, 4, 5, 10, 20, 30, 40, 50, 100, 200)km` are strictly enforced by `normalize_grid_resolution()` in [`R/spatial_raster_export.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/spatial_raster_export.R).
  - Output Files:
    - `gamble-cascade/DS_ACT4CAP_AgMIP_<tag>_lu_<scenario>.parquet` (Atomic Snappy Parquet; `ensure_downscale_parquet()` aborts on conversion failure rather than falling back to CSV)
    - `gamble-cascade/DS_ACT4CAP_AgMIP_<tag>_luc_<scenario>.parquet` (Gross land-use transition companion required for biodiversity assessment)

---

### Stage 3A: SWAT+ Water Quality Post-Processing
* **Purpose**: Simulates hydrological catchment dynamics, nutrient leaching, and soil erosion across European river basins using SWAT+.
* **Executable Script**: [`R/swat_interface.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/swat_interface.R) (`run_act4cap_swat_postprocess()`).
* **Sourced Model Toolkit**:
  - Workflow scripts: `vendor/act4cap-swatplus` (`0_run_pipeline.py` through `6_run_swatplus.py`, provisioned to `/tmp/swatplus-live` on cluster startup with `.resolved_provenance` recorded).
  - Hydrological Assets: `00_inputs/swatplus_assets/default_hru_shp/` (`hrus1.shp`, `Rev_61_0_1_64rel.exe`, and calibrated reference `TxtInOut/`).
* **Strict Stage Contract**:
  - `SWATPLUS_DIR` is the single declared toolkit location (only the documented `/mnt/wdrv` ↔ `T:`/`W:` mount translation is applied, and logged). The orchestrator fails fast before downscaling if SWAT+ is active and the directory is inaccessible; no drive-letter candidate search.
  - HRU assets are resolved strictly from declared paths (`ACT4CAP_DEFAULTS_DIR`, `<WORK_DIR>/00_inputs/swatplus_assets/default_hru_shp`, or `<SWATPLUS_DIR>/default_hru_shp`); the directory used is recorded as `hru_assets_dir`.
  - SWAT+ input rasters come only from this run's downscaling folder (`downscale_outputs$out_folder`), and `config.py` matches only `LANDUSE_SCENARIO` (no `|base` raster fallback).
  - Steps 2, 5, and 6 purge all pre-existing template `*_aa.csv` / `swatplus_run.log` / `_act4cap_swat_done.txt` files from `<model>/TxtInOut` before running the SWAT+ executable (`Rev_61_0_1_64rel.exe` natively on Windows, or via headless `wine64` / native `swatplus` binary on Linux). Every step (`1`–`6`) exits non-zero if any selected model fails or is skipped.
  - Production dispatches `0_run_pipeline.py --from 1 --to 6` (`ACT4CAP_SWAT_STEPS="1,2,3,4,5,6"`) and verifies `_act4cap_swat_done.txt` (`status=OK`), `"Execution successfully completed"` in `swatplus_run.log`, and fresh `mtime >= dispatch_start` on `basin_wb_aa.csv`, `basin_nb_aa.csv`, and `basin_ls_aa.csv` before persisting outputs (`swat_exe_provenance` recorded in `manifest.json`).
  - Indicators come from the area-weighted basin tables (`basin_wb_aa.csv`, `basin_ls_aa.csv`) only, recorded as `indicator_source = "basin_aa"`; HRU tables are archived but not used. `raw_swatplus_outputs/` is cleared before each archive so stale files cannot persist.
  - Downscaled `lu_dt` ingestion retains all timesteps, enforces keys `(ns, Ns_reg, year)`, requires area and land-use class columns (failing if missing rather than synthesizing `0.0` or 100% cropland), and slices by up to `250L` cells only when `trial = TRUE`.
  - In production (`!trial`), requires `0_run_pipeline.py` and strictly prohibits cross-scenario raster globs or fallback to `default_hru_shp/TxtInOut`. Reference `TxtInOut` is used strictly in `trial = TRUE` runs with explicit `simulation_source = "trial_reference_txtinout"`.
  - All required columns in `basin_wb_aa.csv` and `basin_ls_aa.csv` are validated (`stop()` on missing), and weighted mass indicators (`water_yield_mcm`, `n_leach_tons`, `p_runoff_tons`, `sediment_tons`) are persisted to both cell Parquet and EPSG:3035 GeoTIFF rasters without swallowing export errors.
* **Output Artifacts**:
  - Regional Summary: `water_quality/swat_plus_water_quality_summary_<tag>.csv`
  - Cell Table: `water_quality/swat_plus_cells_<tag>.parquet`
  - Spatial Rasters: `water_quality/rasters/swat_<tag>_*.tif` (EPSG:3035 GeoTIFFs)
  - Composite State: `water_quality/swat_plus_composite_<tag>.rds`

---

### Stage 3B: `ACT4CAPbiodiversity` Ecological Assessment
* **Purpose**: Evaluates spatial Biodiversity Intactness Index (BII) and committed species extinctions (cSAR16) from gross downscaled land-use transitions.
* **Governing Package**: `vendor/ACT4CAPbiodiversity`, upstream https://github.com/sibyllerp/ACT4CAPbiodiversity at 3e0f793 plus the local patches listed in `vendor/ACT4CAPbiodiversity/.vendor_commit` (established 2026-12-22). Loaded with `devtools::load_all()` where devtools exists, otherwise the copy installed from the same directory at image build; the route, the package fingerprint (sha256 of code, data and vendor record) and the file checksums are written to the run's `biodiversity_link_manifest_<tag>.json`.
* **Executable Script**: [`R/biodiversity_interface.R`](../R/biodiversity_interface.R) (`run_act4cap_biodiversity_postprocess()`).
* **Datasets** (planned, from the code; source cards with what is known and unknown in `vendor/ACT4CAPbiodiversity/SOURCES.md`; effective use to be traced on the next production run):
  1. `agmip_lc_class.rda`: crosswalk AgMIP land class -> BII class and cSAR class (one row added locally: `CRP|PRM|OTH`).
  2. `bii_coefs.rda`: BII coefficient per class and ecosystem (forest / non-forest). Source unknown.
  3. `f_nf_share_SimU.rda`: forest / non-forest share per GLOBIOM SimU. Source unknown.
  4. `pot_npp_SimU.rda`: potential NPP per SimU (weights of the production-weighted BII). Source unknown.
  5. `csar_coefs.rda`: countryside species-area (cSAR) factors per ecoregion and class. Source unknown.
  6. `eco_map_SimU.rda`: share of each SimU in each ecoregion. Source unknown.
  7. `one_kmID_master_mapping_*.parquet`: the downscaling run's own master mapping (from its `sources_metadata.csv`, `resolve_run_grid_mapping()`), used for the SimU -> 10 km area weights; its sha256 goes to the manifest.
* **Strict Stage Contract**:
  - Requires a scenario-matched gross transition file (`luc_file`) with columns `(ns, Ns_reg, year, from_class, to_class, value)`. Does **not** synthesize `'OLD'` transitions from `lu_file` or default `Ns_reg` to `'EU'`.
  - Aggregates authentic transition metrics `total_abandoned_km2` and `restored_km2` alongside `bii_overall_index` into the regional BII summary.
  - Fails loudly if master grid lookup, required indicators, or GeoTIFF export fails (no swallowed `tryCatch` or silent duplicate-cell averaging).
  - Output years are the start state (the from-side of the first transitions, which the package puts 10 years earlier and which must be a period of the run) and every transition year; periods must be 10 years apart.
  - Land area per region and year is conserved through the abandonment step and equals the run's land-use map in the start year; otherwise the run stops.
  - Area without a BII value (no SimU forest share) or without a cSAR value (outside the ecoregion map, or ecoregions without factors) is written per region and year to `biodiversity_link_coverage_<tag>.csv`; above `BIO_MAX_UNCOVERED_SHARE` (default 0.02, over all regions, any period) the run stops. A land class without a BII or cSAR coefficient stops the run.
  - Earlier outputs are reused only when their stamp equals this run's: orchestrator code state, macro input sha256, the sha256 of the downscaling stamp read, package fingerprint, `BIO_MAX_UNCOVERED_SHARE` and trial flag. The downscaling read must be stamped by the same code state; otherwise the run stops. A folder that is recomputed is emptied first (leftovers moved to `_superseded_<time>`).
  - Outside-model land (classes ending in `_other`: zones the macro model gives no target, kept unchanged by the downscaling, e.g. MAGNET GBR) is exogenous: it gets no biodiversity class, is left out before ACT4CAPbiodiversity and is reported per region and year as `outside_model_km2` in the coverage table and the manifest (decision 2026-12-22). A class change into or out of it stops the run.
  - MAGNET `OLD|FOR` (start-map managed forest beyond MAGNET's own forest) is scored as managed forest (crosswalk row added 2026-12-22).
* **Output Artifacts**:
  - Regional BII Summary: `biodiversity/biodiversity_link_bii_summary_<tag>.csv`
  - Regional cSAR Summary: `biodiversity/biodiversity_link_csar_summary_<tag>.csv`
  - Cell Table: `biodiversity/biodiversity_link_cells_<tag>.parquet`
  - Spatial Rasters: `biodiversity/rasters/biodiversity_<tag>_*.tif` (EPSG:3035 GeoTIFFs)
  - Composite State: `biodiversity/biodiversity_link_composite_<tag>.rds`
  - Coverage: `biodiversity/biodiversity_link_coverage_<tag>.csv`; Manifest: `biodiversity/biodiversity_link_manifest_<tag>.json`
  - Note: the `biodiversity_link_*` filename prefix is a retained output-naming contract; the computing package is `ACT4CAPbiodiversity`.

---

### Stage 4: Multi-Pillar Synthesis & Provenance Packaging
* **Purpose**: Merges water quality and `ACT4CAPbiodiversity` summaries into an integrated synthesis table, records full code and data provenance, and registers the run atomically.
* **Executable Script**: [`R/synthesis.R`](file:///g:/My%20Drive/R/act4cap-orchestrator/R/synthesis.R) (`synthesize_act4cap_results()`, `resolve_git_provenance()`).
* **Output Artifacts**:
  1. **Job Synthesis Table**: `03_outputs/<tag>/synthesis/act4cap_integrated_synthesis_<tag>.csv`
     - Includes `model`, `scenario`, `tag`, `macro_input_file`, `downscale_file`, `Ns_reg`, `year`, hydrological indicators (`total_area_km2`, `mean_runoff_coef`, `total_water_yield_mcm`, `total_n_leaching_tons`, `total_p_runoff_tons`, `total_sediment_ktons`), and biodiversity indicators (`bii_overall_index`, `total_abandoned_km2`, `restored_km2`, `csar_intactness_score`, `committed_extinctions`).
  2. **Central Master Index**: `03_outputs/synthesis/runs_index.csv` (runs off the accelerator) plus `03_outputs/synthesis/runs_index/job<id>.csv`, one per accelerator job (the project drive does not let a job overwrite a file); `read_runs_index()` in `R/synthesis.R` combines them
     - Cumulative registry recording every run's directory, model, scenario, macro model file, downscale file, resolution, run date, and UTC timestamp.
  3. **Machine Manifest**: `03_outputs/<tag>/manifest.json`
     - Atomically written artifact inventory conforming to `data-pipelines.md` Principle 9, including `code_lineage` (orchestrator & `gamble-cascade` git commit/branch/remote + `.resolved_provenance`) and `inputs_provenance` (`macro_input_file`, `downscale_lu_file`, `downscale_luc_file`, `swat_simulation_source`, `biodiversity_package`).
  4. **Human Provenance Card**: `03_outputs/<tag>/RUN_PROVENANCE.md`
     - Atomically written Markdown provenance summary placed directly in the job directory.

---

## 3. Data Integrity & Verification Checklist

| Invariant | Standard Required | Implementation in Pipeline |
| :--- | :--- | :--- |
| **No Fabricated Data or Transitions** | `data-integrity.md` §1 | Requires scenario-matched `luc_file` for `ACT4CAPbiodiversity`, authentic SWAT+ `TxtInOut` outputs, and verified master grid crosswalks; never fabricates `'OLD'` transitions, `0.0` defaults, or `'EU'` regions. |
| **No Silent Fallbacks** | `data-pipelines.md` §2 | Explicit missing `DOWNSCALE_OUTPUT`, unknown scenarios, invalid resolutions, missing schema columns, or cross-scenario matches abort cleanly instead of guessing. |
| **Atomic Writes & Exact Formats** | `data-pipelines.md` §3 & `spatial-downscaling.md` §8 | `safe_fwrite()`, `safe_saveRDS()`, `write_cell_tabular_data()`, `safe_writeRaster()`, and `manifest.json`/`RUN_PROVENANCE.md` writers use temp-file staging and abort on failure (no `<pid>` divergent files or Parquet-to-CSV fallbacks). |
| **Stage Contracts & Strict Matching** | `data-pipelines.md` §1 | Downscale lookup matches exact `tolower(scenario)`; SWAT+ requires both summary CSV and cell Parquet for cache hits; GeoTIFF export rejects duplicate `(ns, year)` cell rows. |
| **Persistent Code & Input Lineage** | `data-pipelines.md` §9 | Every `manifest.json` records `code_lineage` and `inputs_provenance`, and `synthesis` + `runs_index.csv` persist resolved macro and downscale input paths. |
