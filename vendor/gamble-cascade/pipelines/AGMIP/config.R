suppressPackageStartupMessages(library(data.table))
# Macro model of this run (same rule as agmip_model_name below); it decides the Benelux regions.
.agmip_run_model <- tolower(if (exists("OVERRIDE_AGMIP_MODEL") && !is.null(OVERRIDE_AGMIP_MODEL)) OVERRIDE_AGMIP_MODEL
                            else if (nzchar(Sys.getenv("AGMIP_MODEL"))) Sys.getenv("AGMIP_MODEL") else "globiom")
# Belgium + Luxembourg (user decision 2026-12-11): models that report the two only as one region "blx"
# (CAPRI, MAGNET, IMAGE) run on BLX, i.e. the Belgian and Luxembourg grid cells merged; every other model
# (GLOBIOM: bel + lux) keeps BEL and LUX as separate regions.
.agmip_on_blx <- .agmip_run_model %in% c("capri", "magnet", "image")
# Greece + Cyprus + Malta (user decision 2026-12-22): MAGNET and IMAGE report the three only as one region "gcm" and run
# on GCM, the three countries' grid cells merged; GLOBIOM and CAPRI report grc, cyp and mlt and keep them.
.agmip_on_gcm <- .agmip_run_model %in% c("magnet", "image")
# MNL prior source (AGMIP_PRIOR_SOURCE): "none" downscales without MNL priors; "gamble_predictor" applies the GAMBLE
# prediction object agmip-d77d3f4 inside the solver (scripts/gamble_core/gamble_predictor_integration.R), with the
# SSP2 socio covariates of every period (user decisions 2026-12-14)
.agmip_prior_source <- Sys.getenv("AGMIP_PRIOR_SOURCE", "none")
if (!.agmip_prior_source %in% c("none", "gamble_predictor"))
  stop("AGMIP_PRIOR_SOURCE must be 'none' or 'gamble_predictor', not '", .agmip_prior_source, "'")
.agmip_gp <- .agmip_prior_source == "gamble_predictor"
# Output root of an AgMIP run (decision 2026-12-18). AGMIP_OUTPUT_DIR (alias OUTPUT_DIR, which the ACT4CAP orchestrator
# sets to the same path) is required: the run stops when it is missing, instead of falling back to /mnt/wdrv, P: or data/outputs.
# An output root inside the system temporary folder (C:/Users/<user>/AppData/Local/Temp, /tmp, tempdir()) is refused, because
# routine cleanup deletes it; set AGMIP_ALLOW_TEMP_OUTPUT=1 only for tests that throw their outputs away.
# Intermediates go to AGMIP_TEMP_DIR (alias TEMP_DIR) if set, else <output root>/intermediate, so they stay with their run.
.agmip_output_root <- function() {
  pick <- function(vars) { v <- Sys.getenv(vars, ""); v <- v[nzchar(v)]
    if (length(unique(v)) > 1) stop("Conflicting values for ", paste(names(v), collapse = " and "), ": ", paste(unique(v), collapse = " vs "))
    if (length(v)) list(value = unname(v[1]), var = names(v)[1]) else NULL }
  out <- pick(c("AGMIP_OUTPUT_DIR", "OUTPUT_DIR"))
  if (is.null(out)) stop("AGMIP_OUTPUT_DIR is not set. Set it to the run's durable output folder ",
                         "(e.g. P:/globiom/Projects/DS_AgMIP/DS_results/outputs/<run> or /mnt/wdrv/ACT4CAP-model-pipeline/03_outputs/...).")
  norm <- function(x) tolower(gsub("\\\\", "/", normalizePath(x, winslash = "/", mustWork = FALSE)))
  temp_roots <- unique(c(norm(dirname(tempdir())), norm(tempdir()), "/tmp",
                         if (nzchar(Sys.getenv("LOCALAPPDATA"))) norm(file.path(Sys.getenv("LOCALAPPDATA"), "Temp"))))
  in_temp <- any(vapply(temp_roots, function(r) startsWith(paste0(norm(out$value), "/"), paste0(r, "/")), logical(1))) ||
             grepl("/appdata/local/temp/", paste0(norm(out$value), "/"), fixed = TRUE)
  if (in_temp && !identical(Sys.getenv("AGMIP_ALLOW_TEMP_OUTPUT"), "1"))
    stop(out$var, " points into the system temporary folder (", out$value, "), which is cleaned without notice. ",
         "Write run outputs to a durable location (P:, the Accelerator project space).")
  tmp <- pick(c("AGMIP_TEMP_DIR", "TEMP_DIR"))
  list(output_dir = out$value, temp_dir = if (is.null(tmp)) file.path(out$value, "intermediate") else tmp$value,
       source = list(output_dir = out$var, temp_dir = if (is.null(tmp)) "<output_dir>/intermediate" else tmp$var,
                     output_in_temp_allowed = in_temp))
}
.agmip_dirs <- .agmip_output_root()
current_model_cfg <- list(
  project_name     = "ACT4CAP",
  macro_model_name = "AgMIP",
  project_model    = "ACT4CAP_AgMIP",
  input_dir        = if (nzchar(Sys.getenv("AGMIP_INPUT_DIR", "")) && dir.exists(Sys.getenv("AGMIP_INPUT_DIR"))) Sys.getenv("AGMIP_INPUT_DIR")
                     else if (nzchar(Sys.getenv("INPUT_DIR", "")) && dir.exists(Sys.getenv("INPUT_DIR"))) Sys.getenv("INPUT_DIR")
                     else if (dir.exists("/mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/macro_models")) "/mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/macro_models"
                     else if (.Platform$OS.type == "windows" && dir.exists("P:/globiom/Projects/DS_AgMIP/AgMIP_output/")) "P:/globiom/Projects/DS_AgMIP/AgMIP_output/"
                     else if (dir.exists("/mnt/pdrv/globiom/Projects/DS_AgMIP/AgMIP_output/")) "/mnt/pdrv/globiom/Projects/DS_AgMIP/AgMIP_output/"
                     else "data/macro_models",
  # Output root and intermediates: one declared location per run, no fallback chain (data-pipelines P2, P13).
  # See .agmip_output_root() above; the resolved values and their source go into the run manifest.
  output_dir       = .agmip_dirs$output_dir,
  temp_dir         = .agmip_dirs$temp_dir,
  dir_source       = .agmip_dirs$source,

  input_files      = list(
    main   = if (nzchar(Sys.getenv("AGMIP_INPUT_FILE", ""))) Sys.getenv("AGMIP_INPUT_FILE")
             else if (nzchar(Sys.getenv("INPUT_FILE", ""))) Sys.getenv("INPUT_FILE")
             else "20260916_compr_scens_merge.csv",
    forest = NULL
  ),

  # =========================================================================
  # 2. Spatial & Column Mappings
  # =========================================================================
  # Regions are ISO3C (user decision 2026-11-30). Belgium + Luxembourg are ONE region BLX only for the
  # models that report them as blx (.agmip_on_blx above); GLOBIOM keeps BEL and LUX (decision 2026-12-11).
  # Greece + Cyprus + Malta are ONE region GCM for the models that report them as gcm (.agmip_on_gcm, 2026-12-22).
  # region_recode is applied to the grid's spatial_key column before any filtering (core_orchestrator.R);
  # NULL = no recode.
  spatial_key      = "ISO3C",
  country_col      = "ISO3C",
  region_recode    = if (.agmip_on_blx || .agmip_on_gcm) c(if (.agmip_on_blx) c(BEL = "BLX", LUX = "BLX"),
                                                         if (.agmip_on_gcm) c(GRC = "GCM", CYP = "GCM", MLT = "GCM")) else NULL,
  lu_class_col     = "lu_class",
  area_col         = "area_km2",
  region_col       = "Ns_reg",
  scen_col         = "scenario",
  native_scen_cols = "scenario",
  time_col         = "year",

  # Base year = the model year matched to the start map (closest map year, see below). GLOBIOM is matched in
  # 2020 against the 2018 map (user decision 2026-12-11): matching in 2000 wrote GLOBIOM's modelled
  # 2000-2020 path onto the map (e.g. BGR cropland -30 % while the maps show it flat).
  # MAGNET is matched in 2020 as well (user decision 2026-12-15; was 2017), so all three models start
  # from the same map year and step 2020 -> 2030 -> 2040 -> 2050.
  base_year         = switch(.agmip_run_model, capri = 2020, magnet = 2020, globiom = 2020, 2000),
  # Raw 1 km LUM start map: iBIOM LUM 100 m -> 1 km shares (data/SOURCES.md), map year closest to base_year
  start_map_prefix  = "ibiom_LUM_europe_1km_",
  start_map_vintage = "2026-11-26",
  start_map_max_year_gap = 10,
  base_scen         = if (nzchar(Sys.getenv("SCENARIO", ""))) tolower(Sys.getenv("SCENARIO")) else "base",
  skipped_zone_handling = "other",  # slivers at the grid edge / inexact border mapping become exogenous _other land
  # Intermediates (get_intermediate_path): the run's own file first; reuse of an earlier
  # run's file is logged and recorded in <run>_intermediate_resolutions.csv
  intermediate_reuse            = TRUE,   # FALSE: stop when this run did not write the intermediate
  intermediate_unnamed_fallback = FALSE,  # TRUE: legacy lookup without the pipeline name (can match other pipelines)
  scenario_mapping  = data.table(
    scenario = if (nzchar(Sys.getenv("SCENARIO", ""))) tolower(Sys.getenv("SCENARIO")) else "base"
  ),
  scen_filter       = if (nzchar(Sys.getenv("SCENARIO", ""))) tolower(Sys.getenv("SCENARIO")) else c("base"),
  # AGMIP_YEARS (comma list, e.g. "2020,2030,2040,2050"): keep only these model years besides base_year
  # (compile step). Unset: every model year. Used to put MAGNET (5-year steps) on the decadal steps of
  # GLOBIOM/CAPRI and of the predictor socio inputs (user decision 2026-12-15)
  year_filter       = if (nzchar(Sys.getenv("AGMIP_YEARS", ""))) {
    .yf <- suppressWarnings(as.integer(trimws(strsplit(Sys.getenv("AGMIP_YEARS"), ",")[[1]])))
    if (!length(.yf) || anyNA(.yf)) stop("AGMIP_YEARS must be a comma-separated list of years: '", Sys.getenv("AGMIP_YEARS"), "'")
    .yf
  } else NULL,
  country_filter    = NULL,
  default_countries = c(
    if (.agmip_on_blx) "BLX" else c("BEL", "LUX"), if (.agmip_on_gcm) "GCM" else c("GRC", "CYP", "MLT"),
    "AUT", "BGR", "HRV", "CZE", "DNK",
    "EST", "FIN", "FRA", "DEU", "HUN", "IRL",
    "ITA", "LVA", "LTU", "NLD", "POL",
    "PRT", "ROU", "SVK", "SVN", "ESP", "SWE", "GBR"
  ),

  # =========================================================================
  # 4. Resolution Settings
  # =========================================================================
  pixel_res              = if (nzchar(Sys.getenv("RESOLUTION", ""))) {
                             res_raw <- Sys.getenv("RESOLUTION")
                             res_num <- suppressWarnings(as.integer(gsub("[^0-9]", "", res_raw)))
                             if (!is.na(res_num) && res_num %in% c(1L, 2L, 3L, 4L, 5L, 10L, 20L, 30L, 40L, 50L, 100L, 200L)) {
                               res_num
                             } else {
                               stop(sprintf("Unsupported RESOLUTION '%s' in AGMIP config.R.", res_raw), call. = FALSE)
                             }
                           } else 10L,
  # downscaling unit = 10 km cell x this column (ns = <cell>_<value>). NULL: ns = the cell alone, which repeats in
  # border cells of two regions. AGMIP_PIXEL_INTERSECT = "ISO3C" gives one key per unit (the GAMBLE predictor needs it),
  # from the country BEFORE the region recode (pixel_intersect_unrecoded): ns = <cell>_BEL / <cell>_LUX inside Ns_reg
  # BLX, the key of the fit's groups and of the predictor's covariate tables.
  pixel_intersect_col    = if (.agmip_gp) "ISO3C" else if (nzchar(Sys.getenv("AGMIP_PIXEL_INTERSECT", ""))) Sys.getenv("AGMIP_PIXEL_INTERSECT") else NULL,
  pixel_intersect_unrecoded = .agmip_gp || nzchar(Sys.getenv("AGMIP_PIXEL_INTERSECT", "")),
  macro_model_resolution = "Ns_reg",
  # 1 km master mapping: the newest vintage by name in data/aux_files/ (project convention, user
  # decision 2026-12-01), resolved and logged by resolve_grid_mapping_file(). Name a file here only to
  # select a specific vintage (file name in data/aux_files/ or a path); AGMIP_GRID_MAPPING does the same
  # from the environment. A named file that is missing stops the run; no other vintage is substituted.
  grid_mapping_file      = Sys.getenv("AGMIP_GRID_MAPPING", ""),

  # =========================================================================
  # 5. Downscaling Engine Integration
  # =========================================================================
  raw_targets_intermediates = NULL,
  raw_area_col              = NULL,
  prior_grouping_cols       = c("ISO3C"),
  keep_cols                 = c("ISO3C"),
  prior_source              = .agmip_prior_source,
  gamble_predictor = list(
    # agmip-d77d3f4 (fit 2026-11-29, 4 chains, 200 draws kept; design gprod-designs-2026-11-27b, fit units 10 km x
    # NUTS3, groups ISO3C). User decision 2026-12-14. Never resolved by "latest".
    path        = Sys.getenv("AGMIP_GAMBLE_PREDICTOR",
                             file.path(Sys.getenv("GAMBLE_HOME", "../gamble-core"), "output/prod_fits/agmip-d77d3f4/gamble_predictor.rds")),
    sha256      = "b7d0bca22780d0d6ed028bc875bb292aa83d5720b15ee7b4142533eb5c9fbc1e",
    # C.1 evidence: the fit's beta_rotated with c1_hard, regenerated by gamble-core d1363e6 postprocess/model_report.R
    # (the fit folder's own beta_rotated predates the column)
    c1_evidence = "data/aux_files/predictor_crosswalks/agmip-d77d3f4/c1_evidence/beta_rotated.rds",
    c1_evidence_sha256 = "1c10a32b60d1bfe17224201caac611d98b0c194e3bbc770849d3d701c1016b01",
    allow_c1_hard     = identical(Sys.getenv("AGMIP_ALLOW_C1_HARD", "0"), "1"),
    allow_c1_hard_env = "AGMIP_ALLOW_C1_HARD",
    design        = Sys.getenv("AGMIP_GAMBLE_DESIGN",
                               file.path(Sys.getenv("GAMBLE_HOME", "../gamble-core"), "output/designs/gprod-designs-2026-11-27b/pixel_model_inputs_AGMIP.rds")),
    design_sha256 = "9eb185ca10e5d45df13060c9c003bacfb955d4d4df2c53f30af465829b3641c7",
    code_dir      = "external/gamble-predictor",
    crosswalk_dir = "data/aux_files/predictor_crosswalks/agmip-d77d3f4",
    thematic_mapping = "data/aux_files/LUM_thematic_mapping_2026-12-04.csv",   # same classes as the fit's (2026-11-26) on every code
    uncertainty   = Sys.getenv("AGMIP_PRIOR_UNCERTAINTY", "mean"),
    draw          = as.integer(Sys.getenv("AGMIP_PRIOR_DRAW", NA)),
    missing_units = Sys.getenv("AGMIP_PREDICTOR_MISSING_UNITS", "flat"),
    coverage_gate = list(max_area_share = 0.5, max_uncovered_regions = 1L, large_region_km2 = 1e5,
                         region_uncovered_share = 0.5),
    # covariates of every downscaling unit (10 km x ISO3C before the BLX recode), from the AgMIP downscaling inputs
    # (store acc://leostestkitchen/gprod-inputs-agmip-10km-2026-12-10/, data/SOURCES.md): base year 2020, with
    # log1p_Pop and log1p_GDP (Gao + Wang & Sun, SSP2) of each period's year (socio_by_year.parquet)
    input_space_dir    = "data/aux_files/predictor_crosswalks/input_space_AGMIP_10km_by_ISO3C_dsinputs-b15f277",
    input_space_sha256 = "24411e985f67a9a34cbab175cc972dc2587a307478d76ff1b5bc08e5b43220dc",
    # Cyprus and Malta are not fitted groups: population-level coefficients (as LAMASUS, decision 2026-12-02)
    pooled_regions = c("CYP", "MLT"),
    stlag_partial = "region_border"
  ),
  prior_intermediates       = NULL,
  prior_intermediates_res   = NULL,
  restriction_intermediates = NULL,
  restriction_intermediates_res = NULL,
  run_lsu_default           = FALSE,

  # =========================================================================
  # 6. Execution Scripts (The Pipeline Entry Points)
  # =========================================================================
  # The start map runs first: the targets take unreported BUI/OLD from it (agmip_land_legend.R)
  step1_scripts     = c("compile_agmip_start_map.R", "compile_agmip_csv_data.R"),
  step2_scripts     = NULL,
  harmonize_scripts = c("process_agmip_start_map_harmonization.R"),
  step3_scripts     = c("compute_agmip_transitions.R"),
  prior_scripts     = if (.agmip_gp) c("gamble_core/process_gamble_predictor.R") else NULL,
  step4_scripts     = c("process_lu_downscaling.R"),
  step4.5_scripts   = NULL,
  step5_scripts     = NULL,
  step5a_scripts    = c("compute_agmip_inputs_downscaling.R"),
  step5b_scripts    = NULL,

  # =========================================================================
  # 7. Diagnostics & Reporting
  # =========================================================================
  calc_prior_impact_metric = FALSE,
  generate_indicators      = TRUE,
  generate_report          = TRUE,

  # =========================================================================
  # 8. Model-Specific Tunings
  # =========================================================================
  agmip_model_name     = if (exists("OVERRIDE_AGMIP_MODEL") && !is.null(OVERRIDE_AGMIP_MODEL)) OVERRIDE_AGMIP_MODEL else if (nzchar(Sys.getenv("AGMIP_MODEL"))) Sys.getenv("AGMIP_MODEL") else "globiom",
  classes_to_harmonize = NULL,
  yield_downscale_method = "cross_entropy"
)
