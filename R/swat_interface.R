# =============================================================================
# R/swat_interface.R — SWAT+ Water Quality Modelling Post-Processor
# =============================================================================
# Connects the Act4Cap Orchestrator with the SWAT+ European Catchment Pipeline:
#   1. SWAT+ toolkit interface (Python scripts 0-6 in /mnt/wdrv/swatplus_runs)
#   2. Hydrological Response Unit (HRU) land-use & fertilizer raster alignment
#   3. Catchment-level surface runoff, water yield, N leaching, P runoff & erosion
#   4. Spatially explicit cell-level and GeoTIFF raster exports (EPSG:3035)
#   5. Reproducible multi-tier versioning labels:
#      <model>_<scenario>_<macro_output_name>_<resolution>_<date>[_<custom_tag>][_job<id>][_TRIAL]
#
# Upstream toolkit: /mnt/wdrv/swatplus_runs (Windows W:/swatplus_runs or Q:/swatplus_runs)
# Strictly adheres to agent-rules-hub (data-integrity.md & data-pipelines.md):
#   - Zero tolerance for ad-hoc / heuristic regex export coefficients.
#   - Strict authentic model execution against SWAT+ European catchment assets.
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(cli)
})

if (!exists('export_indicators_to_geotiff')) {
  if (file.exists('R/spatial_raster_export.R')) source('R/spatial_raster_export.R')
}
if (!exists('construct_act4cap_output_filenames')) {
  if (file.exists('R/version_labels.R')) source('R/version_labels.R')
}

run_act4cap_swat_postprocess <- function(model,
                                         scenario,
                                         downscale_outputs,
                                         out_dir,
                                         swat_dir = 'vendor/act4cap-swatplus',
                                         trial = FALSE,
                                         force = FALSE,
                                         ncores = 4,
                                         resolution = '10km',
                                         run_date = NULL,
                                         version_tag = NULL,
                                         macro_output = NULL,
                                         gamble_dir = NULL,
                                         work_dir = NULL,
                                         ...) {
  is_trial <- isTRUE(trial) || identical(trial, "1") || identical(trial, 1L)
  res_label <- normalize_grid_resolution(resolution)
  res_col <- paste0('EEA_', res_label, 'ID')
  cli_h3('SWAT+ Water Quality Simulation [{toupper(model)} | {scenario}]')
  cli_alert_info('SWAT+ Toolkit Path: {swat_dir} (Mode: {fifelse(is_trial, "TRIAL", "PRODUCTION")}, Resolution: {res_label})')

  # Resolve macro model output name / vintage
  macro_out_name <- resolve_macro_output_name(macro_output, downscale_outputs)

  fn <- construct_act4cap_output_filenames(
    model = model,
    scenario = scenario,
    macro_output = macro_out_name,
    downscale_csv = downscale_outputs$lu_csv,
    resolution = resolution,
    date = run_date,
    trial = is_trial,
    custom_tag = version_tag,
    out_dir = out_dir
  )

  swat_out_dir        <- fn$swat$dir_path
  out_csv             <- fn$swat$summary_csv
  composite_rds       <- fn$swat$composite_rds
  target_cell_parquet <- fn$swat$cell_parquet
  raster_prefix       <- fn$swat$raster_prefix

  # Check if output already exists (unless force = TRUE or downscaling was freshly recomputed)
  upstream_fresh <- identical(downscale_outputs$cached, FALSE)
  if (!force && !upstream_fresh && file.exists(out_csv) && file.exists(target_cell_parquet)) {
    cli_alert_success('Reusing existing SWAT+ water quality summary: {basename(out_csv)} [FORCE=0]')
    return(list(
      status        = 'completed',
      model         = model,
      scenario      = scenario,
      summary_csv   = out_csv,
      cell_parquet  = target_cell_parquet,
      cell_csv      = target_cell_parquet,
      composite_rds = composite_rds,
      swat_dir      = swat_out_dir,
      tag           = fn$tag,
      cached        = TRUE
    ))
  }

  if (!dir.exists(swat_out_dir)) dir.create(swat_out_dir, recursive = TRUE)

  # 1. Enforce SWAT+ toolkit existence at the single declared location (no cross-mount candidate search)
  if (!is_accessible_dir(swat_dir)) {
    stop(sprintf("SWAT+ toolkit directory not accessible: '%s'. Pass the declared SWATPLUS_DIR; no alternative locations are searched.", swat_dir), call. = FALSE)
  }

  # Resolve HRU assets strictly from declared paths (no cross-mount guessing), in a fixed and logged order:
  #   (a) explicit ACT4CAP_DEFAULTS_DIR environment variable (if set)
  #   (b) <work_dir>/00_inputs/swatplus_assets/default_hru_shp (canonical pipeline root)
  #   (c) <pipeline_root>/00_inputs/swatplus_assets/default_hru_shp (when swat_dir ends with /02_postmodels/swatplus)
  #   (d) <swat_dir>/default_hru_shp (toolkit-bundled copy)
  swat_dir_norm <- sub("[/\\\\]+$", "", gsub("\\\\", "/", swat_dir))
  env_hru <- trimws(Sys.getenv("ACT4CAP_DEFAULTS_DIR", unset = ""))
  if (nzchar(env_hru)) {
    if (!is_accessible_dir(env_hru) || !file.exists(file.path(env_hru, "hrus1.shp"))) {
      stop(sprintf("Explicit ACT4CAP_DEFAULTS_DIR is invalid or missing hrus1.shp: '%s'.", env_hru), call. = FALSE)
    }
    defaults_dir <- env_hru
  } else {
    work_hru <- if (!is.null(work_dir) && nzchar(work_dir)) {
      file.path(sub("[/\\\\]+$", "", gsub("\\\\", "/", work_dir)), "00_inputs", "swatplus_assets", "default_hru_shp")
    } else character(0)
    canonical_hru <- if (grepl("/02_postmodels/swatplus$", swat_dir_norm)) {
      file.path(sub("/02_postmodels/swatplus$", "", swat_dir_norm), "00_inputs", "swatplus_assets", "default_hru_shp")
    } else character(0)
    hru_cands <- unique(c(work_hru, canonical_hru, file.path(swat_dir_norm, "default_hru_shp")))
    hru_ok <- vapply(hru_cands, function(d) is_accessible_dir(d) && file.exists(file.path(d, "hrus1.shp")), logical(1))
    defaults_dir <- if (any(hru_ok)) hru_cands[which(hru_ok)[1]] else hru_cands[length(hru_cands)]
    if (sum(hru_ok) > 1) {
      cli_alert_warning("Multiple declared HRU asset paths exist; using highest-precedence: {defaults_dir} (recorded in composite metadata).")
    }
  }

  has_toolkit <- is_accessible_dir(swat_dir) && (file.exists(file.path(swat_dir, 'config.py')) || file.exists(file.path(swat_dir, '0_run_pipeline.py')))
  has_hru_shp <- is_accessible_dir(defaults_dir) && file.exists(file.path(defaults_dir, 'hrus1.shp'))

  if (!has_toolkit || !has_hru_shp) {
    stop(cli::format_error(c(
      "!" = "SWAT+ toolkit directory ('{swat_dir}') or European HRU dataset ('{defaults_dir}') not found.",
      "x" = "Under Act4Cap Data Integrity Rules (data-integrity.md), ad-hoc heuristic coefficients are strictly forbidden.",
      "i" = "Please ensure ACT4CAP-model-pipeline/02_postmodels/swatplus and 00_inputs/swatplus_assets/default_hru_shp are mounted.",
      "i" = "To execute only the authentic Biodiversity Link module, set POSTMODELS=biodiversity or RUN_SWAT=0."
    )))
  }

  cli_alert_success('Verified authentic SWAT+ pipeline scripts in {swat_dir}')
  cli_alert_success('Verified European HRU shapefiles and model assets in {defaults_dir}')

  # 2. Check downscaled land-use input table (.parquet or .csv)
  lu_file <- if (!is.null(downscale_outputs$lu_parquet) && file.exists(downscale_outputs$lu_parquet)) {
    downscale_outputs$lu_parquet
  } else if (!is.null(downscale_outputs$lu_file) && file.exists(downscale_outputs$lu_file)) {
    downscale_outputs$lu_file
  } else {
    downscale_outputs$lu_csv
  }

  if (is.null(lu_file) || !file.exists(lu_file)) {
    stop(cli::format_error(c(
      "!" = "No valid downscaled land use table provided for SWAT+ simulation.",
      "x" = "Under Act4Cap Data Integrity Rules (data-integrity.md), ad-hoc synthetic baseline generation is strictly forbidden."
    )))
  }

  lu_dt <- read_cell_tabular_data(lu_file, nrows = Inf)
  for (col in c('times', 'time')) if (col %in% names(lu_dt)) setnames(lu_dt, col, 'year', skip_absent = TRUE)
  if (!('ns' %in% names(lu_dt)) && res_col %in% names(lu_dt)) setnames(lu_dt, res_col, 'ns')
  if (!('Ns_reg' %in% names(lu_dt)) && 'region' %in% names(lu_dt)) setnames(lu_dt, 'region', 'Ns_reg')
  missing_keys <- setdiff(c('ns', 'Ns_reg', 'year'), names(lu_dt))
  if (length(missing_keys) > 0) {
    stop(sprintf(
      "Downscaled land-use table '%s' lacks required key column(s): %s",
      basename(lu_file), paste(missing_keys, collapse = ", ")
    ), call. = FALSE)
  }
  lu_dt[, ns := as.integer(ns)]
  lu_dt[, year := as.integer(year)]

  if (isTRUE(is_trial) && uniqueN(lu_dt$ns) > 250L) {
    keep_ns <- head(sort(unique(lu_dt$ns)), 250L)
    lu_dt <- lu_dt[ns %in% keep_ns]
    cli_alert_info('TRIAL mode: sliced SWAT+ land-use input to {length(keep_ns)} grid cells across all {uniqueN(lu_dt$year)} timesteps ({nrow(lu_dt)} rows).')
  }

  for (col in c('value', 'area_km2', 'area')) if (col %in% names(lu_dt)) setnames(lu_dt, col, 'cell_area_km2', skip_absent = TRUE)
  if (!("cell_area_km2" %in% names(lu_dt))) {
    if (isTRUE(is_trial) && "crp_area_km2" %in% names(lu_dt)) {
      lu_dt[, cell_area_km2 := as.numeric(crp_area_km2)]
    } else {
      stop(sprintf(
        "Downscaled land-use table '%s' lacks a recognized area column ('value', 'area_km2', 'area', or 'cell_area_km2').",
        basename(lu_file)
      ), call. = FALSE)
    }
  } else {
    lu_dt[, cell_area_km2 := as.numeric(cell_area_km2)]
  }

  # Separate agricultural cropland from total land area for agricultural nutrient/sediment loadings
  # AgMIP / CASCADE cropland classes match ^(crp|ara)
  crop_col <- if ("lu" %in% names(lu_dt)) "lu" else if ("class" %in% names(lu_dt)) "class" else if ("category" %in% names(lu_dt)) "category" else if ("to_class" %in% names(lu_dt)) "to_class" else NULL
  if (!is.null(crop_col)) {
    lu_dt[, is_crop := grepl("^(crp|ara)", tolower(get(crop_col)))]
    lu_dt[, crp_area_km2 := fifelse(is_crop, cell_area_km2, 0.0)]
  } else if (!("crp_area_km2" %in% names(lu_dt))) {
    stop(sprintf(
      "Downscaled land-use table '%s' lacks a land-use class column ('lu', 'class', 'category', 'to_class') or explicit 'crp_area_km2'.",
      basename(lu_file)
    ), call. = FALSE)
  }

  cli_alert_info('Preparing {nrow(lu_dt)} spatial land use units for SWAT+ European catchment simulation...')

  # 3. Authentic SWAT+ Execution Pipeline Dispatch
  # Scripts in swat_dir:
  #   0_run_pipeline.py       - Master catchment simulation workflow
  #   1_merged_script.py      - Land use raster reclassification to SWAT+ plant codes
  #   2_update_hru_landuse.py - Overlay land use onto European HRU polygons
  #   3_align_fertilizer.py   - Agrochemical N and P fertilizer rate assignment
  #   4_prepare_mgt_files.py  - Management schedules (planting, fertilization, harvesting)
  #   5_prepapre_txtinout.py  - Setup model execution directory
  #   6_run_swatplus.py       - Model binary execution and output aggregation
  
  # Production requires the master pipeline entrypoint; individual step scripts are never substituted.
  run_py <- file.path(swat_dir, '0_run_pipeline.py')

  # Resolve ACT4CAP_INPUT_ROOT containing the downscaled model folders and rasters
  # A valid input root must contain a subfolder matching the model with *_lu_*.tif rasters
  model_ds_folder <- if (!is.null(downscale_outputs$out_folder) &&
                         !tolower(basename(downscale_outputs$out_folder)) %in% c("gamble-cascade", "downscaling")) {
    basename(downscale_outputs$out_folder)
  } else if (!is.null(lu_file) && grepl("^DS_.*_lu_", basename(lu_file))) {
    sub("_lu_.*$", "", basename(lu_file))
  } else {
    sprintf("DS_ACT4CAP_AgMIP_%s_%s", toupper(model), resolution)
  }

  # SWAT+ input rasters come ONLY from this run's downscaling folder (downscale_outputs$out_folder).
  # No scan of 03_outputs/downscaling across mounts: that could silently pick another run or vintage.
  swat_input_root <- NULL
  scen_tif_pat <- sprintf("_lu_.*%s.*\\.tiff?$", tolower(scenario))
  ds_folder <- downscale_outputs$out_folder

  if (!is.null(ds_folder) && is_accessible_dir(ds_folder)) {
    # Isolated per-run input root in tempdir so 1_merged_script.py only sees this run's folder
    isolated_swat_root <- file.path(tempdir(), paste0("swat_input_", tolower(model), "_", tolower(scenario)))
    unlink(isolated_swat_root, recursive = TRUE, force = TRUE)
    dir.create(isolated_swat_root, recursive = TRUE, showWarnings = FALSE)
    target_sub <- file.path(isolated_swat_root, model_ds_folder)
    linked <- tryCatch(file.symlink(ds_folder, target_sub), warning = function(w) FALSE, error = function(e) FALSE)
    if (!isTRUE(linked) || !dir.exists(target_sub)) {
      dir.create(target_sub, recursive = TRUE, showWarnings = FALSE)
      tif_files <- list.files(ds_folder, pattern = "\\.tiff?$", full.names = TRUE, ignore.case = TRUE)
      if (length(tif_files) > 0) {
        copied <- file.copy(tif_files, target_sub, overwrite = TRUE)
        if (!all(copied)) {
          stop(sprintf("Failed to stage %d downscaled raster(s) into isolated SWAT+ input root %s.", sum(!copied), target_sub), call. = FALSE)
        }
      }
    }
    if (dir.exists(target_sub) && length(list.files(target_sub, pattern = scen_tif_pat, ignore.case = TRUE)) > 0) {
      swat_input_root <- isolated_swat_root
      cli_alert_info('Isolated SWAT+ input root to current run folder: {model_ds_folder} [{basename(ds_folder)}]')
    }
  }

  if (!isTRUE(is_trial)) {
    if (is.null(swat_input_root)) {
      stop(cli::format_error(c(
        "x" = "No downscaled land-use GeoTIFFs matching scenario '{scenario}' found in this run's downscaling folder.",
        "i" = "Expected pattern '{scen_tif_pat}' in: {if (is.null(ds_folder)) '<downscale_outputs$out_folder is NULL>' else ds_folder}",
        "!" = "Searching other runs, vintages or scenarios is prohibited by Data Pipelines rules."
      )), call. = FALSE)
    }
    cli_alert_success('Verified downscaled input GeoTIFF root for {toupper(model)} ({scenario}): {swat_input_root}')
  } else if (is.null(swat_input_root)) {
    swat_input_root <- ""
  }

  # Stage SWAT+ working directory (ACT4CAP_ROOT) on local container SSD (/tmp)
  # to avoid copying thousands of small TxtInOut files over the FUSE mount in Step 2,
  # then copy only the resulting scenario_files / management_tables / outputs back to swat_out_dir
  swat_work_root <- file.path(tempdir(), paste0("swat_work_", tolower(model), "_", tolower(scenario)))
  unlink(swat_work_root, recursive = TRUE, force = TRUE)
  dir.create(swat_work_root, recursive = TRUE, showWarnings = FALSE)

  Sys.setenv(ACT4CAP_INPUT_ROOT       = swat_input_root)
  Sys.setenv(ACT4CAP_ROOT             = swat_work_root)
  Sys.setenv(ACT4CAP_SWAT_DIR         = swat_dir)
  Sys.setenv(ACT4CAP_DEFAULTS_DIR     = defaults_dir)
  Sys.setenv(ACT4CAP_MODEL            = toupper(model))
  Sys.setenv(ACT4CAP_MODELS           = toupper(model))
  Sys.setenv(ACT4CAP_LANDUSE_SCENARIO = tolower(scenario))
  Sys.setenv(ACT4CAP_SCENARIO         = tolower(scenario))
  Sys.setenv(ACT4CAP_LU_FILE          = lu_file)
  Sys.setenv(ACT4CAP_TRIAL            = fifelse(is_trial, "1", "0"))
  Sys.setenv(ACT4CAP_FORCE            = fifelse(force, "1", "0"))
  Sys.setenv(ACT4CAP_CORES            = as.character(ncores))
  Sys.setenv(ACT4CAP_SWAT_STEPS       = "1,2,3,4,5,6")
  Sys.setenv(PYTHONPATH               = paste(unique(c(swat_dir, Sys.getenv("PYTHONPATH"))), collapse = .Platform$path.sep))

  toolkit_prov_file <- file.path(swat_dir, ".resolved_provenance")
  if (!file.exists(toolkit_prov_file)) toolkit_prov_file <- file.path(swat_dir, ".vendor_commit")
  toolkit_provenance <- if (file.exists(toolkit_prov_file)) {
    trimws(paste(readLines(toolkit_prov_file, warn = FALSE), collapse = ""))
  } else "local_dir"

  txtinout_dir <- file.path(defaults_dir, 'TxtInOut')
  dispatch_start <- Sys.time()
  if (!isTRUE(is_trial)) {
    if (!file.exists(run_py)) {
      stop(sprintf("SWAT+ pipeline entrypoint '%s' not found in %s.", basename(run_py), swat_dir), call. = FALSE)
    }
    py_bin <- ""
    for (py_cand in c("python3", "python")) {
      cand_path <- Sys.which(py_cand)
      if (nzchar(cand_path)) {
        ver_rc <- tryCatch(suppressWarnings(system2(cand_path, "--version", stdout = FALSE, stderr = FALSE)), error = function(e) 1L)
        if (identical(ver_rc, 0L)) { py_bin <- cand_path; break }
      }
    }
    if (!nzchar(py_bin)) {
      stop("Working Python interpreter ('python3' or 'python') not found on PATH for SWAT+ execution.", call. = FALSE)
    }
    cli_alert_info('Dispatching authentic SWAT+ pipeline (Steps 1-6 incl. SWAT+ binary): {basename(run_py)} [INPUT_ROOT={swat_input_root}, MODEL={toupper(model)}]...')
    scen_arg <- if (tolower(scenario) %in% c('base', 'baseline')) 'baseline' else scenario
    py_args <- c(shQuote(basename(run_py)), "--scenario", shQuote(scen_arg), "--models", shQuote(toupper(model)), "--from", "1", "--to", "6")
    status <- tryCatch(
      local({
        old_wd <- setwd(swat_dir)
        on.exit(setwd(old_wd), add = TRUE)
        system2(py_bin, args = py_args)
      }),
      error = function(e) {
        stop(sprintf("SWAT+ Python execution failed: %s", conditionMessage(e)), call. = FALSE)
      }
    )
    if (!identical(status, 0L) && !identical(status, 0)) {
      log_files <- list.files(swat_dir, pattern = "^pipeline_log_.*\\.txt$", full.names = TRUE)
      recent_log_msg <- ""
      latest_log_name <- ""
      if (length(log_files) > 0) {
        latest_log <- log_files[order(file.info(log_files)$mtime, decreasing = TRUE)][1]
        latest_log_name <- basename(latest_log)
        log_tail <- tail(readLines(latest_log, warn = FALSE), 30)
        safe_tail <- gsub("\\{", "{{", gsub("\\}", "}}", log_tail))
        recent_log_msg <- paste(safe_tail, collapse = "\n")
      }
      stop(cli::format_error(c(
        "x" = "Authentic SWAT+ simulation execution failed with non-zero exit code ({status}).",
        "i" = "Ad-hoc fallback to static template tables is strictly prohibited by Data Integrity and Pipeline rules.",
        if (nzchar(recent_log_msg)) "!" = sprintf("Tail of log (%s):\n%s", latest_log_name, recent_log_msg) else NULL
      )))
    }
  }

  # 4. Verify & Ingest Authentic SWAT+ Hydrological & Nutrient Simulation Tables
  swat_scen_folder <- if (tolower(scenario) %in% c("base", "baseline")) "climate_baseline_landuse_baseline" else paste0("climate_baseline_landuse_", tolower(scenario))
  work_model_dir <- file.path(swat_work_root, swat_scen_folder, model_ds_folder)
  pers_model_dir <- file.path(swat_out_dir, swat_scen_folder, model_ds_folder)

  swat_exe_provenance <- "trial_reference_txtinout"
  if (isTRUE(is_trial)) {
    cli_alert_info('TRIAL mode: verifying SWAT+ output parser and raster exporter against mounted reference TxtInOut ({txtinout_dir}); full SWAT+ simulation runs when TRIAL=0.')
    if (!dir.exists(txtinout_dir)) {
      stop(sprintf("TRIAL mode reference TxtInOut directory not found: %s", txtinout_dir), call. = FALSE)
    }
    target_txtinout <- txtinout_dir
    sim_source <- "trial_reference_txtinout"
  } else {
    # Production reads ONLY this run's fresh working outputs (tempdir). The persisted copy under swat_out_dir
    # is an archive and must never be read back as a substitute for a failed run.
    cand_txtinouts <- c(
      if (nzchar(model_ds_folder)) file.path(swat_work_root, swat_scen_folder, model_ds_folder, "TxtInOut") else character(0),
      Sys.glob(file.path(swat_work_root, swat_scen_folder, paste0("*", toupper(model), "*"), "TxtInOut"))
    )
    cand_txtinouts <- unique(cand_txtinouts[dir.exists(cand_txtinouts)])
    if (length(cand_txtinouts) == 0) {
      stop(cli::format_error(c(
        "x" = "No calibrated SWAT+ simulation outputs (TxtInOut) found for scenario '{scenario}' and model '{model}'.",
        "i" = "Checked run folder under: {file.path(swat_work_root, swat_scen_folder)}",
        "!" = "Fallback to defaults_dir/TxtInOut template is strictly prohibited in production mode."
      )))
    }
    target_txtinout <- cand_txtinouts[1]
    if (length(cand_txtinouts) > 1) {
      cand_norm <- unique(normalizePath(cand_txtinouts, winslash = "/", mustWork = FALSE))
      if (length(cand_norm) > 1) {
        stop(cli::format_error(c(
          "x" = "Ambiguous SWAT+ run outputs: {length(cand_norm)} TxtInOut folders match scenario '{scenario}' / model '{model}'.",
          "i" = "Candidates: {paste(cand_norm, collapse = '; ')}",
          "!" = "Refusing to pick one implicitly; remove stale run folders or set the downscale folder explicitly."
        )))
      }
    }

    # Verify Step 6 genuinely executed the SWAT+ binary and produced fresh CSVs
    done_marker <- file.path(target_txtinout, "_act4cap_swat_done.txt")
    run_log_f   <- file.path(target_txtinout, "swatplus_run.log")
    if (!file.exists(done_marker)) {
      stop(cli::format_error(c(
        "x" = "SWAT+ execution completion marker '_act4cap_swat_done.txt' is missing in '{target_txtinout}'.",
        "!" = "Step 6 (6_run_swatplus.py) did not complete a SWAT+ binary simulation; reading pre-existing template CSVs is strictly prohibited."
      )), call. = FALSE)
    }
    done_lines <- readLines(done_marker, warn = FALSE)
    if (!any(grepl("^status=OK$", trimws(done_lines)))) {
      stop(sprintf("SWAT+ completion marker '%s' lacks 'status=OK': %s", done_marker, paste(done_lines, collapse = " | ")), call. = FALSE)
    }
    swat_exe_provenance <- paste(trimws(done_lines), collapse = "; ")

    if (!file.exists(run_log_f)) {
      stop(sprintf("SWAT+ execution log 'swatplus_run.log' missing in '%s'.", target_txtinout), call. = FALSE)
    }
    log_txt <- paste(readLines(run_log_f, warn = FALSE), collapse = "\n")
    if (!grepl("execution successfully completed", log_txt, ignore.case = TRUE)) {
      stop(sprintf("SWAT+ log '%s' does not contain 'Execution successfully completed'.", run_log_f), call. = FALSE)
    }

    req_csvs <- file.path(target_txtinout, c("basin_wb_aa.csv", "basin_nb_aa.csv", "basin_ls_aa.csv"))
    missing_req <- basename(req_csvs[!file.exists(req_csvs) | file.info(req_csvs)$size <= 0])
    if (length(missing_req) > 0) {
      stop(sprintf("SWAT+ binary completed without writing non-empty required output table(s): %s", paste(missing_req, collapse = ", ")), call. = FALSE)
    }
    stale_req <- basename(req_csvs[file.info(req_csvs)$mtime < (dispatch_start - 2)])
    if (length(stale_req) > 0) {
      stop(sprintf(
        "Stale/pre-existing SWAT+ output table(s) detected in '%s' (mtime precedes Step 6 dispatch): %s",
        target_txtinout, paste(stale_req, collapse = ", ")
      ), call. = FALSE)
    }

    # Only persist working folder AFTER verifying genuine SWAT+ binary execution
    if (dir.exists(work_model_dir)) {
      dir.create(pers_model_dir, recursive = TRUE, showWarnings = FALSE)
      for (sub_d in c("landuse_input", "Nfertilizer_input", "scenario_files", "management_tables")) {
        src_sub <- file.path(work_model_dir, sub_d)
        if (dir.exists(src_sub)) {
          file.copy(src_sub, pers_model_dir, recursive = TRUE, overwrite = TRUE)
        }
      }
      dst_txt <- file.path(pers_model_dir, "TxtInOut")
      dir.create(dst_txt, recursive = TRUE, showWarnings = FALSE)
      txt_keep <- unique(c(
        list.files(target_txtinout, pattern = "\\.(csv|log|sim|dtl|sch|hru|lum|ini|con|out)$|^_act4cap_", full.names = TRUE, ignore.case = TRUE),
        list.files(file.path(work_model_dir, "management_tables"), full.names = TRUE)
      ))
      txt_keep <- txt_keep[file.exists(txt_keep)]
      if (length(txt_keep) > 0) file.copy(txt_keep, dst_txt, overwrite = TRUE)
    }

    sim_source <- "authentic_run_txtinout"
  }

  # Archive raw unmanipulated outputs of swatplus.exe into a dedicated subfolder (archive only; never read back).
  # The folder is emptied first so that files from a previous run can never be mistaken for this run's outputs.
  raw_out_dir <- if (!is.null(fn$swat$raw_outputs_dir)) fn$swat$raw_outputs_dir else file.path(swat_out_dir, "raw_swatplus_outputs")
  if (!nzchar(raw_out_dir) ||
      identical(normalizePath(raw_out_dir, winslash = "/", mustWork = FALSE),
                normalizePath(target_txtinout, winslash = "/", mustWork = FALSE))) {
    stop(sprintf("Refusing to clear raw archive folder '%s': it is empty or identical to the source TxtInOut.", raw_out_dir), call. = FALSE)
  }
  if (dir.exists(raw_out_dir)) unlink(list.files(raw_out_dir, full.names = TRUE, all.files = FALSE), recursive = TRUE)
  if (!dir.exists(raw_out_dir)) dir.create(raw_out_dir, recursive = TRUE)

  raw_files <- list.files(target_txtinout, pattern = "\\.(csv|txt|log|sim|out)$", full.names = TRUE, ignore.case = TRUE)
  if (length(raw_files) > 0) {
    copied <- file.copy(raw_files, raw_out_dir, overwrite = TRUE)
    if (!all(copied)) {
      stop(sprintf("Failed to archive %d raw SWAT+ output file(s) into %s: %s", sum(!copied), raw_out_dir,
                   paste(basename(raw_files[!copied]), collapse = ", ")), call. = FALSE)
    }
    cli_alert_success('Archived {length(raw_files)} raw swatplus.exe output files into: {basename(raw_out_dir)}/')
  }

  # Indicators are read from this run's TxtInOut only (single source of truth)
  wb_file <- file.path(target_txtinout, 'basin_wb_aa.csv')
  nb_file <- file.path(target_txtinout, 'basin_nb_aa.csv')
  ls_file <- file.path(target_txtinout, 'basin_ls_aa.csv')

  if (!file.exists(wb_file) || !file.exists(nb_file) || !file.exists(ls_file)) {
    stop(cli::format_error(c(
      "x" = "Authentic SWAT+ output tables (basin_wb_aa.csv, basin_nb_aa.csv, basin_ls_aa.csv) not found in '{target_txtinout}'.",
      "i" = "Simulation must complete successfully before synthesis. Ad-hoc coefficients are strictly prohibited."
    )))
  }

  cli_alert_info('Ingesting authentic SWAT+ catchment water balance and nutrient tables from {basename(target_txtinout)}...')
  
  # SWAT+ CSV reader that handles line 1 (run title) and line 3 (units row)
  read_swat_csv <- function(file_path) {
    if (!file.exists(file_path)) return(NULL)
    raw_lines <- readLines(file_path, warn = FALSE)
    if (length(raw_lines) < 4) return(NULL)
    col_names <- trimws(strsplit(raw_lines[2], ",")[[1]])
    col_names <- gsub("[^A-Za-z0-9_]", "", tolower(col_names))
    data_lines <- raw_lines[-c(1, 2, 3)]
    # Drop empty or unit-only rows if any remain
    data_lines <- data_lines[grepl("[0-9]", data_lines)]
    if (length(data_lines) == 0) return(NULL)
    dt <- fread(text = paste(c(paste(col_names, collapse = ","), data_lines), collapse = "\n"), fill = TRUE)
    # Convert numeric fields
    for (nm in names(dt)) {
      if (nm %in% c("name", "gis_id", "unit")) next
      if (!is.numeric(dt[[nm]])) dt[, (nm) := suppressWarnings(as.numeric(get(nm)))]
    }
    dt
  }

  wb_dt <- read_swat_csv(wb_file)
  nb_dt <- read_swat_csv(nb_file)
  ls_dt <- read_swat_csv(ls_file)

  if (is.null(wb_dt) || nrow(wb_dt) == 0) {
    stop(cli::format_error(c("x" = "Failed to parse authentic SWAT+ water balance table: {basename(wb_file)}")))
  }
  if (is.null(ls_dt) || nrow(ls_dt) == 0) {
    stop(cli::format_error(c("x" = "Failed to parse authentic SWAT+ landscape table: {basename(ls_file)}")))
  }

  # Enforce required SWAT+ simulation output columns (no silent 0.0 fallbacks)
  surq_val <- if ("surq_gen" %in% names(wb_dt)) mean(wb_dt$surq_gen, na.rm = TRUE) else if ("surq" %in% names(wb_dt)) mean(wb_dt$surq, na.rm = TRUE) else {
    stop("basin_wb_aa.csv lacks required surface runoff column ('surq_gen' or 'surq').", call. = FALSE)
  }
  precip_val <- if ("precip" %in% names(wb_dt)) mean(wb_dt$precip, na.rm = TRUE) else {
    stop("basin_wb_aa.csv lacks required precipitation column ('precip').", call. = FALSE)
  }
  flo_val <- if ("wateryld" %in% names(wb_dt)) mean(wb_dt$wateryld, na.rm = TRUE) else if ("flo" %in% names(wb_dt)) mean(wb_dt$flo, na.rm = TRUE) else {
    stop("basin_wb_aa.csv lacks required water yield column ('wateryld' or 'flo').", call. = FALSE)
  }

  n_leach_val <- if ("lat3no3" %in% names(ls_dt) && "surqno3" %in% names(ls_dt)) {
    has_tile <- "tileno3" %in% names(ls_dt)
    if (!has_tile) cli_alert_info("Column 'tileno3' absent from basin_ls_aa.csv; computing N loss from lat3no3 + surqno3 only.")
    mean(ls_dt$lat3no3 + ls_dt$surqno3 + if (has_tile) ls_dt$tileno3 else 0, na.rm = TRUE)
  } else if ("no3_gw" %in% names(ls_dt)) {
    mean(ls_dt$no3_gw, na.rm = TRUE)
  } else {
    stop("basin_ls_aa.csv lacks required nitrate leaching columns ('lat3no3'+'surqno3' or 'no3_gw').", call. = FALSE)
  }

  p_runoff_val <- if ("surqsolp" %in% names(ls_dt) && "lchlabp" %in% names(ls_dt)) {
    mean(ls_dt$surqsolp + ls_dt$lchlabp, na.rm = TRUE)
  } else if ("p_sol" %in% names(ls_dt)) {
    mean(ls_dt$p_sol, na.rm = TRUE)
  } else {
    stop("basin_ls_aa.csv lacks required phosphorus loss columns ('surqsolp'+'lchlabp' or 'p_sol').", call. = FALSE)
  }

  sed_val <- if ("sedyld" %in% names(ls_dt)) mean(ls_dt$sedyld, na.rm = TRUE) else if ("sed" %in% names(ls_dt)) mean(ls_dt$sed, na.rm = TRUE) else {
    stop("basin_ls_aa.csv lacks required sediment yield column ('sedyld' or 'sed').", call. = FALSE)
  }

  if (precip_val <= 0 || !is.finite(precip_val)) {
    stop(sprintf("Invalid mean precipitation (%s mm) in basin_wb_aa.csv.", precip_val), call. = FALSE)
  }
  runoff_ratio <- round(surq_val / precip_val, 4)

  cli_alert_success('Authentic SWAT+ Basin Responses: Precip={round(precip_val, 1)} mm, Runoff Ratio={runoff_ratio}, Water Yield={round(flo_val, 1)} mm, N Loss={round(n_leach_val, 3)} kg/ha, P Loss={round(p_runoff_val, 4)} kg/ha, Sediment={round(sed_val, 4)} t/ha')

  # 5. Synthesize Regional Summary Table from the basin-level (area-weighted) SWAT+ tables only.
  # HRU-level tables (hru_*_aa.csv) are archived but deliberately not used for indicators: an unweighted
  # HRU mean is a different estimator and switching to it conditionally would be an undeclared source change.
  indicator_source <- "basin_aa"

  swat_summary <- lu_dt[, .(
    total_area_km2        = round(sum(cell_area_km2, na.rm = TRUE), 2),
    cropland_area_km2     = round(sum(crp_area_km2, na.rm = TRUE), 2),
    mean_runoff_coef      = runoff_ratio,
    total_water_yield_mcm = round(sum(cell_area_km2, na.rm = TRUE) * flo_val * 0.001, 2),
    total_n_leaching_tons = round(sum(crp_area_km2, na.rm = TRUE) * 100 * n_leach_val / 1000, 2),
    total_p_runoff_tons   = round(sum(crp_area_km2, na.rm = TRUE) * 100 * p_runoff_val / 1000, 2),
    total_sediment_ktons  = round(sum(crp_area_km2, na.rm = TRUE) * 100 * sed_val / 1000, 2)
  ), by = .(Ns_reg, year)]

  swat_summary[, `:=`(
    model            = toupper(model),
    scenario         = scenario,
    macro_input_file = macro_out_name,
    downscale_file   = if (!is.null(downscale_outputs$lu_file)) basename(downscale_outputs$lu_file) else "none"
  )]
  setcolorder(swat_summary, c('model', 'scenario', 'macro_input_file', 'downscale_file', 'Ns_reg', 'year'))

  safe_fwrite(swat_summary, out_csv)

  # 6. Spatially explicit cell-level export (Parquet & GeoTIFF rasters)
  cell_swat <- lu_dt[, .(
    total_area_km2    = round(sum(cell_area_km2, na.rm = TRUE), 2),
    cropland_area_km2 = round(sum(crp_area_km2, na.rm = TRUE), 2),
    runoff_coef       = runoff_ratio,
    n_leach_kg_ha     = round(n_leach_val, 3),
    p_runoff_kg_ha    = round(p_runoff_val, 4),
    sediment_t_ha     = round(sed_val, 4),
    water_yield_mm    = round(flo_val, 2),
    water_yield_mcm   = round(sum(cell_area_km2, na.rm = TRUE) * flo_val * 0.001, 4),
    n_leach_tons      = round(sum(crp_area_km2, na.rm = TRUE) * 100 * n_leach_val / 1000, 4),
    p_runoff_tons     = round(sum(crp_area_km2, na.rm = TRUE) * 100 * p_runoff_val / 1000, 4),
    sediment_tons     = round(sum(crp_area_km2, na.rm = TRUE) * 100 * sed_val, 4)
  ), by = .(ns, Ns_reg, year)]

  cell_parquet <- target_cell_parquet
  write_cell_tabular_data(cell_swat, cell_parquet)
  cli_alert_success('Saved spatially explicit cell-level parquet: {basename(cell_parquet)}')

  tifs <- export_indicators_to_geotiff(
    cell_dt = cell_swat,
    indicator_cols = c('n_leach_kg_ha', 'p_runoff_kg_ha', 'sediment_t_ha', 'water_yield_mm',
                       'water_yield_mcm', 'n_leach_tons', 'p_runoff_tons', 'sediment_tons'),
    out_dir = swat_out_dir,
    prefix = raster_prefix,
    resolution = resolution,
    mapping_file = resolve_run_grid_mapping(downscale_outputs$lu_file, gamble_dir)
  )

  safe_saveRDS(list(
    swat_summary = swat_summary,
    cell_summary = cell_swat,
    rasters      = tifs,
    tag          = fn$tag,
    metadata     = list(
      model             = model,
      scenario          = scenario,
      macro_output      = macro_out_name,
      resolution        = resolution,
      date              = run_date,
      trial             = is_trial,
      tag               = fn$tag,
      swat_dir          = swat_dir,
      txtinout          = target_txtinout,
      hru_assets_dir    = defaults_dir,
      indicator_source  = indicator_source,
      simulation_source = sim_source,
      toolkit_provenance = toolkit_provenance,
      swat_exe_provenance = swat_exe_provenance
    )
  ), composite_rds)

  cli_alert_success('Saved authentic SWAT+ water quality summary: {basename(out_csv)} ({nrow(swat_summary)} records)')

  return(list(
    status            = 'completed',
    model             = model,
    scenario          = scenario,
    summary_csv       = out_csv,
    cell_parquet      = cell_parquet,
    cell_csv          = cell_parquet,
    rasters           = tifs,
    composite_rds     = composite_rds,
    swat_dir          = swat_out_dir,
    tag               = fn$tag,
    simulation_source = sim_source,
    indicator_source  = indicator_source,
    hru_assets_dir    = defaults_dir,
    toolkit_provenance = toolkit_provenance,
    swat_exe_provenance = swat_exe_provenance,
    cached            = FALSE
  ))
}
