# =============================================================================
# R/synthesis.R — Multi-Pillar Integration & Indicator Synthesis
# =============================================================================
# Merges downscaling, SWAT+ water quality, and Biodiversity Link (BII, cSAR, MSA)
# metrics into unified indicator tables and summary dashboards.
#
# Unified Structure:
#   outputs/<macro_output_stem>/<model>/<model>_<scenario>_<res>_<date>/synthesis/act4cap_integrated_synthesis_<tag>.csv
#   outputs/<macro_output_stem>/<model>/<model>_<scenario>_<res>_<date>/manifest.json
#   outputs/synthesis/act4cap_integrated_synthesis_<tag>.csv (central index)
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(cli)
})

if (!exists('construct_act4cap_output_filenames')) {
  if (file.exists('R/version_labels.R')) source('R/version_labels.R')
}
if (!exists('resolve_run_grid_mapping')) {
  if (file.exists('R/spatial_raster_export.R')) source('R/spatial_raster_export.R')
}

resolve_git_provenance <- function(gamble_dir = NULL) {
  orch_build_id <- if (file.exists('.build_id')) {
    trimws(paste(readLines('.build_id', warn = FALSE), collapse = ''))
  } else {
    tryCatch(trimws(system('git rev-parse --short HEAD', intern = TRUE)[1]), error = function(e) 'unknown')
  }
  if (is.null(orch_build_id) || is.na(orch_build_id) || !nzchar(orch_build_id)) orch_build_id <- 'unknown'

  gc_prov <- 'vendored_or_local'
  if (!is.null(gamble_dir) && nzchar(gamble_dir)) {
    prov_file <- file.path(gamble_dir, '.resolved_provenance')
    if (file.exists(prov_file)) {
      gc_prov <- trimws(paste(readLines(prov_file, warn = FALSE), collapse = ''))
    } else if (dir.exists(file.path(gamble_dir, '.git'))) {
      git_sha <- tryCatch(
        trimws(system(sprintf('git -C "%s" rev-parse --short HEAD', gamble_dir), intern = TRUE)[1]),
        error = function(e) ''
      )
      if (!is.null(git_sha) && !is.na(git_sha) && nzchar(git_sha)) gc_prov <- paste0('git:', git_sha)
    }
  }

  bio_ver <- if (requireNamespace('ACT4CAPbiodiversity', quietly = TRUE)) {
    as.character(utils::packageVersion('ACT4CAPbiodiversity'))
  } else {
    'not_loaded'
  }

  list(
    orchestrator_build_id       = orch_build_id,
    gamble_cascade_dir          = gamble_dir,
    gamble_cascade_provenance   = gc_prov,
    cascade_engine_source       = Sys.getenv('CASCADE_ENGINE_SOURCE', 'vendored'),
    # Commits of the vendored gamble-cascade and its cascade-core pin, and which large data files were placed
    # from the work drive with a matching sha256 (entrypoint.sh, tools/place_lfs_data.py)
    gamble_cascade_vendor       = if (!is.null(gamble_dir) && file.exists(file.path(gamble_dir, 'VENDOR_PROVENANCE.json')))
                                    jsonlite::read_json(file.path(gamble_dir, 'VENDOR_PROVENANCE.json')) else NULL,
    lfs_data_placement          = if (!is.null(gamble_dir) && file.exists(file.path(gamble_dir, '.lfs_placement.json')))
                                    jsonlite::read_json(file.path(gamble_dir, '.lfs_placement.json')) else NULL,
    act4cap_biodiversity_version = bio_ver
  )
}

synthesize_act4cap_results <- function(model,
                                       scenario,
                                       downscale_res,
                                       swat_res,
                                       bio_res,
                                       out_dir,
                                       force = FALSE,
                                       resolution = '10km',
                                       run_date = NULL,
                                       version_tag = NULL,
                                       macro_output = NULL,
                                       trial = FALSE,
                                       gamble_dir = NULL,
                                       ...) {
  is_trial <- isTRUE(trial) || identical(trial, '1') || identical(trial, 1L)
  # Resolve macro model output name / vintage
  macro_out_name <- resolve_macro_output_name(macro_output, downscale_res)

  fn <- construct_act4cap_output_filenames(
    model = model,
    scenario = scenario,
    macro_output = macro_out_name,
    downscale_csv = downscale_res$lu_csv,
    resolution = resolution,
    date = run_date,
    trial = is_trial,
    custom_tag = version_tag,
    out_dir = out_dir
  )

  synth_dir    <- fn$synthesis$dir_path
  synth_csv    <- fn$synthesis$csv
  central_dir  <- fn$synthesis$central_dir_path
  central_csv  <- fn$synthesis$central_csv
  manifest_file <- fn$synthesis$manifest_json

  # Check if synthesis already exists and upstream inputs were cached
  upstream_newly_computed <- (identical(swat_res$cached, FALSE)) || (identical(bio_res$cached, FALSE))
  if (!force && file.exists(synth_csv) && !upstream_newly_computed) {
    cli_alert_success('Reusing existing integrated multi-pillar synthesis CSV: {basename(synth_csv)} [FORCE=0]')
    return(synth_csv)
  }

  cli_alert_info('Compiling cross-pillar synthesis for {toupper(model)} [{fn$tag}]...')
  if (!dir.exists(synth_dir)) dir.create(synth_dir, recursive = TRUE)
  if (!dir.exists(central_dir)) dir.create(central_dir, recursive = TRUE)

  # 1. SWAT+ water quality summary (must exist if SWAT+ ran)
  swat_dt <- if (!is.null(swat_res)) {
    if (is.null(swat_res$summary_csv) || !file.exists(swat_res$summary_csv)) {
      stop(sprintf("SWAT+ pillar completed but summary CSV is missing: %s", as.character(swat_res$summary_csv)), call. = FALSE)
    }
    fread(swat_res$summary_csv)
  } else data.table()

  # 2. Biodiversity summaries (BII, cSAR; must exist if Biodiversity ran)
  bii_dt <- if (!is.null(bio_res)) {
    if (is.null(bio_res$bii_csv) || !file.exists(bio_res$bii_csv)) {
      stop(sprintf("Biodiversity pillar completed but BII summary CSV is missing: %s", as.character(bio_res$bii_csv)), call. = FALSE)
    }
    fread(bio_res$bii_csv)
  } else data.table()

  csar_dt <- if (!is.null(bio_res)) {
    if (is.null(bio_res$csar_csv) || !file.exists(bio_res$csar_csv)) {
      stop(sprintf("Biodiversity pillar completed but cSAR summary CSV is missing: %s", as.character(bio_res$csar_csv)), call. = FALSE)
    }
    fread(bio_res$csar_csv)
  } else data.table()

  # 3. Combine multi-pillar tables
  synth_dt <- data.table()

  if (nrow(swat_dt) > 0) {
    synth_dt <- copy(swat_dt)
  }

  if (nrow(bii_dt) > 0) {
    keep_cols <- c('Ns_reg', 'year', 'bii_overall_index', 'bii_prod_weighted', 'total_abandoned_km2', 'restored_km2')
    keep_cols <- intersect(keep_cols, names(bii_dt))
    bii_sub <- bii_dt[, ..keep_cols]
    if (nrow(synth_dt) > 0) {
      synth_dt <- merge(synth_dt, bii_sub, by = c('Ns_reg', 'year'), all = TRUE)
    } else {
      synth_dt <- bii_sub
    }
  }

  if (nrow(csar_dt) > 0) {
    keep_cols <- c('Ns_reg', 'year', 'csar_intactness_score', 'committed_extinctions')
    keep_cols <- intersect(keep_cols, names(csar_dt))
    csar_sub <- csar_dt[, ..keep_cols]
    if (nrow(synth_dt) > 0) {
      synth_dt <- merge(synth_dt, csar_sub, by = c('Ns_reg', 'year'), all = TRUE)
    } else {
      synth_dt <- csar_sub
    }
  }

  downscale_path <- if (!is.null(downscale_res$lu_parquet)) downscale_res$lu_parquet else downscale_res$lu_file
  downscale_name <- if (!is.null(downscale_path)) basename(downscale_path) else "none"

  if (nrow(synth_dt) == 0) {
    synth_dt <- data.table(model = toupper(model), scenario = scenario, status = 'no_post_models_run')
  } else {
    synth_dt[, model := toupper(model)]
    synth_dt[, scenario := scenario]
    synth_dt[, tag := fn$tag]
    synth_dt[, macro_input_file := macro_out_name]
    synth_dt[, downscale_file := downscale_name]
    setcolorder(synth_dt, c('model', 'scenario', 'tag', 'macro_input_file', 'downscale_file', 'Ns_reg', 'year'))
  }

  # Write to unified job directory
  safe_fwrite(synth_dt, synth_csv)
  # Also write to central synthesis directory for instant multi-model access
  safe_fwrite(synth_dt, central_csv)

  cli_alert_success('Saved integrated multi-pillar synthesis CSV: {basename(synth_csv)} ({nrow(synth_dt)} records)')

  # 4. Generate structured run manifest
  macro_input_path <- if (!is.null(downscale_res$input_vintage$path)) downscale_res$input_vintage$path else NULL
  macro_input_bytes <- if (!is.null(macro_input_path) && file.exists(macro_input_path)) {
    file.info(macro_input_path)$size
  } else {
    NA_real_
  }
  # The mapping the downscaling run used, not one re-resolved now (it could be another vintage)
  master_grid_pq <- if (!is.null(downscale_res$lu_file)) resolve_run_grid_mapping(downscale_res$lu_file, gamble_dir) else NA_character_

  manifest <- list(
    tag                  = fn$tag,
    model                = toupper(model),
    scenario             = scenario,
    macro_input_file     = macro_out_name,
    downscale_file       = downscale_name,
    resolution           = resolution,
    execution_mode       = if (is_trial) "TRIAL" else "PRODUCTION",
    timestamp_utc        = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    job_directory        = fn$job_dir,
    code_lineage         = resolve_git_provenance(gamble_dir),
    inputs_provenance    = list(
      macro_input_file       = macro_out_name,
      macro_input_path       = macro_input_path,
      macro_input_bytes      = macro_input_bytes,
      downscale_lu_file      = downscale_path,
      downscale_luc_file     = downscale_res$luc_file,
      master_grid_parquet    = master_grid_pq,
      swat_simulation_source = swat_res$simulation_source,
      swat_toolkit_provenance = swat_res$toolkit_provenance,
      swat_exe_provenance    = swat_res$swat_exe_provenance
    ),
    artifacts = list(
      synthesis = list(
        unified_csv = synth_csv,
        central_csv = central_csv
      ),
      water_quality = list(
        summary_csv   = swat_res$summary_csv,
        cells_parquet = if (!is.null(swat_res$cell_parquet)) swat_res$cell_parquet else swat_res$cell_csv,
        composite_rds = swat_res$composite_rds,
        rasters_count = length(swat_res$rasters)
      ),
      biodiversity = list(
        bii_csv       = bio_res$bii_csv,
        csar_csv      = bio_res$csar_csv,
        cells_parquet = if (!is.null(bio_res$cell_parquet)) bio_res$cell_parquet else bio_res$cell_csv,
        composite_rds = bio_res$composite_rds,
        rasters_count = length(bio_res$rasters)
      ),
      downscaling = list(
        dir_path = downscale_res$out_folder,
        lu_file  = downscale_path,
        luc_file = downscale_res$luc_file
      )
    )
  )

  if (!requireNamespace('jsonlite', quietly = TRUE)) {
    stop("Package 'jsonlite' is required to write run manifest.", call. = FALSE)
  }
  tmp_manifest <- file.path(dirname(manifest_file), sprintf(".tmp_%s_%s", Sys.getpid(), basename(manifest_file)))
  manifest_ok <- tryCatch({
    dir.create(dirname(manifest_file), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(manifest, tmp_manifest, pretty = TRUE, auto_unbox = TRUE)
    atomic_replace_file(tmp_manifest, manifest_file)
  }, error = function(e) {
    tryCatch(unlink(tmp_manifest, force = TRUE), error = function(e2) NULL)
    stop(sprintf("Failed to write run manifest '%s': %s", manifest_file, conditionMessage(e)), call. = FALSE)
  })
  if (!isTRUE(manifest_ok) || !file.exists(manifest_file)) {
    stop(sprintf("Failed to persist run manifest '%s'.", manifest_file), call. = FALSE)
  }
  cli_alert_success('Saved run manifest: {basename(manifest_file)}')

  # 5. Generate human-readable RUN_PROVENANCE.md in job directory
  prov_md <- file.path(fn$job_dir, "RUN_PROVENANCE.md")
  prov_lines <- c(
    sprintf("# Act4Cap Pipeline Run Provenance: %s", fn$tag),
    "",
    sprintf("- **Macro Model:** %s", toupper(model)),
    sprintf("- **Scenario:** %s", scenario),
    sprintf("- **Macro Input File:** `%s`", macro_out_name),
    sprintf("- **Downscaled Land Use:** `%s`", downscale_name),
    sprintf("- **Resolution:** %s", resolution),
    sprintf("- **Execution Mode:** %s", if (is_trial) "TRIAL" else "PRODUCTION"),
    sprintf("- **Run Date:** %s", if (!is.null(run_date) && nzchar(run_date)) run_date else format(Sys.Date(), "%Y%m%d")),
    sprintf("- **Timestamp (UTC):** %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
    "",
    "## Key Output Artifacts",
    sprintf("- **Integrated Synthesis:** `synthesis/%s`", basename(synth_csv)),
    if (!is.null(downscale_name) && downscale_name != "none") sprintf("- **Gamble-Cascade Downscaling:** `gamble-cascade/%s`", downscale_name) else NULL,
    if (!is.null(swat_res$summary_csv)) sprintf("- **SWAT+ Water Quality Summary:** `water_quality/%s`", basename(swat_res$summary_csv)) else NULL,
    if (!is.null(swat_res$cell_parquet)) sprintf("- **SWAT+ Cell Data (Parquet):** `water_quality/%s`", basename(swat_res$cell_parquet)) else NULL,
    if (!is.null(bio_res$bii_csv)) sprintf("- **Biodiversity Link BII:** `biodiversity/%s`", basename(bio_res$bii_csv)) else NULL,
    if (!is.null(bio_res$csar_csv)) sprintf("- **Biodiversity Link cSAR:** `biodiversity/%s`", basename(bio_res$csar_csv)) else NULL,
    if (!is.null(bio_res$cell_parquet)) sprintf("- **Biodiversity Link Cell Data (Parquet):** `biodiversity/%s`", basename(bio_res$cell_parquet)) else NULL
  )
  prov_lines <- unlist(prov_lines[!vapply(prov_lines, is.null, logical(1))])
  tmp_prov <- file.path(dirname(prov_md), sprintf(".tmp_%s_%s", Sys.getpid(), basename(prov_md)))
  prov_ok <- tryCatch({
    writeLines(prov_lines, tmp_prov)
    atomic_replace_file(tmp_prov, prov_md)
  }, error = function(e) {
    tryCatch(unlink(tmp_prov, force = TRUE), error = function(e2) NULL)
    stop(sprintf("Failed to write RUN_PROVENANCE.md '%s': %s", prov_md, conditionMessage(e)), call. = FALSE)
  })
  if (!isTRUE(prov_ok) || !file.exists(prov_md)) {
    stop(sprintf("Failed to persist RUN_PROVENANCE.md '%s'.", prov_md), call. = FALSE)
  }

  # 6. Central registry index.
  #    Off the accelerator: one cumulative file, outputs/synthesis/runs_index.csv, updated in place.
  #    On the accelerator a job can add files to the project drive but not overwrite them, so the shared file
  #    could never be updated (job 28710's row was refused); each job writes its own row to
  #    outputs/synthesis/runs_index/job<id>.csv instead. read_runs_index() combines both.
  job_id <- resolve_job_id()
  index_file <- if (nzchar(job_id)) {
    file.path(central_dir, "runs_index", sprintf("job%s.csv", job_id))
  } else {
    file.path(central_dir, "runs_index.csv")
  }
  index_row <- data.table(
    tag              = fn$tag,
    model            = toupper(model),
    scenario         = scenario,
    macro_input_file = macro_out_name,
    downscale_file   = downscale_name,
    resolution       = resolution,
    run_date         = if (!is.null(run_date) && nzchar(run_date)) run_date else format(Sys.Date(), "%Y%m%d"),
    job_directory    = fn$rel_job_dir,
    synthesis_csv    = file.path("synthesis", basename(central_csv)),
    timestamp_utc    = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    job_id           = job_id
  )

  # Central registry index maintenance: never wipe existing history on a transient read error
  tryCatch({
    combined_idx <- index_row
    if (!nzchar(job_id) && file.exists(index_file)) {
      existing_idx <- fread(index_file)
      if (nrow(existing_idx) > 0 && "tag" %in% names(existing_idx)) {
        combined_idx <- rbind(existing_idx[tag != fn$tag], index_row, fill = TRUE)
      }
    }
    safe_fwrite(combined_idx, index_file)
    tryCatch(Sys.chmod(index_file, mode = "0666", use_umask = FALSE), error = function(e) NULL)
    cli_alert_success('Updated central runs index: {file.path(basename(dirname(index_file)), basename(index_file))}')
  }, error = function(e) {
    cli_alert_warning('Central runs index update bypassed ({conditionMessage(e)}); existing history preserved and run manifest saved in {basename(manifest_file)}')
  })

  return(synth_csv)
}

# Every run in the central registry: the cumulative runs_index.csv (runs off the accelerator) plus one
# runs_index/job<id>.csv per accelerator job. Columns missing from older rows are NA.
read_runs_index <- function(central_dir) {
  files <- c(file.path(central_dir, "runs_index.csv"),
             sort(list.files(file.path(central_dir, "runs_index"), pattern = "^job[0-9]+\\.csv$", full.names = TRUE)))
  files <- files[file.exists(files)]
  if (!length(files)) return(data.table())
  rbindlist(lapply(files, function(f) {
    dt <- fread(f)
    for (col in intersect(c("job_id", "run_date"), names(dt))) set(dt, j = col, value = as.character(dt[[col]]))
    dt
  }),
            use.names = TRUE, fill = TRUE)
}
