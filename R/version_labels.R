# =============================================================================
# R/version_labels.R — Standardized Output Versioning & File Naming Engine
# =============================================================================
# Generates uniform, reproducible version labels across all Act4Cap outputs:
#   <model>_<scenario>_<macro_output_name>_<resolution>_<date>[_<custom_tag>][_job<id>][_TRIAL]
#
# job<id> is the accelerator job ID (ACT4CAP_JOB_ID, set by entrypoint.sh): a job on the project drive can add
# files but not overwrite them, so each job writes to its own run folder. Runs off the accelerator have none.
#
# Storage Standard:
#   - Regional / Aggregated Summaries: .csv (human-readable, spreadsheet-accessible)
#   - Pixel / Cell-Level Spatial Tables: .parquet (high-throughput, snappy-compressed)
#   - Spatial Grids: .tif (EPSG:3035 GeoTIFF rasters)
#   - In-memory State / Metadata Bundles: .rds
#
# Unified Hierarchical Output Architecture:
#   outputs/<macro_output_stem>/<model>/<model>_<scenario>_<res>_<date>[_<tag>][_job<id>][_TRIAL]_c<code state>_i<input sha256>/
#   (the last part, from R/run_identity.R, names the code state and macro input of the run; set by R/orchestrator.R)
#     ├── water_quality/   (regional summary .csv, 10km cells .parquet, composite .rds, rasters/)
#     ├── biodiversity/    (BII/cSAR summaries .csv, 10km cells .parquet, composite .rds, rasters/)
#     ├── synthesis/       (unified multi-pillar summary .csv, manifest.json)
#     └── gamble-cascade/  (mediated 10km land use .parquet, rasters, diagnostics)
#
#   outputs/synthesis/     (central index containing all scenario syntheses .csv)
# =============================================================================

if (!exists('act4cap_code_state', mode = 'function') && file.exists('R/run_identity.R')) source('R/run_identity.R')

suppressPackageStartupMessages({
  library(tools)
  if (requireNamespace('jsonlite', quietly = TRUE)) library(jsonlite)
})

is_accessible_dir <- function(path) {
  if (is.null(path) || !nzchar(path)) return(FALSE)
  if (.Platform$OS.type == "windows" && identical(Sys.getenv("ACT4CAP_SKIP_SMB_PROBES", "0"), "1") &&
      grepl("^[TWQ]:", path, ignore.case = TRUE)) {
    return(FALSE)
  }
  dir.exists(path)
}

resolve_macro_output_name <- function(macro_output = NULL, downscale_outputs = NULL) {
  if (!is.null(macro_output) && nzchar(macro_output)) return(macro_output)
  if (!is.null(downscale_outputs$input_vintage$name) && nzchar(downscale_outputs$input_vintage$name)) {
    return(downscale_outputs$input_vintage$name)
  }
  if (!is.null(downscale_outputs$source_name) && nzchar(downscale_outputs$source_name)) {
    return(downscale_outputs$source_name)
  }
  if (!is.null(downscale_outputs$lu_file) && nzchar(downscale_outputs$lu_file)) {
    return(basename(downscale_outputs$lu_file))
  }
  stop("Cannot resolve macro_output_name: neither macro_output nor downscale_outputs provenance was provided.")
}

clean_token <- function(x) {
  if (is.null(x) || !nzchar(x)) return("")
  # Strip extensions
  s <- tools::file_path_sans_ext(basename(x))
  # Replace spaces and punctuation with underscores
  s <- gsub("[^A-Za-z0-9_.-]", "_", s)
  # Collapse multiple underscores
  s <- gsub("_+", "_", s)
  # Trim leading/trailing underscores
  s <- gsub("^_|_$", "", s)
  s
}

extract_macro_output_stem <- function(macro_output = NULL, downscale_csv = NULL, model = "") {
  # 1. Check macro_output string / file name
  if (!is.null(macro_output) && nzchar(macro_output)) {
    tok <- clean_token(macro_output)
    if (nzchar(tok)) return(tok)
  }
  
  # 2. Check downscale file name if available
  if (!is.null(downscale_csv) && nzchar(downscale_csv)) {
    base <- basename(downscale_csv)
    # If standard DS_ACT4CAP_AgMIP_<MODEL>_<RES>_<DATE> format, extract informative core
    m <- regexec("DS_.*AgMIP_([A-Za-z0-9]+)_([0-9]+km)_([0-9]{8}|TRIAL)", base, ignore.case = TRUE)
    matches <- regmatches(base, m)[[1]]
    if (length(matches) >= 4) {
      return(sprintf("AgMIP_%s_%s", toupper(matches[2]), matches[4]))
    }
    tok <- clean_token(base)
    if (nzchar(tok)) return(tok)
  }
  
  # 3. Fallback to model identifier
  if (nzchar(model)) return(tolower(model))
  "macro"
}

# Accelerator job ID for the output path ("" off the accelerator); digits only.
resolve_job_id <- function() {
  id <- Sys.getenv("ACT4CAP_JOB_ID", "")
  if (nzchar(id) && !grepl("^[0-9]+$", id)) {
    stop(sprintf("ACT4CAP_JOB_ID must be the numeric accelerator job ID, got '%s'.", id), call. = FALSE)
  }
  id
}

job_id_token <- function() {
  id <- resolve_job_id()
  if (nzchar(id)) paste0("job", id) else NULL
}

construct_version_tag <- function(model,
                                  scenario,
                                  macro_output = NULL,
                                  downscale_csv = NULL,
                                  resolution = "10km",
                                  date = NULL,
                                  trial = FALSE,
                                  custom_tag = NULL) {
  is_trial <- isTRUE(trial) || identical(trial, "1") || identical(trial, 1L)
  
  m_str  <- tolower(clean_token(model))
  sc_str <- tolower(clean_token(scenario))
  
  # Macro model output name
  macro_stem <- extract_macro_output_stem(macro_output, downscale_csv, model)
  
  # Resolution (ensure 'km' suffix)
  res_clean <- tolower(clean_token(resolution))
  if (!grepl("km$", res_clean)) res_clean <- paste0(res_clean, "km")
  
  # Date (YYYYMMDD)
  date_str <- if (!is.null(date) && nzchar(date) && date != "auto" && date != "today") {
    clean_token(date)
  } else {
    format(Sys.Date(), "%Y%m%d")
  }
  
  # Custom tag (optional; 'auto' or 'none' inherits macro output stem without extra suffix)
  ctag_str <- if (!is.null(custom_tag) && nzchar(custom_tag) && custom_tag != "auto" && custom_tag != "none") {
    clean_token(custom_tag)
  } else {
    NULL
  }
  
  # Trial mode tag
  trial_str <- if (is_trial) "TRIAL" else NULL
  
  # Assemble non-empty components
  # Format: <model>_<scenario>_<macro_output_stem>_<res>_<date>[_<custom_tag>][_job<id>][_TRIAL]
  parts <- c(m_str, sc_str, macro_stem, res_clean, date_str, ctag_str, job_id_token(), trial_str)
  parts <- parts[nzchar(parts)]
  
  # De-duplicate adjacent identical tokens if macro_stem already contained model/scenario
  tag <- paste(parts, collapse = "_")
  tag <- gsub(sprintf("^%s_%s_%s_%s_", m_str, sc_str, m_str, sc_str), sprintf("%s_%s_", m_str, sc_str), tag)
  tag
}

construct_run_folder_name <- function(model,
                                      scenario,
                                      resolution = "10km",
                                      date = NULL,
                                      trial = FALSE,
                                      custom_tag = NULL) {
  is_trial <- isTRUE(trial) || identical(trial, "1") || identical(trial, 1L)

  m_str  <- tolower(clean_token(model))
  sc_str <- tolower(clean_token(scenario))

  res_clean <- tolower(clean_token(resolution))
  if (!grepl("km$", res_clean)) res_clean <- paste0(res_clean, "km")

  date_str <- if (!is.null(date) && nzchar(date) && date != "auto" && date != "today") {
    clean_token(date)
  } else {
    format(Sys.Date(), "%Y%m%d")
  }

  ctag_str <- if (!is.null(custom_tag) && nzchar(custom_tag) && custom_tag != "auto" && custom_tag != "none") {
    clean_token(custom_tag)
  } else {
    NULL
  }

  trial_str <- if (is_trial) "TRIAL" else NULL
  # Code state and macro-input sha256 of the run (R/run_identity.R): outputs of other code or inputs get another folder
  id_str <- if (exists("act4cap_run_identity_label", mode = "function")) act4cap_run_identity_label(model) else NULL

  parts <- c(m_str, sc_str, res_clean, date_str, ctag_str, job_id_token(), trial_str, id_str)
  parts <- parts[nzchar(parts)]
  paste(parts, collapse = "_")
}

construct_job_dir <- function(out_dir = "outputs",
                              model,
                              scenario,
                              macro_output = NULL,
                              downscale_csv = NULL,
                              resolution = "10km",
                              date = NULL,
                              trial = FALSE,
                              custom_tag = NULL) {
  m_str <- tolower(clean_token(model))
  macro_stem <- extract_macro_output_stem(macro_output, downscale_csv, model)
  if (!nzchar(macro_stem)) macro_stem <- "default_input"

  run_folder <- construct_run_folder_name(
    model = model,
    scenario = scenario,
    resolution = resolution,
    date = date,
    trial = trial,
    custom_tag = custom_tag
  )

  file.path(out_dir, macro_stem, m_str, run_folder)
}

# --- IO helpers enforcing standard file formats -------------------------------
atomic_replace_file <- function(tmp_path, target_path) {
  tryCatch(Sys.chmod(tmp_path, mode = "0666", use_umask = FALSE), error = function(e) NULL)
  if (file.exists(target_path)) {
    tryCatch(unlink(target_path, force = TRUE), error = function(e) NULL)
  }
  renamed <- isTRUE(suppressWarnings(file.rename(tmp_path, target_path)))
  if (!renamed) {
    copied <- isTRUE(suppressWarnings(file.copy(tmp_path, target_path, overwrite = TRUE)))
    if (copied && file.exists(target_path)) {
      tryCatch(unlink(tmp_path, force = TRUE), error = function(e) NULL)
      renamed <- TRUE
    }
  }
  if (!renamed || !file.exists(target_path)) {
    tryCatch(unlink(tmp_path, force = TRUE), error = function(e) NULL)
    return(FALSE)
  }
  tryCatch(Sys.chmod(target_path, mode = "0666", use_umask = FALSE), error = function(e) NULL)
  TRUE
}

safe_fwrite <- function(dt, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp_path <- file.path(dirname(path), sprintf(".tmp_%s_%s", Sys.getpid(), basename(path)))
  ok <- tryCatch({
    data.table::fwrite(dt, tmp_path)
    atomic_replace_file(tmp_path, path)
  }, error = function(e) {
    tryCatch(unlink(tmp_path, force = TRUE), error = function(e2) NULL)
    stop(sprintf("Failed to write CSV output to %s: %s", path, conditionMessage(e)), call. = FALSE)
  })
  if (!isTRUE(ok)) {
    stop(sprintf("Failed to write CSV output to %s", path), call. = FALSE)
  }
  invisible(TRUE)
}

safe_saveRDS <- function(object, file, ...) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  tmp_file <- file.path(dirname(file), sprintf(".tmp_%s_%s", Sys.getpid(), basename(file)))
  ok <- tryCatch({
    saveRDS(object, tmp_file, ...)
    atomic_replace_file(tmp_file, file)
  }, error = function(e) {
    tryCatch(unlink(tmp_file, force = TRUE), error = function(e2) NULL)
    stop(sprintf("Failed to write RDS output to %s: %s", file, conditionMessage(e)), call. = FALSE)
  })
  if (!isTRUE(ok)) {
    stop(sprintf("Failed to write RDS output to %s", file), call. = FALSE)
  }
  invisible(TRUE)
}

write_cell_tabular_data <- function(dt, parquet_path) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("Package 'arrow' is required to write Parquet cell tables; CSV fallback is prohibited.", call. = FALSE)
  }
  dir.create(dirname(parquet_path), recursive = TRUE, showWarnings = FALSE)
  tmp_p <- file.path(dirname(parquet_path), sprintf(".tmp_%s_%s", Sys.getpid(), basename(parquet_path)))
  ok <- tryCatch({
    arrow::write_parquet(as.data.frame(dt), tmp_p, compression = "snappy")
    atomic_replace_file(tmp_p, parquet_path)
  }, error = function(e) {
    tryCatch(unlink(tmp_p, force = TRUE), error = function(e2) NULL)
    stop(sprintf("Failed to write Parquet cell table to %s: %s", parquet_path, conditionMessage(e)), call. = FALSE)
  })
  if (!isTRUE(ok)) {
    stop(sprintf("Failed to write Parquet cell table to %s", parquet_path), call. = FALSE)
  }
  parquet_path
}

stage_remote_file_to_local <- function(file_path) {
  if (is.null(file_path) || !nzchar(file_path) || !file.exists(file_path)) return(file_path)
  if (!grepl("^/mnt/", file_path, ignore.case = TRUE)) return(file_path)
  finfo <- tryCatch(file.info(file_path), error = function(e) NULL)
  fsize <- if (!is.null(finfo)) finfo$size else NA_real_
  fmtime <- if (!is.null(finfo) && !is.na(finfo$mtime)) as.integer(finfo$mtime) else 0L
  if (is.na(fsize) || fsize <= 0) return(file_path)
  local_dir <- file.path(tempdir(), "act4cap_staged")
  if (!dir.exists(local_dir)) dir.create(local_dir, recursive = TRUE, showWarnings = FALSE)
  local_path <- file.path(local_dir, paste0(as.character(trunc(fsize)), "_", fmtime, "_", basename(file_path)))
  if (file.exists(local_path) && identical(tryCatch(file.info(local_path)$size, error = function(e) -1), fsize)) {
    return(local_path)
  }
  ok <- tryCatch(file.copy(file_path, local_path, overwrite = TRUE), error = function(e) FALSE)
  if (isTRUE(ok) && file.exists(local_path) && identical(tryCatch(file.info(local_path)$size, error = function(e) -1), fsize)) {
    return(local_path)
  }
  file_path
}

safe_fread <- function(file_path, ...) {
  loc <- stage_remote_file_to_local(file_path)
  data.table::fread(loc, ...)
}

read_cell_tabular_data <- function(file_path, nrows = Inf) {
  if (grepl("\\.parquet$", file_path, ignore.case = TRUE)) {
    if (!requireNamespace("arrow", quietly = TRUE)) {
      stop("Package 'arrow' is required to read Parquet cell tables.", call. = FALSE)
    }
    dt <- data.table::as.data.table(arrow::read_parquet(file_path, memory_map = FALSE))
    if (is.finite(nrows) && nrows < nrow(dt)) dt <- dt[seq_len(nrows)]
    return(dt)
  }
  safe_fread(file_path, nrows = nrows)
}

construct_act4cap_output_filenames <- function(model,
                                               scenario,
                                               macro_output = NULL,
                                               downscale_csv = NULL,
                                               resolution = "10km",
                                               date = NULL,
                                               trial = FALSE,
                                               custom_tag = NULL,
                                               out_dir = "outputs") {
  tag <- construct_version_tag(
    model = model,
    scenario = scenario,
    macro_output = macro_output,
    downscale_csv = downscale_csv,
    resolution = resolution,
    date = date,
    trial = trial,
    custom_tag = custom_tag
  )

  m_str <- tolower(clean_token(model))
  macro_stem <- extract_macro_output_stem(macro_output, downscale_csv, model)
  if (!nzchar(macro_stem)) macro_stem <- "default_input"
  run_folder <- construct_run_folder_name(
    model = model,
    scenario = scenario,
    resolution = resolution,
    date = date,
    trial = trial,
    custom_tag = custom_tag
  )
  rel_job_dir <- file.path(macro_stem, m_str, run_folder)

  # Unified Job Directory: outputs/<macro_stem>/<model>/<run_folder>/
  job_dir <- file.path(out_dir, rel_job_dir)
  
  # Subdirectories for each analytical pillar
  downscale_dir <- file.path(job_dir, "gamble-cascade")
  swat_out_dir  <- file.path(job_dir, "water_quality")
  bio_out_dir   <- file.path(job_dir, "biodiversity")
  synth_out_dir <- file.path(job_dir, "synthesis")
  
  # Central cross-model synthesis directory
  central_synth_dir <- file.path(out_dir, "synthesis")
  
  # Pixel-level tabular files enforce .parquet standard
  swat_cell_parquet <- file.path(swat_out_dir, sprintf("swat_plus_cells_%s.parquet", tag))
  bio_cell_parquet  <- file.path(bio_out_dir, sprintf("biodiversity_link_cells_%s.parquet", tag))
  downscale_parquet <- file.path(downscale_dir, sprintf("DS_ACT4CAP_AgMIP_%s_lu_%s.parquet", tag, tolower(scenario)))
  
  list(
    tag         = tag,
    macro_stem  = macro_stem,
    model_dir   = m_str,
    run_folder  = run_folder,
    rel_job_dir = rel_job_dir,
    job_dir     = job_dir,
    
    # Downscaling (Spatial Mediation)
    downscaling = list(
      dir_name    = "gamble-cascade",
      dir_path    = downscale_dir,
      lu_parquet  = downscale_parquet,
      lu_file     = downscale_parquet,
      lu_csv      = file.path(downscale_dir, sprintf("DS_ACT4CAP_AgMIP_%s_lu_%s.csv", tag, tolower(scenario)))
    ),
    
    # SWAT+ Water Quality
    # Regional summary: .csv
    # Pixel / cell-level table: .parquet
    # Raw swatplus.exe outputs: raw_swatplus_outputs/
    swat = list(
      dir_name        = "water_quality",
      dir_path        = swat_out_dir,
      raw_outputs_dir = file.path(swat_out_dir, "raw_swatplus_outputs"),
      summary_csv     = file.path(swat_out_dir, sprintf("swat_plus_water_quality_summary_%s.csv", tag)),
      cell_parquet    = swat_cell_parquet,
      cell_file       = swat_cell_parquet,
      cell_csv        = swat_cell_parquet, # backwards compatible alias
      composite_rds   = file.path(swat_out_dir, sprintf("swat_plus_composite_%s.rds", tag)),
      raster_prefix   = sprintf("swat_%s", tag)
    ),
    
    # Biodiversity Link
    # Regional summaries: .csv
    # Pixel / cell-level table: .parquet
    biodiversity = list(
      dir_name      = "biodiversity",
      dir_path      = bio_out_dir,
      bii_csv       = file.path(bio_out_dir, sprintf("biodiversity_link_bii_summary_%s.csv", tag)),
      csar_csv      = file.path(bio_out_dir, sprintf("biodiversity_link_csar_summary_%s.csv", tag)),
      cell_parquet  = bio_cell_parquet,
      cell_file     = bio_cell_parquet,
      cell_csv      = bio_cell_parquet, # backwards compatible alias
      composite_rds = file.path(bio_out_dir, sprintf("biodiversity_link_composite_%s.rds", tag)),
      raster_prefix = sprintf("biodiversity_%s", tag)
    ),
    
    # Multi-Pillar Synthesis (Regional executive index: .csv)
    synthesis = list(
      dir_name         = "synthesis",
      dir_path         = synth_out_dir,
      csv              = file.path(synth_out_dir, sprintf("act4cap_integrated_synthesis_%s.csv", tag)),
      central_csv      = file.path(central_synth_dir, sprintf("act4cap_integrated_synthesis_%s.csv", tag)),
      central_dir_path = central_synth_dir,
      manifest_json    = file.path(job_dir, "manifest.json")
    )
  )
}
