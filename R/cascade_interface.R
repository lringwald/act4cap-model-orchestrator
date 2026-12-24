# =============================================================================
# R/cascade_interface.R — Cascade Interface (gamble-cascade Downscaling)
# =============================================================================
# Connects the Act4Cap Orchestrator to gamble-cascade / cascadinggamble-core:
#   1. Resolves macro-economic input vintages (e.g. 20260916_compr_scens_merge.csv)
#   2. Invokes spatial mediation via run_downscaling.R
#   3. Generates/Locates mediated 10km land use & fertilizer allocation tables
#   4. Enforces strict 0% mass & area conservation across administrative units
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(cli)
  library(tools)
})

if (!exists('is_accessible_dir')) {
  if (file.exists('R/version_labels.R')) source('R/version_labels.R')
}

# Macro-model input file of one model. INPUT_FILE is required: one file name for all models, or "model=file" pairs
# separated by commas (e.g. "globiom=20261130_globiom.csv,capri=20261128_capri.csv"). The name is looked up only under
# input_dir (WORK_DIR/INPUT_DIR): <input_dir>/<model>/, <input_dir>/merged/, <input_dir>/. An absolute path is used as
# given. The former "latest" auto-detection (newest date prefix in any folder, then T:/W:/mnt guesses) is removed: a run
# must name its inputs (data-integrity P5). A name found in more than one place stops the run. The sha256 is recorded.
resolve_macro_model_vintage <- function(input_file = "", model = "globiom", input_dir = "00_inputs/macro_models", gamble_dir = NULL) {
  spec <- if (is.null(input_file)) "" else trimws(as.character(input_file))
  if (!nzchar(spec) || tolower(spec) %in% c("latest", "auto", "none"))
    stop(sprintf("INPUT_FILE is required for %s: name the macro-model input file (or model=file pairs); '%s' is not accepted.",
                 toupper(model), spec), call. = FALSE)
  if (grepl("=", spec, fixed = TRUE)) {
    pairs <- trimws(strsplit(spec, ",", fixed = TRUE)[[1]])
    kv <- do.call(rbind, lapply(pairs, function(x) {
      p <- trimws(strsplit(x, "=", fixed = TRUE)[[1]])
      if (length(p) != 2L || !nzchar(p[1]) || !nzchar(p[2])) stop("INPUT_FILE: malformed model=file pair '", x, "'", call. = FALSE)
      data.frame(model = tolower(p[1]), file = p[2])
    }))
    if (anyDuplicated(kv$model)) stop("INPUT_FILE names a model twice: ", spec, call. = FALSE)
    hit <- kv$file[kv$model == tolower(model)]
    if (!length(hit)) stop(sprintf("INPUT_FILE has no entry for %s: %s", toupper(model), spec), call. = FALSE)
    spec <- hit
  }
  cands <- if (grepl("^(/|[A-Za-z]:)", spec)) spec else
    unique(c(file.path(input_dir, model, spec), file.path(input_dir, "merged", spec), file.path(input_dir, spec)))
  found <- cands[file.exists(cands) & !dir.exists(cands)]
  if (!length(found))
    stop(sprintf("Macro-model input '%s' for %s not found (looked at: %s).", spec, toupper(model), paste(cands, collapse = ", ")), call. = FALSE)
  if (length(found) > 1L) {
    h <- vapply(found, function(f) digest::digest(file = f, algo = "sha256"), character(1))
    if (length(unique(h)) > 1L)
      stop(sprintf("Macro-model input '%s' exists with different contents in: %s", spec, paste(found, collapse = ", ")), call. = FALSE)
  }
  path <- found[1]
  sha <- digest::digest(file = path, algo = "sha256")
  cli_alert_success('Macro-model input for {toupper(model)}: {path} (sha256 {substr(sha, 1, 12)})')
  list(path = path, name = basename(path), source = "named", sha256 = sha, size = file.size(path))
}

discover_csv_models_and_scenarios <- function(csv_path) {
  if (is.null(csv_path) || !nzchar(csv_path) || !file.exists(csv_path)) {
    stop(sprintf("Macro input CSV not found: '%s'.", as.character(csv_path)), call. = FALSE)
  }
  if (!grepl("\\.csv$", csv_path, ignore.case = TRUE)) {
    return(list(models = character(0), scenarios_by_model = list(), all_scenarios = character(0)))
  }

  local_csv <- stage_remote_file_to_local(csv_path)
  hdr <- names(data.table::fread(local_csv, nrows = 0L, showProgress = FALSE))
  if (length(hdr) == 0) {
    stop(sprintf("Macro input CSV '%s' has no header columns.", basename(csv_path)), call. = FALSE)
  }

  idx <- match(c("model", "scenario", "variable"), tolower(trimws(hdr)))
  if (any(is.na(idx))) {
    stop(sprintf(
      "Macro input CSV '%s' lacks required column(s): %s",
      basename(csv_path), paste(c("model", "scenario", "variable")[is.na(idx)], collapse = ", ")
    ), call. = FALSE)
  }

  dt_meta <- data.table::fread(local_csv, select = idx, showProgress = FALSE)
  if (is.null(dt_meta) || nrow(dt_meta) == 0) {
    stop(sprintf("Macro input CSV '%s' contains 0 rows.", basename(csv_path)), call. = FALSE)
  }

  data.table::setnames(dt_meta, c("model", "scenario", "variable"))
  dt_meta <- dt_meta[tolower(trimws(as.character(variable))) == "land"]
  if (nrow(dt_meta) == 0) {
    stop(sprintf("Macro input CSV '%s' contains no LAND rows.", basename(csv_path)), call. = FALSE)
  }

  dt_meta[, `:=`(
    model = tolower(trimws(as.character(model))),
    scenario = tolower(trimws(as.character(scenario)))
  )]
  pairs <- unique(dt_meta[nzchar(model) & nzchar(scenario), .(model, scenario)])
  if (nrow(pairs) == 0) {
    stop(sprintf("Macro input CSV '%s' has no valid (model, scenario) pairs for LAND.", basename(csv_path)), call. = FALSE)
  }

  sc_by_m <- split(pairs$scenario, pairs$model)
  sc_by_m <- lapply(sc_by_m, unique)

  list(
    models = unique(pairs$model),
    scenarios_by_model = sc_by_m,
    all_scenarios = unique(pairs$scenario)
  )
}

ensure_downscale_parquet <- function(lu_file, model, scenario, out_dir) {
  if (is.null(lu_file) || !file.exists(lu_file)) return(lu_file)
  if (grepl('\\.parquet$', lu_file, ignore.case = TRUE)) return(lu_file)

  # Check if companion .parquet already exists next to the CSV
  companion_parquet <- sub('\\.csv$', '.parquet', lu_file, ignore.case = TRUE)
  if (file.exists(companion_parquet)) {
    cli_alert_success('Using standard Parquet cell table: {basename(companion_parquet)}')
    return(companion_parquet)
  }

  # Under Act4Cap project architecture rules, cell tables must be .parquet
  cli_alert_info('Standardizing legacy downscaled cell table to Parquet: {basename(companion_parquet)}...')
  upgraded <- tryCatch({
    dt <- read_cell_tabular_data(lu_file)
    write_cell_tabular_data(dt, companion_parquet)
    tryCatch(Sys.chmod(companion_parquet, mode = "0666", use_umask = FALSE), error = function(e) NULL)
    companion_parquet
  }, error = function(e) {
    # If source folder is read-only, write into out_dir/gamble-cascade/
    local_dir <- file.path(out_dir, sprintf('%s_%s', tolower(model), tolower(scenario)), 'gamble-cascade')
    if (!dir.exists(local_dir)) dir.create(local_dir, recursive = TRUE)
    local_parquet <- file.path(local_dir, basename(companion_parquet))
    tryCatch({
      dt <- read_cell_tabular_data(lu_file)
      write_cell_tabular_data(dt, local_parquet)
      tryCatch(Sys.chmod(local_parquet, mode = "0666", use_umask = FALSE), error = function(e) NULL)
      local_parquet
    }, error = function(err) {
      stop(sprintf("Failed to convert downscaled CSV '%s' to Parquet: %s", basename(lu_file), err$message), call. = FALSE)
    })
  })

  if (grepl('\\.parquet$', upgraded, ignore.case = TRUE)) {
    cli_alert_success('Successfully upgraded downscaled land use to Parquet: {basename(upgraded)}')
  }
  return(upgraded)
}

find_luc_companion <- function(lu_path, scenario) {
  if (is.null(lu_path) || !file.exists(lu_path)) return(NULL)
  f_dir <- dirname(lu_path)
  # 1. Exact stem match first (replaces _lu_ with _luc_ on the same run stem)
  exact_stem <- sub('_lu_', '_luc_', basename(lu_path), ignore.case = TRUE)
  exact_cands <- unique(c(
    file.path(f_dir, sub('\\.(csv|parquet)$', '.parquet', exact_stem, ignore.case = TRUE)),
    file.path(f_dir, exact_stem)
  ))
  exact_cands <- exact_cands[file.exists(exact_cands)]
  if (length(exact_cands) > 0) return(exact_cands[1])

  # 2. Fall back to single unambiguous _luc_<scenario> in the same folder
  cands <- list.files(
    f_dir,
    pattern = sprintf('_luc_%s\\.(parquet|csv)$', tolower(scenario)),
    full.names = TRUE,
    ignore.case = TRUE
  )
  if (length(cands) == 0) return(NULL)
  pqs <- cands[grepl('\\.parquet$', cands, ignore.case = TRUE)]
  chosen_pool <- if (length(pqs) > 0) pqs else cands
  if (length(chosen_pool) > 1) {
    stop(sprintf(
      "Ambiguous _luc_%s companion files in '%s': %s",
      tolower(scenario), f_dir, paste(basename(chosen_pool), collapse = ", ")
    ), call. = FALSE)
  }
  chosen_pool[1]
}

locate_existing_downscaling <- function(model, scenario, out_dir, gamble_dir, downscale_output = "auto", job_dir = NULL) {
  # 1. If explicit downscale_output folder or file was selected from target folder dropdown
  if (!is.null(downscale_output) && nzchar(downscale_output) && downscale_output != "auto" && downscale_output != "none") {
    target_cands <- c(
      if (!is.null(job_dir)) file.path(job_dir, "gamble-cascade", downscale_output) else NULL,
      if (!is.null(job_dir)) file.path(job_dir, downscale_output) else NULL,
      file.path(out_dir, downscale_output, "gamble-cascade"),
      file.path(out_dir, "gamble-cascade", downscale_output),
      Sys.glob(file.path(out_dir, "*", tolower(model), downscale_output, "gamble-cascade")),
      Sys.glob(file.path(out_dir, "*", tolower(model), downscale_output)),
      file.path(out_dir, "downscaling", downscale_output),
      file.path(out_dir, downscale_output),
      downscale_output
    )
    target_cands <- unique(target_cands[!is.null(target_cands)])
    for (tc in target_cands) {
      if (is_accessible_dir(tc)) {
        found <- list.files(
          tc,
          pattern = sprintf('_lu_%s\\.(parquet|csv)$', tolower(scenario)),
          full.names = TRUE,
          ignore.case = TRUE
        )
        found <- found[!grepl('_luc', found, ignore.case = TRUE)]
        found_m <- found[grepl(sprintf('_%s_', tolower(model)), basename(found), ignore.case = TRUE)]
        if (length(found_m) > 0) found <- found_m
        if (length(found) > 0) {
          parquet_f <- found[grepl('\\.parquet$', found, ignore.case = TRUE)]
          pool <- if (length(parquet_f) > 0) parquet_f else found
          if (length(pool) > 1) {
            stop(sprintf(
              'Ambiguous downscaling files in explicit DOWNSCALE_OUTPUT "%s" for %s (%s): %s',
              tc, toupper(model), scenario, paste(basename(pool), collapse = ", ")
            ), call. = FALSE)
          }
          lu_raw <- pool[1]
          lu_file <- ensure_downscale_parquet(lu_raw, model, scenario, out_dir)
          luc_file <- find_luc_companion(lu_file, scenario)
          cli_alert_success('Selected explicit downscaling output: {basename(lu_file)} [{dirname(lu_file)}]')
          return(list(
            model       = model,
            scenario    = scenario,
            lu_file     = lu_file,
            lu_parquet  = if (grepl('\\.parquet$', lu_file, ignore.case = TRUE)) lu_file else NULL,
            lu_csv      = lu_file,
            luc_file    = luc_file,
            luc_parquet = if (!is.null(luc_file) && grepl('\\.parquet$', luc_file, ignore.case = TRUE)) luc_file else NULL,
            luc_csv     = luc_file,
            out_folder  = dirname(lu_file),
            source_name = tools::file_path_sans_ext(basename(lu_file))
          ))
        }
      } else if (!grepl("^[TWQ]:", tc, ignore.case = TRUE) && file.exists(tc)) {
        lu_file <- ensure_downscale_parquet(tc, model, scenario, out_dir)
        luc_file <- find_luc_companion(lu_file, scenario)
        cli_alert_success('Selected explicit downscaling output file: {basename(lu_file)}')
        return(list(
          model       = model,
          scenario    = scenario,
          lu_file     = lu_file,
          lu_parquet  = if (grepl('\\.parquet$', lu_file, ignore.case = TRUE)) lu_file else NULL,
          lu_csv      = lu_file,
          luc_file    = luc_file,
          luc_parquet = if (!is.null(luc_file) && grepl('\\.parquet$', luc_file, ignore.case = TRUE)) luc_file else NULL,
          luc_csv     = luc_file,
          out_folder  = dirname(lu_file),
          source_name = tools::file_path_sans_ext(basename(lu_file))
        ))
      }
    }
    stop(sprintf(
      'Explicitly requested DOWNSCALE_OUTPUT "%s" for %s (%s) was not found.',
      downscale_output, toupper(model), scenario
    ), call. = FALSE)
  }

  if (identical(downscale_output, "none")) {
    return(list(
      model       = model,
      scenario    = scenario,
      lu_file     = NULL,
      lu_parquet  = NULL,
      lu_csv      = NULL,
      out_folder  = out_dir,
      source_name = toupper(model)
    ))
  }

  # 2. Strictly search ONLY inside this run's job_dir (no cross-vintage, cross-run, or TRIAL->PROD fallback).
  #    To reuse outputs from a different run or vintage, pass DOWNSCALE_OUTPUT explicitly.
  pat <- sprintf('DS_.*AgMIP_%s_.*_lu_%s\\.(parquet|csv)$', model, tolower(scenario))
  job_dirs_to_check <- if (!is.null(job_dir) && nzchar(job_dir)) job_dir else character(0)
  job_roots <- unlist(lapply(job_dirs_to_check, function(jd) {
    gc_dir <- file.path(jd, "gamble-cascade")
    c(gc_dir, Sys.glob(file.path(gc_dir, "DS_*")), jd)
  }), use.names = FALSE)
  job_roots <- unique(job_roots[vapply(job_roots, is_accessible_dir, logical(1))])
  cands <- character(0)
  for (jr in job_roots) {
    found <- list.files(jr, pattern = pat, recursive = FALSE, full.names = TRUE, ignore.case = TRUE)
    cands <- c(cands, found)
  }
  cands <- unique(cands[!grepl('_luc', cands, ignore.case = TRUE)])
  if (length(cands) > 0) {
    # Prioritize .parquet over .csv if available
    parquet_cands <- cands[grepl('\\.parquet$', cands, ignore.case = TRUE)]
    pool <- if (length(parquet_cands) > 0) parquet_cands else cands
    if (length(pool) > 1) {
      stop(sprintf(
        "Ambiguous downscaled land-use files in job_dir '%s' for %s (%s): %s",
        job_dir, toupper(model), scenario, paste(basename(pool), collapse = ", ")
      ), call. = FALSE)
    }
    lu_raw <- pool[1]
    lu_file <- ensure_downscale_parquet(lu_raw, model, scenario, out_dir)
    luc_file <- find_luc_companion(lu_file, scenario)
    cli_alert_success('Located downscaled land-use file: {basename(lu_file)} [{dirname(lu_file)}]')
    return(list(
      model       = model,
      scenario    = scenario,
      lu_file     = lu_file,
      lu_parquet  = if (grepl('\\.parquet$', lu_file, ignore.case = TRUE)) lu_file else NULL,
      lu_csv      = lu_file, # backward compatible alias
      luc_file    = luc_file,
      luc_parquet = if (!is.null(luc_file) && grepl('\\.parquet$', luc_file, ignore.case = TRUE)) luc_file else NULL,
      luc_csv     = luc_file,
      out_folder  = dirname(lu_file),
      source_name = tools::file_path_sans_ext(basename(lu_file))
    ))
  }
  cli_alert_info('No pre-existing downscaled land-use file found for {toupper(model)} ({scenario}).')
  return(list(
    model       = model,
    scenario    = scenario,
    lu_file     = NULL,
    lu_parquet  = NULL,
    lu_csv      = NULL,
    luc_file    = NULL,
    luc_parquet = NULL,
    luc_csv     = NULL,
    out_folder  = out_dir,
    source_name = toupper(model)
  ))
}

# What a downscaling run depends on: the orchestrator code state (every file of the repository, vendored gamble-cascade
# included; R/run_identity.R), the sha256 of the macro-model input, and the run settings. Written as
# act4cap_downscale_stamp.json next to the outputs once the run has finished; outputs are taken over by a later stage
# or job only when its own stamp is identical (check_downscale_stamp), wherever they were found.
# The MNL prior the AgMIP downscaling must use, pinned in VENDOR_PROVENANCE.json ("prior"; user decision 2026-12-24:
# the 2026-12-23 runs ran without one because gamble-cascade's default AGMIP_PRIOR_SOURCE is "none"). No prior block,
# another source, or files without sha256 stop the run: there is no downscaling without the prior.
pinned_prior <- function(gamble_dir) {
  pr <- jsonlite::read_json(file.path(gamble_dir, "VENDOR_PROVENANCE.json"))$prior
  if (is.null(pr) || !identical(pr$source, "gamble_predictor"))
    stop("VENDOR_PROVENANCE.json pins no gamble_predictor prior (\"prior\" block): the AgMIP downscaling does not run without its MNL prior.", call. = FALSE)
  for (k in c("predictor", "design")) {
    if (!nzchar(pr[[k]] %||% "") || !grepl("^[0-9a-f]{64}$", pr[[paste0(k, "_sha256")]] %||% ""))
      stop(sprintf("VENDOR_PROVENANCE.json prior: '%s' needs a path and a sha256.", k), call. = FALSE)
  }
  if (!is.logical(pr$allow_c1_hard) || length(pr$allow_c1_hard) != 1)
    stop("VENDOR_PROVENANCE.json prior: allow_c1_hard must be true or false (the rulebook C.1 decision).", call. = FALSE)
  pr
}

# Stop unless gamble-cascade recorded the pinned prior for this run (its run manifest, key pixel_prior_models).
check_prior_applied <- function(job_downscale_dir, prior) {
  mf <- list.files(job_downscale_dir, pattern = "_run_manifest\\.json$", full.names = TRUE)
  if (length(mf) != 1) stop(sprintf("Expected one gamble-cascade run manifest in %s, found %d: cannot confirm the prior was applied.", job_downscale_dir, length(mf)), call. = FALSE)
  pm <- jsonlite::read_json(mf)$pixel_prior_models
  got <- c(source = pm$prior_source %||% "none", predictor = pm$predictor$sha256 %||% "", design = pm$design$sha256 %||% "",
           c1_override = as.character(isTRUE(pm$c1$override)))
  want <- c(source = "gamble_predictor", predictor = prior$predictor_sha256, design = prior$design_sha256,
            c1_override = as.character(isTRUE(prior$allow_c1_hard) && identical(pm$c1$status, "hard")))
  bad <- names(want)[got != want]
  if (length(bad)) stop(sprintf("gamble-cascade did not apply the pinned prior (%s: recorded %s, expected %s; %s).",
                                paste(bad, collapse = ", "), paste(got[bad], collapse = ", "), paste(want[bad], collapse = ", "), basename(mf)), call. = FALSE)
  invisible(pm)
}

downscale_stamp_spec <- function(model, scenario, vintage_info, gamble_dir, years, grid_mapping) {
  vp <- file.path(gamble_dir, "VENDOR_PROVENANCE.json")
  if (!file.exists(vp)) stop("VENDOR_PROVENANCE.json missing in ", gamble_dir, ": cannot tell which gamble-cascade commit runs.", call. = FALSE)
  if (is.null(vintage_info$sha256) || !grepl("^[0-9a-f]{64}$", vintage_info$sha256))
    stop("Macro-model input ", vintage_info$name, " has no sha256: results cannot be tied to their input.", call. = FALSE)
  v <- jsonlite::read_json(vp)
  pr <- pinned_prior(gamble_dir)
  list(model = tolower(model), scenario = tolower(scenario),
       orchestrator_code_state = act4cap_code_state()$state,
       input_file = vintage_info$name, input_sha256 = vintage_info$sha256,
       gamble_cascade_commit = v$gamble_cascade_commit, cascade_core_commit = v$cascade_core_commit,
       years = years, grid_mapping = grid_mapping,
       prior_source = pr$source, prior_predictor_sha256 = pr$predictor_sha256, prior_design_sha256 = pr$design_sha256,
       prior_allow_c1_hard = isTRUE(pr$allow_c1_hard))
}
downscale_stamp_path <- function(job_downscale_dir) file.path(job_downscale_dir, "act4cap_downscale_stamp.json")

# The stamp this run expects for (model, scenario): years and grid mapping as handed to gamble-cascade
expected_downscale_stamp <- function(model, scenario, vintage_info, gamble_dir, years) {
  grid_mapping <- jsonlite::read_json(file.path(gamble_dir, "VENDOR_PROVENANCE.json"))$grid_mapping
  if (is.null(grid_mapping) || !nzchar(grid_mapping))
    stop("VENDOR_PROVENANCE.json names no grid_mapping: the master mapping of the run must be pinned.", call. = FALSE)
  agmip_years <- if (is.null(years) || !nzchar(years) || tolower(years) == "all") "" else gsub("\\s", "", years)
  list(stamp = downscale_stamp_spec(model, scenario, vintage_info, gamble_dir, if (nzchar(agmip_years)) agmip_years else "all", grid_mapping),
       grid_mapping = grid_mapping, agmip_years = agmip_years)
}

# Stop unless the downscaled output next to lu_file carries exactly the expected stamp. Used for every downscaled
# output a run takes over: its own job folder, an explicit DOWNSCALE_OUTPUT, and TASK=biodiversity/postprocess.
check_downscale_stamp <- function(lu_file, stamp) {
  sp <- downscale_stamp_path(dirname(lu_file))
  if (!file.exists(sp))
    stop(sprintf("Downscaled output %s has no %s: it did not finish under this orchestrator, so the code and input that made it are unknown. Recompute it with this code (TASK=all; FORCE=1 or a new VERSION_TAG).",
                 lu_file, basename(sp)), call. = FALSE)
  old_spec <- jsonlite::read_json(sp)[names(stamp)]
  if (!stamps_identical(old_spec, stamp)) {
    diff <- names(stamp)[!vapply(names(stamp), function(k) stamps_identical(old_spec[[k]], stamp[[k]]), logical(1))]
    stop(sprintf("Downscaled output in %s was made from other code or inputs (differs in: %s; recorded %s, this run %s). Recompute it with this code (TASK=all; FORCE=1 or a new VERSION_TAG).",
                 dirname(lu_file), paste(diff, collapse = ", "), stamp_json(old_spec[diff]), stamp_json(stamp[diff])), call. = FALSE)
  }
  invisible(sp)
}

run_act4cap_cascade_downscaling <- function(model,
                                           scenario,
                                           gamble_dir,
                                           out_dir,
                                           years,
                                           resolution = "10km",
                                           ncores = 4,
                                           trial = FALSE,
                                           force = FALSE,
                                           input_file = "latest",
                                           input_dir = "00_inputs/macro_models",
                                           downscale_output = "auto",
                                           run_date = NULL,
                                           version_tag = NULL) {
  cli_alert_info('Initiating Cascade downscaling execution for model={toupper(model)}, scenario={scenario}...')
  is_trial <- trial
  
  # Resolve input file / latest vintage in macro_model folder
  vintage_info <- resolve_macro_model_vintage(
    input_file = input_file,
    model = model,
    input_dir = input_dir,
    gamble_dir = gamble_dir
  )

  eff_run_date <- if (!is.null(run_date) && nzchar(run_date) && grepl("^\\d{8}$", run_date)) run_date else format(Sys.Date(), "%Y%m%d")
  fn <- construct_act4cap_output_filenames(
    model = model,
    scenario = scenario,
    macro_output = vintage_info$name,
    resolution = resolution,
    date = eff_run_date,
    trial = is_trial,
    custom_tag = version_tag,
    out_dir = out_dir
  )
  tag <- fn$tag
  job_dir <- fn$job_dir
  job_downscale_dir <- fn$downscaling$dir_path
  
  # Pinned master mapping and year selection handed to gamble-cascade (VENDOR_PROVENANCE.json; YEARS knob)
  exp_stamp <- expected_downscale_stamp(model, scenario, vintage_info, gamble_dir, years)
  stamp <- exp_stamp$stamp; grid_mapping <- exp_stamp$grid_mapping; agmip_years <- exp_stamp$agmip_years

  # 1. Reuse earlier outputs (FORCE=0; this job folder, or an explicit DOWNSCALE_OUTPUT) only when they carry a stamp
  #    identical to this job's: same code state, same input sha256, same settings. A land-use file without a stamp is
  #    from a run that did not finish or predates stamps; with another stamp it came from other code or inputs. Both
  #    stop the job instead of mixing outputs (set FORCE=1 or a new VERSION_TAG).
  if (!force && downscale_output != "none") {
    existing <- locate_existing_downscaling(model, scenario, out_dir, gamble_dir, downscale_output = downscale_output, job_dir = job_dir)
    if (!is.null(existing$lu_file) && file.exists(existing$lu_file)) {
      check_downscale_stamp(existing$lu_file, stamp)
      cli_alert_success('Reusing finished downscaling with identical inputs and code: {basename(existing$lu_file)} [FORCE=0]')
      existing$input_vintage <- vintage_info
      existing$cached <- TRUE
      return(existing)
    }
  }

  # 2. Verify declared gamble-cascade directory strictly (no silent override or dev-checkout fallback)
  if (is.null(gamble_dir) || !nzchar(gamble_dir) || !is_accessible_dir(gamble_dir)) {
    stop(sprintf(
      "Cascade downscaling directory not accessible: '%s'. Silent fallback to other paths is prohibited.",
      as.character(gamble_dir)
    ), call. = FALSE)
  }
  valid_gamble <- gamble_dir
  
  # Trial mode runs the real pipeline (its outputs go to the trial-tagged job folder); the synthetic six-cell table it
  # used to write into 03_outputs is removed: invented values must not look like model outputs.

  # 4. Production dispatch via Rscript run_downscaling.R
  # gamble-cascade reads and caches the macro-model CSV itself, in the job's own data/intermediate.
  script_cand <- if (file.exists(file.path(valid_gamble, 'pipelines', 'AGMIP', 'run_downscaling.R'))) {
    'pipelines/AGMIP/run_downscaling.R'
  } else if (file.exists(file.path(valid_gamble, 'scripts', 'AGMIP', 'run_downscaling.R'))) {
    'scripts/AGMIP/run_downscaling.R'
  } else {
    'scripts/run_downscaling.R'
  }

  # Intermediates: a new, empty folder for this call. gamble-cascade otherwise falls back to the newest intermediate of an
  # earlier run with the same name (get_intermediate_path, intermediate_reuse); an empty folder holds none.
  temp_root <- if (.Platform$OS.type == "unix" && dir.exists("/tmp")) file.path("/tmp", "act4cap_intermediate") else file.path(out_dir, "intermediate")
  temp_dir_out <- file.path(temp_root, tolower(model), tolower(scenario),
                            sprintf("%s_pid%d_%s", substr(stamp$orchestrator_code_state, 1, 10), Sys.getpid(), format(Sys.time(), "%Y%m%dT%H%M%OS3", tz = "UTC")))
  if (dir.exists(temp_dir_out)) stop("Intermediate folder ", temp_dir_out, " already exists; refusing to share it with another run.", call. = FALSE)
  dir.create(temp_dir_out, recursive = TRUE, showWarnings = FALSE)
  # The job folder must not hold leftovers of an earlier attempt (they would mix with this run's outputs)
  prepare_fresh_stage_dir(job_downscale_dir, "Downscaling")
  cmd <- sprintf('Rscript %s %s %s "%s" "%s" "%s" "%s"', script_cand, model, scenario, vintage_info$name, job_downscale_dir, temp_dir_out, eff_run_date)
  cli_alert_info('Executing: {cmd} inside {valid_gamble} (Input vintage: {vintage_info$name})')
  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(valid_gamble)
  
  # Set environment overrides including resolved vintage file, output directory, resolution, and cores
  Sys.setenv(AGMIP_MODEL = tolower(model))
  Sys.setenv(SCENARIO = tolower(scenario))
  Sys.setenv(AGMIP_INPUT_FILE = vintage_info$name)
  Sys.setenv(INPUT_FILE = vintage_info$name)
  Sys.setenv(AGMIP_OUTPUT_DIR = job_downscale_dir)
  Sys.setenv(OUTPUT_DIR = job_downscale_dir)
  Sys.setenv(AGMIP_DIRECT_OUTPUT_DIR = "1")
  Sys.setenv(AGMIP_TEMP_DIR = temp_dir_out)
  Sys.setenv(TEMP_DIR = temp_dir_out)
  Sys.setenv(RUN_DATE = eff_run_date)
  Sys.setenv(FORCE = if (isTRUE(force)) "1" else "0")
  Sys.setenv(RESOLUTION = resolution)
  Sys.setenv(NCORES = as.character(ncores))
  Sys.setenv(AGMIP_GRID_MAPPING = grid_mapping)
  Sys.setenv(AGMIP_YEARS = agmip_years)
  # MNL prior (pinned_prior): gamble-cascade checks both files against the sha256 its config pins
  prior <- pinned_prior(valid_gamble)
  for (k in c("predictor", "design")) {
    pf <- file.path(valid_gamble, prior[[k]])
    if (!file.exists(pf)) stop(sprintf("Prior %s %s is missing (placed from the gamble-cascade data folder as an external input).", k, pf), call. = FALSE)
  }
  Sys.setenv(AGMIP_PRIOR_SOURCE = prior$source,
             AGMIP_GAMBLE_PREDICTOR = normalizePath(file.path(valid_gamble, prior$predictor), winslash = "/"),
             AGMIP_GAMBLE_DESIGN = normalizePath(file.path(valid_gamble, prior$design), winslash = "/"),
             AGMIP_ALLOW_C1_HARD = if (isTRUE(prior$allow_c1_hard)) "1" else "0")
  # cascade-core: the package the image installed from the vendored pin (Dockerfile; RemoteSha in its DESCRIPTION)
  if (!requireNamespace("cascadecore", quietly = TRUE))
    stop("cascade-core (package cascadecore) is not installed; the image installs it from vendor/gamble-cascade/external/cascade-core.", call. = FALSE)
  core_sha <- utils::packageDescription("cascadecore")$RemoteSha
  if (!identical(core_sha, stamp$cascade_core_commit))
    stop(sprintf("Installed cascadecore is commit %s, the vendored pin is %s.", as.character(core_sha), stamp$cascade_core_commit), call. = FALSE)
  Sys.setenv(CASCADE_CORE_PATH = "installed")
  if (vintage_info$path != vintage_info$name && file.exists(vintage_info$path)) {
    Sys.setenv(AGMIP_INPUT_DIR = dirname(vintage_info$path))
    Sys.setenv(INPUT_DIR = dirname(vintage_info$path))
  }
  
  # Execute downscaling
  if (file.exists(script_cand)) {
    res_code <- system(cmd)
    if (res_code != 0) {
      stop(sprintf('Cascade downscaling execution failed with exit code %s inside %s. Pre-computed fallback is prohibited under Data Integrity rules.', res_code, valid_gamble))
    }
  } else {
    stop(sprintf('Cascade downscaling script "%s" not found inside %s.', script_cand, valid_gamble))
  }
  
  res <- locate_existing_downscaling(model, scenario, out_dir, gamble_dir, job_dir = job_dir)
  if (is.null(res$lu_file) || !file.exists(res$lu_file)) {
    stop(sprintf('Cascade downscaling finished but no output land-use file could be found in %s.', job_downscale_dir))
  }
  res$input_vintage <- vintage_info
  check_prior_applied(dirname(res$lu_file), prior)
  unlink(temp_dir_out, recursive = TRUE)  # this call's own intermediates; kept only when the run fails
  jsonlite::write_json(c(stamp, list(finished_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), lu_file = basename(res$lu_file))),
                       downscale_stamp_path(dirname(res$lu_file)), auto_unbox = TRUE, pretty = TRUE)
  return(res)
}
