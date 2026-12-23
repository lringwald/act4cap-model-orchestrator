#!/usr/bin/env Rscript
# =============================================================================
# R/orchestrator.R — Main workflow runner for Act4Cap Integrated Modelling
# =============================================================================
Sys.umask("0000")
suppressPackageStartupMessages({
  library(cli)
  library(jsonlite)
  library(data.table)
})

# Load helper interfaces
source('R/run_identity.R')
source('R/version_labels.R')
source('R/cascade_interface.R')
source('R/swat_interface.R')
source('R/biodiversity_interface.R')
source('R/synthesis.R')
source('R/spatial_raster_export.R')
source('R/check_rules.R')

# Check (read-only) that rulebooks match the pinned agent-rules-hub commit; drift is reported, not fixed
tryCatch(check_agent_rules('.'),
         error = function(e) message('>>> [rules] rulebook pin check failed: ', conditionMessage(e)))

# 0. Resolve execution parameters from env or config.json
# config/config.json may only set known knobs (config/knobs.json): a misspelt or retired key (e.g. MACRO_OUTPUT) would
# otherwise be ignored without notice and the run would use a default instead.
check_config_keys <- function(cfg_file = 'config/config.json', knobs_file = 'config/knobs.json') {
  if (!file.exists(cfg_file)) return(invisible(TRUE))
  known <- vapply(jsonlite::read_json(knobs_file)$knobs, function(k) k$name, character(1))
  keys <- setdiff(names(jsonlite::read_json(cfg_file)), '_comment')
  bad <- setdiff(keys, known)
  if (length(bad)) stop(sprintf("%s sets unknown key(s): %s (known: config/knobs.json).", cfg_file, paste(bad, collapse = ', ')), call. = FALSE)
  invisible(TRUE)
}
check_config_keys()

get_param <- function(key, default = NULL) {
  val <- Sys.getenv(key, unset = '')
  if (nzchar(val)) return(val)
  if (file.exists('config/config.json')) {
    cfg <- jsonlite::fromJSON('config/config.json')
    if (!is.null(cfg[[key]])) return(as.character(cfg[[key]]))
  }
  return(default)
}

TASK              <- tolower(get_param('TASK', 'all'))
MACRO_MODEL       <- tolower(get_param('MACRO_MODEL', 'globiom'))
INPUT_FILE        <- get_param('INPUT_FILE', '')   # required: file name, or model=file pairs (R/cascade_interface.R)
CUSTOM_INPUT_FILE <- get_param('CUSTOM_INPUT_FILE', '')
DOWNSCALE_OUTPUT  <- get_param('DOWNSCALE_OUTPUT', 'auto')
SCENARIO          <- tolower(get_param('SCENARIO', 'base'))
POSTMODELS        <- tolower(get_param('POSTMODELS', 'all'))
RUN_SWAT_PARAM    <- get_param('RUN_SWAT', '1')
RUN_BIO_PARAM     <- get_param('RUN_BIODIVERSITY', '1')
RUN_SWAT          <- RUN_SWAT_PARAM %in% c('1', 'true', 'TRUE', 'yes')
RUN_BIODIVERSITY  <- RUN_BIO_PARAM %in% c('1', 'true', 'TRUE', 'yes')
YEARS             <- get_param('YEARS', 'all')
RESOLUTION        <- get_param('RESOLUTION', '10km')
NCORES            <- as.integer(get_param('NCORES', '4'))
TRIAL             <- (get_param('TRIAL', '0') %in% c('1', 'true', 'TRUE', 'yes')) || (TASK == 'trial')
FORCE            <- get_param('FORCE', '0') %in% c('1', 'true', 'TRUE', 'yes')
RUN_DATE         <- get_param('RUN_DATE', '')
VERSION_TAG      <- get_param('VERSION_TAG', '')
WORK_DIR         <- get_param('WORK_DIR', '/mnt/wdrv/ACT4CAP-model-pipeline')
OUTPUT_DIR       <- get_param('OUTPUT_DIR', '03_outputs')
INPUT_DIR        <- get_param('INPUT_DIR', '00_inputs/macro_models')
GAMBLE_DIR       <- get_param('CASCADING_GAMBLE_DIR', '')   # set by entrypoint.sh (vendored copy); required off the container
SWATPLUS_DIR     <- get_param('SWATPLUS_DIR', 'vendor/act4cap-swatplus')
BIODIVERSITY_DIR <- get_param('BIODIVERSITY_LINK_DIR', 'vendor/ACT4CAPbiodiversity')
BIO_MAX_UNCOVERED_SHARE <- suppressWarnings(as.numeric(get_param('BIO_MAX_UNCOVERED_SHARE', '0.02')))
if (is.na(BIO_MAX_UNCOVERED_SHARE) || BIO_MAX_UNCOVERED_SHARE < 0 || BIO_MAX_UNCOVERED_SHARE > 1)
  stop(sprintf("BIO_MAX_UNCOVERED_SHARE must be a number in [0, 1], got '%s'.", get_param('BIO_MAX_UNCOVERED_SHARE', '')), call. = FALSE)
CASCADE_ENGINE_SOURCE <- tolower(get_param('CASCADE_ENGINE_SOURCE', 'vendored'))
if (!identical(CASCADE_ENGINE_SOURCE, 'vendored'))
  stop(sprintf("CASCADE_ENGINE_SOURCE='%s' is not supported: only 'vendored' (the gamble-cascade commit in vendor/gamble-cascade).",
               CASCADE_ENGINE_SOURCE), call. = FALSE)
if (!nzchar(GAMBLE_DIR))
  stop("CASCADING_GAMBLE_DIR is not set: entrypoint.sh sets it to the vendored gamble-cascade; set it explicitly when running outside the container.",
       call. = FALSE)

# Auto-resolve working directory across cluster and Windows mount points
work_dir_resolved <- WORK_DIR
if (startsWith(work_dir_resolved, "/mnt/wdrv") && .Platform$OS.type == "windows") {
  mapped_t <- sub("^/mnt/wdrv/?", "T:/", work_dir_resolved)
  mapped_w <- sub("^/mnt/wdrv/?", "W:/", work_dir_resolved)
  if (is_accessible_dir(mapped_t)) {
    cli_alert_success("Windows host detected: mapped cluster mount {WORK_DIR} to project drive {mapped_t}")
    work_dir_resolved <- mapped_t
  } else if (is_accessible_dir(mapped_w)) {
    cli_alert_success("Windows host detected: mapped cluster mount {WORK_DIR} to accelerator drive {mapped_w}")
    work_dir_resolved <- mapped_w
  } else {
    stop(sprintf("WORK_DIR %s is not reachable from this Windows host (neither T: nor W: is mounted); set WORK_DIR explicitly.", WORK_DIR),
         call. = FALSE)
  }
}
# Macro-model inputs are looked up under WORK_DIR/INPUT_DIR only (an absolute INPUT_DIR is used as given)
if (!grepl("^(/|[A-Za-z]:)", INPUT_DIR)) INPUT_DIR <- file.path(work_dir_resolved, INPUT_DIR)

# Resolve downscaling suite directory strictly (no silent fallback to unrelated dev checkouts)
gamble_dir_resolved <- GAMBLE_DIR
if (startsWith(gamble_dir_resolved, "/mnt/wdrv") && .Platform$OS.type == "windows") {
  if (is_accessible_dir("T:/ACT4CAP-model-pipeline")) {
    gamble_dir_resolved <- sub("^/mnt/wdrv/?", "T:/", gamble_dir_resolved)
  } else if (is_accessible_dir("W:/ACT4CAP-model-pipeline")) {
    gamble_dir_resolved <- sub("^/mnt/wdrv/?", "W:/", gamble_dir_resolved)
  }
}
if (!is_accessible_dir(gamble_dir_resolved)) {
  stop(sprintf(
    "CASCADING_GAMBLE_DIR is not accessible: '%s'. Set CASCADING_GAMBLE_DIR explicitly; silent fallback to other paths is prohibited.",
    gamble_dir_resolved
  ), call. = FALSE)
}

# Auto-resolve SWAT+ directory across cluster and Windows mount points
swat_dir_resolved <- SWATPLUS_DIR
if (startsWith(swat_dir_resolved, "/mnt/wdrv") && .Platform$OS.type == "windows") {
  if (is_accessible_dir("T:/ACT4CAP-model-pipeline")) {
    swat_dir_resolved <- sub("^/mnt/wdrv/?", "T:/", swat_dir_resolved)
  } else if (is_accessible_dir("W:/ACT4CAP-model-pipeline")) {
    swat_dir_resolved <- sub("^/mnt/wdrv/?", "W:/", swat_dir_resolved)
  }
}
if (!identical(swat_dir_resolved, SWATPLUS_DIR)) {
  cli_alert_info('SWATPLUS_DIR mount translation (same share): {SWATPLUS_DIR} -> {swat_dir_resolved}')
}
# No candidate search: SWATPLUS_DIR is the single declared location (checked below once SWAT+ activation is known)

bio_dir_resolved <- BIODIVERSITY_DIR
# No candidate search: BIODIVERSITY_LINK_DIR is the single declared location (checked below once activation is known)

# 1. Resolve Active Subprocessing Models (POSTMODELS knob)
post_tokens <- trimws(unlist(strsplit(POSTMODELS, '[,+ ]')))
post_tokens <- post_tokens[nzchar(post_tokens)]
swat_requested <- ('all' %in% post_tokens || 'swat' %in% post_tokens) && !('none' %in% post_tokens)
bio_requested  <- ('all' %in% post_tokens || 'biodiversity' %in% post_tokens || 'bio' %in% post_tokens) && !('none' %in% post_tokens)
run_swat_active <- swat_requested && RUN_SWAT
# SWAT+ is held back until its redesign (review 2026-12-18): it has never run on WKUBE (job 22768 skipped every step
# and reported template outputs), its cell values are the basin mean copied to every cell and year
# (R/swat_interface.R), and its management step turns missing crop, date and fertiliser values into 0 and bare soil
# into corn (vendor/act4cap-swatplus/4_prepare_mgt_files.py); the fertiliser band it reads is written by no producer.
# ACT4CAP_SWAT_DEV=1 runs it for development only; its outputs are then not results.
if (run_swat_active && !identical(Sys.getenv("ACT4CAP_SWAT_DEV"), "1")) {
  stop(paste("SWAT+ is disabled until its redesign: its outputs are not cell-level results (basin mean copied to every",
             "cell; missing inputs set to 0 or corn). Set RUN_SWAT=0 (or POSTMODELS=biodiversity); ACT4CAP_SWAT_DEV=1",
             "runs it for development only."), call. = FALSE)
}
if (run_swat_active) cli::cli_alert_warning("ACT4CAP_SWAT_DEV=1: SWAT+ runs for development; its outputs are NOT results.")
run_bio_active  <- bio_requested && RUN_BIODIVERSITY

# Fail fast on declared post-model locations (before any downscaling work is spent)
if (run_swat_active && !is_accessible_dir(swat_dir_resolved)) {
  stop(sprintf("SWAT+ is active but SWATPLUS_DIR is not accessible: '%s'. Set SWATPLUS_DIR explicitly or disable SWAT+ (RUN_SWAT=0 / POSTMODELS=biodiversity).", swat_dir_resolved), call. = FALSE)
}
if (run_bio_active && !is_accessible_dir(bio_dir_resolved)) {
  stop(sprintf("Biodiversity is active but BIODIVERSITY_LINK_DIR is not accessible: '%s' (working dir: %s). Set BIODIVERSITY_LINK_DIR explicitly or disable it (RUN_BIODIVERSITY=0).", bio_dir_resolved, getwd()), call. = FALSE)
}

# 2. Resolve Macro Models (MACRO_MODEL knob)
macro_tokens <- trimws(unlist(strsplit(MACRO_MODEL, '[,+ ]')))
macro_tokens <- macro_tokens[nzchar(macro_tokens)]
all_macro_models <- c('globiom', 'capri', 'magnet')
bad_models <- setdiff(macro_tokens, c('all', all_macro_models))
if (length(bad_models) > 0) {
  stop(sprintf(
    "Unsupported MACRO_MODEL(s): [%s]. Supported models: %s.",
    paste(bad_models, collapse = ", "), paste(all_macro_models, collapse = ", ")
  ), call. = FALSE)
}
models_to_run <- if ('all' %in% macro_tokens) all_macro_models else unique(macro_tokens)

# 3. Resolve Scenarios (SCENARIO knob)
# Split on comma or semicolon only (not '+' or space, which appear in human-readable labels like 'GHG Pricing+Biodiversity')
scenario_tokens <- trimws(unlist(strsplit(SCENARIO, '[,;]')))
scenario_tokens <- scenario_tokens[nzchar(scenario_tokens)]
all_scenarios <- c(
  'base',
  'biodiversity',
  'techadoption',
  'techadoption_biodiversity',
  'ghg_pricing',
  'ghg_pricing_biodiversity'
)
normalize_scenario_token <- function(tk) {
  tl <- tolower(trimws(tk))
  tl_compact <- gsub("[[:space:]_+]+", "", tl)
  switch(
    tl_compact,
    "baseline"                 = "base",
    "base"                     = "base",
    "biodiversity"             = "biodiversity",
    "biod"                     = "biodiversity",
    "techadoption"             = "techadoption",
    "techadoptionbiodiversity" = "techadoption_biodiversity",
    "techadoptionbiodivesrity" = "techadoption_biodiversity",
    "ghgpricing"               = "ghg_pricing",
    "ghgpricingbiodiversity"   = "ghg_pricing_biodiversity",
    tl
  )
}
scenarios_to_run <- if ('all' %in% tolower(scenario_tokens)) {
  all_scenarios
} else {
  unique(vapply(scenario_tokens, normalize_scenario_token, character(1), USE.NAMES = FALSE))
}

# 4. Preview / Resolve input vintage & dynamic model/scenario discovery for explicit CSVs
active_input_file <- if (nzchar(CUSTOM_INPUT_FILE) && CUSTOM_INPUT_FILE != "none") CUSTOM_INPUT_FILE else INPUT_FILE
vintage_preview   <- resolve_macro_model_vintage(active_input_file, model = models_to_run[1], input_dir = INPUT_DIR, gamble_dir = gamble_dir_resolved)

csv_meta <- NULL
if (nzchar(active_input_file) && active_input_file != "latest" &&
    !is.null(vintage_preview$path) && file.exists(vintage_preview$path) &&
    grepl("\\.csv$", vintage_preview$path, ignore.case = TRUE) &&
    exists("discover_csv_models_and_scenarios")) {
  csv_meta <- discover_csv_models_and_scenarios(vintage_preview$path)
  if ('all' %in% macro_tokens && length(csv_meta$models) > 0) {
    matched_models <- intersect(csv_meta$models, all_macro_models)
    if (length(matched_models) == 0) {
      stop(sprintf(
        "No supported models (%s) found in %s. Found: [%s]",
        paste(all_macro_models, collapse = ", "), vintage_preview$name, paste(csv_meta$models, collapse = ", ")
      ), call. = FALSE)
    }
    models_to_run <- matched_models
  }
}

resolve_scenarios_for_model <- function(m_name, raw_tokens, default_scenarios, meta) {
  if (is.null(meta) || length(meta$scenarios_by_model) == 0) return(default_scenarios)
  avail <- meta$scenarios_by_model[[tolower(m_name)]]
  if (is.null(avail) || length(avail) == 0) {
    stop(sprintf(
      "Model %s has no LAND rows in %s. Available models: [%s]",
      toupper(m_name), vintage_preview$name, paste(meta$models, collapse = ", ")
    ), call. = FALSE)
  }
  if ('all' %in% tolower(raw_tokens)) {
    matched <- intersect(all_scenarios, avail)
    return(if (length(matched) > 0) matched else avail)
  }
  mapped <- vapply(unique(raw_tokens), function(tk) {
    tl <- tolower(trimws(tk))
    if (tl %in% avail) return(tl)
    canon <- normalize_scenario_token(tl)
    if (canon %in% avail) return(canon)
    if (canon == "base" && "baseline" %in% avail) return("baseline")
    if (canon == "biodiversity" && "biod" %in% avail) return("biod")
    canon
  }, character(1))
  mapped <- unique(unname(mapped))
  invalid_sc <- setdiff(mapped, avail)
  if (length(invalid_sc) > 0) {
    stop(sprintf(
      "Requested SCENARIO [%s] not found for model %s in %s. Available scenarios with LAND data: [%s]",
      paste(invalid_sc, collapse = ", "), toupper(m_name), vintage_preview$name, paste(avail, collapse = ", ")
    ), call. = FALSE)
  }
  mapped
}

job_grid_rows <- lapply(models_to_run, function(m) {
  sc_vec <- resolve_scenarios_for_model(m, scenario_tokens, scenarios_to_run, csv_meta)
  data.frame(model = m, scenario = sc_vec, stringsAsFactors = FALSE)
})
job_grid <- do.call(rbind, job_grid_rows)
rownames(job_grid) <- NULL
scenarios_to_run <- unique(job_grid$scenario)

# Run identity: the code state of this repository and the sha256 of each model's macro input. Both name every run
# folder and go into every stage stamp, so no stage can take over results of other code or another input.
code_state <- act4cap_code_state('.')
input_sha_by_model <- vapply(models_to_run, function(m)
  resolve_macro_model_vintage(active_input_file, model = m, input_dir = INPUT_DIR, gamble_dir = gamble_dir_resolved)$sha256, character(1))
set_act4cap_run_identity(code_state$state, input_sha_by_model)

cli_h1('Act4Cap Integrated Modelling Orchestrator')
cli_alert_info('Code State:        {code_state$state} [{code_state$source}; commit {code_state$commit}{if (isTRUE(code_state$dirty)) ", with uncommitted changes" else ""}]')
cli_alert_info('Task:              {toupper(TASK)}')
cli_alert_info('Macro Model(s):    {paste(toupper(models_to_run), collapse=", ")}')
cli_alert_info('Macro Input File:  {vintage_preview$name} [{vintage_preview$source}]')
if (DOWNSCALE_OUTPUT != "auto") cli_alert_info('Downscale Output:  {DOWNSCALE_OUTPUT}')
cli_alert_info('Scenario(s):       {paste(scenarios_to_run, collapse=", ")}')
cli_alert_info('Spatial Mediator:  Cascade Interface [{gamble_dir_resolved}]')
cli_alert_info('Subprocess Models: POSTMODELS={POSTMODELS} -> Water(SWAT+)={fifelse(run_swat_active, "ON", "OFF")}, Biodiversity={fifelse(run_bio_active, "ON", "OFF")}')
cli_alert_info('Cascade Source:    {CASCADE_ENGINE_SOURCE}')
cli_alert_info('Grid Resolution:   {RESOLUTION}')
cli_alert_info('Version Date:      {fifelse(nzchar(RUN_DATE) && RUN_DATE != "today", RUN_DATE, paste0(format(Sys.Date(), "%Y%m%d"), " (today)"))}')
if (nzchar(VERSION_TAG) && VERSION_TAG != "auto" && VERSION_TAG != "none") cli_alert_info('Custom Version Tag: {VERSION_TAG}')
cli_alert_info('Execution Mode:    {fifelse(TRIAL, "TRIAL (Fast verification slice)", "FULL (Production run)")}')
cli_alert_info('Force Re-run:      {fifelse(FORCE, "YES (Recomputing & overwriting)", "NO (reusing earlier outputs only with an identical stamp: code state, input sha256, settings)")}')
cli_alert_info('Allocated Cores:   {NCORES}')
cli_alert_info('Agent Rules:       agent-rules-hub, pinned at {fifelse(is.na(pinned_rules_hub(".")), "unknown", pinned_rules_hub("."))} (checked, not updated, at run time)')

if (!dir.exists(work_dir_resolved)) {
  ok <- tryCatch({ dir.create(work_dir_resolved, recursive = TRUE); TRUE }, error = function(e) FALSE)
  if (!ok) {
    if (.Platform$OS.type != "windows") {
      stop(sprintf("WORK_DIR '%s' does not exist and cannot be created; refusing to write to ephemeral container directory.", WORK_DIR), call. = FALSE)
    }
    cli_alert_warning("WORK_DIR {WORK_DIR} cannot be created on Windows. Using local workspace outputs.")
    work_dir_resolved <- "."
  }
}
out_path <- file.path(work_dir_resolved, OUTPUT_DIR)
if (!dir.exists(out_path)) dir.create(out_path, recursive = TRUE)

# 5. Construct execution grid (built in Step 4)
total_jobs <- nrow(job_grid)
parallel_models <- tolower(get_param("PARALLEL_MODELS", "0")) %in% c("1", "true", "yes")
n_workers <- if (parallel_models) min(NCORES, total_jobs) else 1L
inner_cores <- max(1L, floor(NCORES / n_workers))

cli_alert_info('Job Grid:          {total_jobs} total job(s)')
cli_alert_info('Worker Allocation: {n_workers} concurrent worker(s), each with {inner_cores} core(s)')

# 6. Worker execution function for a single (model, scenario) job
run_act4cap_pipeline_job <- function(m, sc, cores = 1L) {
  cli::cli_h2('Executing Job: Model [{toupper(m)}] x Scenario [{sc}]')
  
  # Step 1: Spatial Mediation & Downscaling (Cascade Interface)
  downscale_res <- NULL
  if (TASK %in% c('downscale', 'all', 'trial')) {
    cli::cli_alert_info('  [Step 1/3] Running Cascade Spatial Mediation (Downscaling) for {toupper(m)} ({sc})...')
    downscale_res <- run_act4cap_cascade_downscaling(
      model = m,
      scenario = sc,
      gamble_dir = gamble_dir_resolved,
      out_dir = out_path,
      years = YEARS,
      resolution = RESOLUTION,
      ncores = cores,
      trial = TRIAL,
      force = FORCE,
      input_file = active_input_file,
      input_dir = INPUT_DIR,
      downscale_output = DOWNSCALE_OUTPUT,
      run_date = RUN_DATE,
      version_tag = VERSION_TAG
    )
  } else {
    cli::cli_alert_info('  [Step 1/3] Skipping Spatial Mediation (TASK={TASK}). Locating existing mediated maps...')
    job_vintage <- resolve_macro_model_vintage(active_input_file, model = m, input_dir = INPUT_DIR, gamble_dir = gamble_dir_resolved)
    expected_job_dir <- if (!is.null(job_vintage$name)) {
      construct_job_dir(
        out_dir = out_path,
        model = m,
        scenario = sc,
        macro_output = job_vintage$name,
        resolution = RESOLUTION,
        date = RUN_DATE,
        trial = TRIAL,
        custom_tag = VERSION_TAG
      )
    } else NULL
    downscale_res <- locate_existing_downscaling(m, sc, out_path, gamble_dir_resolved, downscale_output = DOWNSCALE_OUTPUT, job_dir = expected_job_dir)
    if (is.null(downscale_res$lu_file) || !file.exists(downscale_res$lu_file)) {
      stop(sprintf("TASK=%s requires existing downscaled outputs for %s (%s), but none were found in %s.", TASK, toupper(m), sc, out_path))
    }
    # Taken over only with an identical stamp: same code state, same input sha256, same settings
    check_downscale_stamp(downscale_res$lu_file, expected_downscale_stamp(m, sc, job_vintage, gamble_dir_resolved, YEARS)$stamp)
    downscale_res$input_vintage <- job_vintage
    downscale_res$cached <- TRUE
  }
  
  # Resolve the exact macro input file vintage used for model m
  m_vintage <- if (!is.null(downscale_res$input_vintage)) {
    downscale_res$input_vintage
  } else {
    resolve_macro_model_vintage(active_input_file, model = m, input_dir = INPUT_DIR, gamble_dir = gamble_dir_resolved)
  }
  m_macro_name <- m_vintage$name
  cli::cli_alert_info('  Macro Model Vintage: {m_macro_name} [{m_vintage$source}]')
  
  # Step 2: Environmental Post-Modelling (Side-by-Side Twin Post-Models)
  swat_res <- NULL
  if ((TASK %in% c('swat', 'postprocess', 'all', 'trial')) && run_swat_active) {
    cli::cli_alert_info('  [Step 2A] Executing SWAT+ Water Quality for {toupper(m)} ({sc})...')
    swat_res <- run_act4cap_swat_postprocess(
      model = m,
      scenario = sc,
      downscale_outputs = downscale_res,
      out_dir = out_path,
      swat_dir = swat_dir_resolved,
      trial = TRIAL,
      force = FORCE,
      ncores = cores,
      resolution = RESOLUTION,
      run_date = RUN_DATE,
      version_tag = VERSION_TAG,
      macro_output = m_macro_name,
      gamble_dir = gamble_dir_resolved,
      work_dir = work_dir_resolved
    )
  }
  
  bio_res <- NULL
  if ((TASK %in% c('biodiversity', 'postprocess', 'all', 'trial')) && run_bio_active) {
    if (!is_accessible_dir(bio_dir_resolved)) {
      stop(sprintf("ACT4CAPbiodiversity directory not found ('%s').", bio_dir_resolved), call. = FALSE)
    }
    cli::cli_alert_info('  [Step 2B] Executing Biodiversity Link for {toupper(m)} ({sc})...')
    bio_res <- run_act4cap_biodiversity_postprocess(
      model = m,
      scenario = sc,
      downscale_outputs = downscale_res,
      out_dir = out_path,
      bio_dir = bio_dir_resolved,
      trial = TRIAL,
      force = FORCE,
      ncores = cores,
      resolution = RESOLUTION,
      run_date = RUN_DATE,
      version_tag = VERSION_TAG,
      macro_output = m_macro_name,
      gamble_dir = gamble_dir_resolved,
      work_dir = work_dir_resolved,
      max_uncovered_share = BIO_MAX_UNCOVERED_SHARE
    )
  }
  
  # Step 3: Multi-Pillar Synthesis and Indicator Packaging (converging 2A & 2B)
  synth_res <- NULL
  if (TASK %in% c('all', 'postprocess', 'trial')) {
    cli::cli_alert_info('  [Step 3/3] Packaging unified multi-pillar indicator synthesis for {toupper(m)} ({sc})...')
    synth_res <- synthesize_act4cap_results(
      model = m,
      scenario = sc,
      downscale_res = downscale_res,
      swat_res = swat_res,
      bio_res = bio_res,
      out_dir = out_path,
      force = FORCE,
      resolution = RESOLUTION,
      run_date = RUN_DATE,
      version_tag = VERSION_TAG,
      macro_output = m_macro_name,
      gamble_dir = gamble_dir_resolved,
      trial = TRIAL
    )
  }
  
  list(
    model = m,
    scenario = sc,
    downscale = downscale_res,
    swat = swat_res,
    bio = bio_res,
    synthesis = synth_res,
    status = "SUCCESS"
  )
}

# 6. Execute job grid (Parallel across workers if n_workers > 1)
results_summary <- list()

if (n_workers > 1 && requireNamespace("future.apply", quietly = TRUE) && requireNamespace("future", quietly = TRUE)) {
  cli_alert_info('Starting parallel execution via future.apply across {n_workers} worker processes...')
  future::plan(future::multisession, workers = n_workers)
  on.exit(future::plan(future::sequential), add = TRUE)
  
  results_list <- future.apply::future_lapply(seq_len(total_jobs), function(idx) {
    suppressPackageStartupMessages({
      library(cli)
      library(data.table)
    })
    m  <- job_grid$model[idx]
    sc <- job_grid$scenario[idx]
    run_act4cap_pipeline_job(m, sc, cores = inner_cores)
  }, future.seed = TRUE, future.packages = c("cli", "data.table"))
  
  for (res in results_list) {
    job_key <- paste0(res$model, "_", res$scenario)
    results_summary[[job_key]] <- res$synthesis
  }
} else {
  cli_alert_info('Executing {total_jobs} job(s) sequentially...')
  for (idx in seq_len(total_jobs)) {
    m  <- job_grid$model[idx]
    sc <- job_grid$scenario[idx]
    res <- run_act4cap_pipeline_job(m, sc, cores = NCORES)
    job_key <- paste0(m, "_", sc)
    results_summary[[job_key]] <- res$synthesis
  }
}

cli_h1('Act4Cap Orchestration Execution Completed Successfully')
cli_alert_success('All {total_jobs} requested job(s) completed across models [{paste(models_to_run, collapse=", ")}] and scenarios [{paste(scenarios_to_run, collapse=", ")}].')
cli_alert_info('Subprocessing modules executed: SWAT+={fifelse(run_swat_active, "YES", "NO")}, Biodiversity Link={fifelse(run_bio_active, "YES", "NO")}')
cli_alert_info('Output artifacts written to: {out_path}')

