# =============================================================================
# R/biodiversity_interface.R — ACT4CAP Biodiversity Post-Processor
# =============================================================================
# Connects the Act4Cap Orchestrator to the official ACT4CAPbiodiversity module
# (Rouet-Pollakis et al. / IIASA IBF team, adapted from Leclere et al. Nature 2020):
#   1. Land use change transitions (luc) ingested directly from GAMBLE-CASCADE.
#   2. Dynamic derivation of land abandonment (AbnCrpLnd, AbnGrsLnd, AbnMngFor)
#      and restoration (restored) age cohorts (10 to 80 years) via get_abdlnd().
#   3. Age-dependent ecological recovery curves (linear recovery to 80% of
#      undisturbed vegetation after 70+ years).
#   4. High-resolution master grid spatial conversion (GLOB_SimUID -> EEA_<res>ID)
#      using area weights from one_kmID_master_mapping_*.parquet.
#   5. Cell-level and regional calculation of:
#      - Biodiversity Intactness Index (BII) intactness & production-weighted score.
#      - Countryside Species-Area Relationship (cSAR16) committed extinctions & intactness.
#   6. Spatially explicit transition impact layer (delta BII and delta extinctions)
#      applied directly to transition raster files (luc).
#   7. Standardized cell Parquet and multi-band GeoTIFF raster exports (EPSG:3035).
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(cli)
  library(arrow)
})

if (!exists('export_indicators_to_geotiff')) {
  if (file.exists('R/spatial_raster_export.R')) source('R/spatial_raster_export.R')
}
if (!exists('construct_act4cap_output_filenames')) {
  if (file.exists('R/version_labels.R')) source('R/version_labels.R')
}

ensure_act4cap_biodiversity_pkg <- function(bio_dir = 'vendor/ACT4CAPbiodiversity') {
  if (requireNamespace('ACT4CAPbiodiversity', quietly = TRUE)) {
    suppressPackageStartupMessages(library('ACT4CAPbiodiversity', character.only = TRUE))
    return(TRUE)
  }
  cands <- c(
    bio_dir,
    file.path(getwd(), bio_dir),
    'vendor/ACT4CAPbiodiversity',
    '/app/vendor/ACT4CAPbiodiversity',
    '../ACT4CAPbiodiversity'
  )
  cands <- unique(cands[dir.exists(cands) & file.exists(file.path(cands, 'DESCRIPTION'))])
  for (cd in cands) {
    loaded <- tryCatch({
      devtools::load_all(cd, quiet = TRUE)
      TRUE
    }, error = function(e) FALSE)
    if (loaded) return(TRUE)
  }
  FALSE
}

run_act4cap_biodiversity_postprocess <- function(model,
                                                 scenario,
                                                 downscale_outputs,
                                                 out_dir,
                                                 bio_dir = 'vendor/ACT4CAPbiodiversity',
                                                 mapping_file = 'config/mapping_agmip_to_biodiversity_link.csv',
                                                 postmodel_mode = 'full',
                                                 trial = FALSE,
                                                 force = FALSE,
                                                 ncores = 4,
                                                 resolution = '10km',
                                                 run_date = NULL,
                                                 version_tag = NULL,
                                                 macro_output = NULL,
                                                 gamble_dir = NULL,
                                                 ...) {
  is_trial <- trial
  res_label <- normalize_grid_resolution(resolution)
  res_col   <- paste0('EEA_', res_label, 'ID')

  cli_h3('ACT4CAP Biodiversity Assessment [{toupper(model)} | {scenario}]')
  cli_alert_info('Biodiversity Engine: {bio_dir} (Mode: {toupper(postmodel_mode)}, Resolution: {res_label})')

  # Resolve macro model output name / vintage
  macro_out_name <- if (!is.null(macro_output) && nzchar(macro_output)) {
    macro_output
  } else if (!is.null(downscale_outputs$input_vintage$name)) {
    downscale_outputs$input_vintage$name
  } else if (!is.null(downscale_outputs$source_name)) {
    downscale_outputs$source_name
  } else {
    basename(downscale_outputs$lu_csv)
  }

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

  bio_out_dir         <- fn$biodiversity$dir_path
  bii_csv             <- fn$biodiversity$bii_csv
  csar_csv            <- fn$biodiversity$csar_csv
  composite_rds       <- fn$biodiversity$composite_rds
  target_cell_parquet <- fn$biodiversity$cell_parquet
  raster_prefix       <- fn$biodiversity$raster_prefix

  # Check if outputs already exist (unless force = TRUE)
  if (!force && file.exists(bii_csv) && file.exists(csar_csv) && file.exists(target_cell_parquet)) {
    cli_alert_success('Reusing existing Biodiversity Link outputs in {basename(bio_out_dir)} [FORCE=0]')
    return(list(
      status         = 'completed',
      model          = model,
      scenario       = scenario,
      summary_csv    = bii_csv,
      bii_csv        = bii_csv,
      csar_csv       = csar_csv,
      cell_parquet   = target_cell_parquet,
      cell_csv       = target_cell_parquet,
      composite_rds  = composite_rds,
      bio_dir        = bio_out_dir,
      tag            = fn$tag,
      cached         = TRUE
    ))
  }

  if (!dir.exists(bio_out_dir)) dir.create(bio_out_dir, recursive = TRUE)

  # 1. Load ACT4CAPbiodiversity package
  has_pkg <- ensure_act4cap_biodiversity_pkg(bio_dir)
  if (!has_pkg) {
    cli_alert_warning('ACT4CAPbiodiversity package could not be loaded; verifying vendor directory.')
  }

  # 2. Locate Land Use Change Transitions (luc) and Static Land Use (lu)
  luc_file <- if (!is.null(downscale_outputs$luc_parquet) && file.exists(downscale_outputs$luc_parquet)) {
    downscale_outputs$luc_parquet
  } else if (!is.null(downscale_outputs$luc_file) && file.exists(downscale_outputs$luc_file)) {
    downscale_outputs$luc_file
  } else {
    cand_dir <- if (!is.null(downscale_outputs$out_folder)) downscale_outputs$out_folder else out_dir
    cands <- list.files(cand_dir, pattern = sprintf('.*luc_%s\\.(parquet|csv)$', tolower(scenario)), full.names = TRUE)
    if (length(cands) == 0) cands <- list.files(cand_dir, pattern = '.*luc.*\\.(parquet|csv)$', full.names = TRUE)
    if (length(cands) > 0) cands[1] else NULL
  }

  lu_file <- if (!is.null(downscale_outputs$lu_parquet) && file.exists(downscale_outputs$lu_parquet)) {
    downscale_outputs$lu_parquet
  } else if (!is.null(downscale_outputs$lu_file) && file.exists(downscale_outputs$lu_file)) {
    downscale_outputs$lu_file
  } else {
    downscale_outputs$lu_csv
  }

  # Master grid parquet for SimUID -> EEA_<res>ID spatial aggregation
  master_map_file <- find_master_grid_parquet(gamble_dir)
  if (!is.null(master_map_file)) {
    cli_alert_success('Resolved Master Grid mapping parquet: {basename(master_map_file)}')
  } else {
    cli_alert_warning('Master Grid mapping parquet not found. Spatial conversion may use package internal SimUID data.')
  }

  # Load or synthesize transition records (always read all timesteps; slice by ns cells in TRIAL mode)
  luc_dt <- NULL
  if (!is.null(luc_file) && file.exists(luc_file)) {
    cli_alert_info('Ingesting authentic Land Use Change transition data: {basename(luc_file)}')
    luc_dt <- read_cell_tabular_data(luc_file, nrows = Inf)
  } else if (!is.null(lu_file) && file.exists(lu_file)) {
    cli_alert_info('Deriving transition events from consecutive land-use timesteps in: {basename(lu_file)}')
    lu_raw <- read_cell_tabular_data(lu_file, nrows = Inf)
    for (col in c('times', 'time')) if (col %in% names(lu_raw)) setnames(lu_raw, col, 'year', skip_absent = TRUE)
    for (col in c('area_km2', 'crp_area_km2')) if (col %in% names(lu_raw)) setnames(lu_raw, col, 'value', skip_absent = TRUE)
    if (!('Ns_reg' %in% names(lu_raw)) && 'region' %in% names(lu_raw)) setnames(lu_raw, 'region', 'Ns_reg')
    if (!('Ns_reg' %in% names(lu_raw))) lu_raw[, Ns_reg := 'EU']
    if (!('ns' %in% names(lu_raw)) && res_col %in% names(lu_raw)) setnames(lu_raw, res_col, 'ns')
    if (is_trial && uniqueN(lu_raw$ns) > 250L) {
      keep_ns <- head(sort(unique(lu_raw$ns)), 250L)
      lu_raw <- lu_raw[ns %in% keep_ns]
    }
    
    # Synthesize gross transition records from static annual stocks
    years_avail <- sort(unique(lu_raw$year))
    if (length(years_avail) >= 2) {
      syn_list <- list()
      for (i in 2:length(years_avail)) {
        y_prev <- years_avail[i - 1]
        y_curr <- years_avail[i]
        dt_prev <- lu_raw[year == y_prev]
        dt_curr <- lu_raw[year == y_curr]
        m_step <- merge(dt_prev, dt_curr, by = c('ns', 'Ns_reg', 'lu'), suffixes = c('_prev', '_curr'), all = TRUE)
        m_step[is.na(value_prev), value_prev := 0]
        m_step[is.na(value_curr), value_curr := 0]
        m_step[, diff := value_curr - value_prev]
        
        # Positive change treated as transition to class, negative as transition from class
        syn_trans <- m_step[abs(diff) > 1e-4, .(
          ns = ns,
          Ns_reg = Ns_reg,
          year = y_curr,
          from_class = fifelse(diff < 0, lu, 'OLD'),
          to_class   = fifelse(diff > 0, lu, 'OLD'),
          value      = abs(diff)
        )]
        syn_list[[length(syn_list) + 1]] <- syn_trans
      }
      luc_dt <- rbindlist(syn_list)
    }
  }

  if (is.null(luc_dt) || nrow(luc_dt) == 0) {
    stop(sprintf(
      'No valid land-use transition records available for %s (%s). Fabricated transition fallbacks are prohibited.',
      toupper(model), scenario
    ))
  }

  if (!has_pkg) {
    stop(sprintf(
      'ACT4CAPbiodiversity package could not be loaded from %s. Silent fallbacks are prohibited.',
      bio_dir
    ))
  }
  if (is.null(master_map_file) || !file.exists(master_map_file)) {
    stop('Master Grid mapping parquet (one_kmID_master_mapping_*.parquet) not found; required by ACT4CAPbiodiversity::get_biodiversity().')
  }

  # Harmonize column names for ACT4CAPbiodiversity
  for (col in c('times', 'time')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'year', skip_absent = TRUE)
  for (col in c('from', 'source_class')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'from_class', skip_absent = TRUE)
  for (col in c('to', 'target_class')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'to_class', skip_absent = TRUE)
  for (col in c('area_km2', 'crp_area_km2', 'area')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'value', skip_absent = TRUE)
  if (!('Ns_reg' %in% names(luc_dt)) && 'region' %in% names(luc_dt)) setnames(luc_dt, 'region', 'Ns_reg')
  if (!('Ns_reg' %in% names(luc_dt))) luc_dt[, Ns_reg := 'EU']
  if (!('ns' %in% names(luc_dt)) && res_col %in% names(luc_dt)) setnames(luc_dt, res_col, 'ns')
  luc_dt[, ns := as.integer(ns)]
  luc_dt[, year := as.integer(year)]
  luc_dt[, value := as.numeric(value)]
  luc_dt <- luc_dt[value > 0]

  if (is_trial && uniqueN(luc_dt$ns) > 250L) {
    keep_ns <- head(sort(unique(luc_dt$ns)), 250L)
    luc_dt <- luc_dt[ns %in% keep_ns]
    cli_alert_info('TRIAL mode: sliced to {length(keep_ns)} grid cells across all {uniqueN(luc_dt$year)} timesteps ({nrow(luc_dt)} transition rows).')
  }

  cli_alert_info('Processing {nrow(luc_dt)} land-use transition records through ACT4CAPbiodiversity...')

  # 3. Derive Abandonment, Restoration, and Age Cohorts via get_abdlnd()
  abn_lu_dt <- tryCatch({
    ACT4CAPbiodiversity::get_abdlnd(
      data = as.data.frame(luc_dt),
      LUmapping = 'AGMIP',
      resolution = res_col
    )
  }, error = function(e) {
    stop(sprintf('ACT4CAPbiodiversity::get_abdlnd failed for %s (%s): %s', toupper(model), scenario, e$message), call. = FALSE)
  })
  if (is.null(abn_lu_dt) || nrow(abn_lu_dt) == 0) {
    stop(sprintf('ACT4CAPbiodiversity::get_abdlnd returned empty output for %s (%s).', toupper(model), scenario))
  }

  # 4. Compute BII & cSAR with Age Recovery Curves via get_biodiversity()
  cli_alert_info('Computing dynamic BII and cSAR indicators with ecological recovery curves...')
  bio_calc_res <- tryCatch({
    ACT4CAPbiodiversity::get_biodiversity(
      data = abn_lu_dt,
      scen = scenario,
      get_bii = TRUE,
      get_csar = TRUE,
      LUmapping = 'AGMIP',
      resolution = res_col,
      path_mapping = master_map_file
    )
  }, error = function(e) {
    stop(sprintf('ACT4CAPbiodiversity::get_biodiversity failed for %s (%s): %s', toupper(model), scenario, e$message), call. = FALSE)
  })

  if (is.null(bio_calc_res) || is.null(bio_calc_res$bii_simu) || nrow(bio_calc_res$bii_simu) == 0) {
    stop(sprintf('ACT4CAPbiodiversity::get_biodiversity returned empty BII cell output for %s (%s).', toupper(model), scenario))
  }
  if (is.null(bio_calc_res$csar_simu) || nrow(bio_calc_res$csar_simu) == 0) {
    stop(sprintf('ACT4CAPbiodiversity::get_biodiversity returned empty cSAR cell output for %s (%s).', toupper(model), scenario))
  }

  # 5. Extract and Standardize Summaries and Cell Tables
  bii_simu_dt  <- as.data.table(bio_calc_res$bii_simu)
  csar_simu_dt <- as.data.table(bio_calc_res$csar_simu)
  bii_reg_dt   <- as.data.table(bio_calc_res$bii)
  csar_reg_dt  <- as.data.table(bio_calc_res$csar)
  abn_dt       <- as.data.table(abn_lu_dt)

  # Standardize column names
  setnames(bii_simu_dt, 'times', 'year', skip_absent = TRUE)
  setnames(bii_simu_dt, 'REGION', 'Ns_reg', skip_absent = TRUE)
  setnames(bii_simu_dt, 'score', 'bii_score', skip_absent = TRUE)
  setnames(bii_simu_dt, 'score_prod', 'bii_score_prod', skip_absent = TRUE)

  setnames(csar_simu_dt, 'times', 'year', skip_absent = TRUE)
  setnames(csar_simu_dt, 'REGION', 'Ns_reg', skip_absent = TRUE)
  setnames(csar_simu_dt, 'score', 'csar_intactness', skip_absent = TRUE)
  setnames(csar_simu_dt, 'extinctions', 'committed_extinctions', skip_absent = TRUE)

  # Merge cell-level BII and cSAR metrics
  cell_bio <- merge(
    bii_simu_dt[, .(ns, Ns_reg, year, total_area_km2 = value, bii_score, bii_score_prod)],
    csar_simu_dt[, .(ns, Ns_reg, year, committed_extinctions, csar_intactness)],
    by = c('ns', 'Ns_reg', 'year'),
    all = TRUE
  )

  # Extract abandoned and restored land areas per cell from abn_lu_dt
  setnames(abn_dt, 'times', 'year', skip_absent = TRUE)
  setnames(abn_dt, 'REGION', 'Ns_reg', skip_absent = TRUE)
  abn_summary_cell <- abn_dt[, .(
    abn_crplnd_km2       = sum(value[grepl('^AbnCrpLnd', LC)], na.rm = TRUE),
    abn_grslnd_km2       = sum(value[grepl('^AbnGrsLnd', LC)], na.rm = TRUE),
    abn_mngfor_km2       = sum(value[grepl('^AbnMngFor', LC)], na.rm = TRUE),
    total_abandoned_km2  = sum(value[grepl('^Abn', LC)], na.rm = TRUE),
    restored_km2         = sum(value[grepl('^restored', LC)], na.rm = TRUE)
  ), by = .(ns, Ns_reg, year)]

  cell_bio <- merge(cell_bio, abn_summary_cell, by = c('ns', 'Ns_reg', 'year'), all.x = TRUE)
  for (col in c('abn_crplnd_km2', 'abn_grslnd_km2', 'abn_mngfor_km2', 'total_abandoned_km2', 'restored_km2')) {
    cell_bio[is.na(get(col)), (col) := 0.0]
  }

  # Regional BII Summary
  setnames(bii_reg_dt, 'times', 'year', skip_absent = TRUE)
  setnames(bii_reg_dt, 'REGION', 'Ns_reg', skip_absent = TRUE)
  bii_summary <- bii_reg_dt[, .(
    total_area_km2      = round(value, 2),
    bii_overall_index   = round(score, 4),
    bii_prod_weighted   = round(score_prod, 4)
  ), by = .(Ns_reg, year)]

  # Regional cSAR Summary
  setnames(csar_reg_dt, 'times', 'year', skip_absent = TRUE)
  setnames(csar_reg_dt, 'REGION', 'Ns_reg', skip_absent = TRUE)
  csar_tot_ext <- csar_simu_dt[, .(committed_extinctions = sum(committed_extinctions, na.rm = TRUE)), by = .(Ns_reg, year)]
  csar_summary <- merge(csar_reg_dt, csar_tot_ext, by = c('Ns_reg', 'year'), all.x = TRUE)
  csar_summary <- csar_summary[, .(
    committed_extinctions   = round(committed_extinctions, 6),
    csar_intactness_score   = round(score, 6)
  ), by = .(Ns_reg, year)]

  # 6. Compute Authentic Timestep Deltas from ACT4CAPbiodiversity Cell Outputs
  # Net change per grid cell between consecutive simulation timesteps (0 on first year)
  cli_alert_info('Computing authentic cell-level timestep deltas from ACT4CAPbiodiversity outputs...')
  setorder(cell_bio, ns, Ns_reg, year)
  cell_bio[, `:=`(
    bio_delta_bii         = bii_score - data.table::shift(bii_score, n = 1L, type = 'lag'),
    bio_delta_bii_prod    = bii_score_prod - data.table::shift(bii_score_prod, n = 1L, type = 'lag'),
    bio_delta_extinctions = committed_extinctions - data.table::shift(committed_extinctions, n = 1L, type = 'lag'),
    bio_delta_csar        = csar_intactness - data.table::shift(csar_intactness, n = 1L, type = 'lag')
  ), by = .(ns, Ns_reg)]
  for (dcol in c('bio_delta_bii', 'bio_delta_bii_prod', 'bio_delta_extinctions', 'bio_delta_csar')) {
    cell_bio[is.na(get(dcol)), (dcol) := 0.0]
  }

  # 7. Write BII and cSAR Summary CSVs
  bii_summary[, `:=`(
    model            = toupper(model),
    scenario         = scenario,
    macro_input_file = macro_out_name,
    downscale_file   = if (!is.null(downscale_outputs$lu_file)) basename(downscale_outputs$lu_file) else "none"
  )]
  setcolorder(bii_summary, c('model', 'scenario', 'macro_input_file', 'downscale_file', 'Ns_reg', 'year'))
  safe_fwrite(bii_summary, bii_csv)
  cli_alert_success('Saved ACT4CAP Biodiversity BII summary: {basename(bii_csv)}')

  csar_summary[, `:=`(
    model            = toupper(model),
    scenario         = scenario,
    macro_input_file = macro_out_name,
    downscale_file   = if (!is.null(downscale_outputs$lu_file)) basename(downscale_outputs$lu_file) else "none"
  )]
  setcolorder(csar_summary, c('model', 'scenario', 'macro_input_file', 'downscale_file', 'Ns_reg', 'year'))
  safe_fwrite(csar_summary, csar_csv)
  cli_alert_success('Saved ACT4CAP Biodiversity cSAR summary: {basename(csar_csv)}')

  # 8. Export Cell Parquet and Multi-Band GeoTIFF Rasters (EPSG:3035)
  cell_parquet <- target_cell_parquet
  if (file.exists(cell_parquet)) tryCatch(unlink(cell_parquet, force = TRUE), error = function(e) NULL)
  write_cell_tabular_data(cell_bio, cell_parquet)
  tryCatch(Sys.chmod(cell_parquet, mode = "0666", use_umask = FALSE), error = function(e) NULL)
  cli_alert_success('Saved spatially explicit cell-level parquet: {basename(cell_parquet)}')

  raster_cols <- c(
    'bii_score',
    'bii_score_prod',
    'csar_intactness',
    'committed_extinctions',
    'total_abandoned_km2',
    'restored_km2',
    'bio_delta_bii',
    'bio_delta_extinctions'
  )
  avail_raster_cols <- intersect(raster_cols, names(cell_bio))

  tifs <- tryCatch(
    export_indicators_to_geotiff(
      cell_dt = cell_bio,
      indicator_cols = avail_raster_cols,
      out_dir = bio_out_dir,
      prefix = raster_prefix,
      resolution = resolution,
      gamble_dir = gamble_dir
    ),
    error = function(e) {
      cli_alert_warning('GeoTIFF raster export skipped: {e$message}')
      character(0)
    }
  )

  # 9. Save Composite Metadata RDS
  safe_saveRDS(list(
    bii_summary  = bii_summary,
    csar_summary = csar_summary,
    cell_summary = cell_bio,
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
      bio_dir           = bio_dir,
      postmodel_mode    = postmodel_mode,
      has_act4cap_pkg   = has_pkg,
      has_master_map    = !is.null(master_map_file)
    )
  ), composite_rds)

  return(list(
    status        = 'completed',
    model         = model,
    scenario      = scenario,
    summary_csv   = bii_csv,
    bii_csv       = bii_csv,
    csar_csv      = csar_csv,
    cell_parquet  = cell_parquet,
    cell_csv      = cell_parquet,
    composite_rds = composite_rds,
    rasters       = tifs,
    bio_dir       = bio_out_dir,
    tag           = fn$tag,
    cached        = FALSE
  ))
}
