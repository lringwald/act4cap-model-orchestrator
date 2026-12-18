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
  if (!is.null(bio_dir) && nzchar(bio_dir) && dir.exists(bio_dir) && file.exists(file.path(bio_dir, 'DESCRIPTION'))) {
    if (requireNamespace('devtools', quietly = TRUE)) {
      devtools::load_all(bio_dir, quiet = TRUE)
      return(TRUE)
    }
    # In containers where devtools is absent, fall back to the installed package ONLY for the vendored path
    if (basename(bio_dir) == 'ACT4CAPbiodiversity' && requireNamespace('ACT4CAPbiodiversity', quietly = TRUE)) {
      suppressPackageStartupMessages(library('ACT4CAPbiodiversity', character.only = TRUE))
      return(TRUE)
    }
    stop(sprintf("Cannot load ACT4CAPbiodiversity from '%s': neither devtools nor installed package available.", bio_dir), call. = FALSE)
  }
  if (requireNamespace('ACT4CAPbiodiversity', quietly = TRUE) &&
      (is.null(bio_dir) || !nzchar(bio_dir) || bio_dir %in% c('vendor/ACT4CAPbiodiversity', '/app/vendor/ACT4CAPbiodiversity'))) {
    suppressPackageStartupMessages(library('ACT4CAPbiodiversity', character.only = TRUE))
    return(TRUE)
  }
  stop(sprintf("ACT4CAPbiodiversity package directory not found or missing DESCRIPTION: '%s'.", as.character(bio_dir)), call. = FALSE)
}

# Collapse the per-(cell, country) biodiversity table to one row per (cell, year) for rasters.
# Follows ACT4CAPbiodiversity's own definitions (biodiversity_calculation.R):
#   bii_score      = sum(area * BII) / sum(area)      -> area-weighted mean over the country parts (weight total_area_km2)
#   bii_score_prod = sum(pot_npp * BII) / sum(pot_npp) -> pot_npp is area x a per-cell constant, so also area-weighted
#   committed_extinctions, areas                       -> summed
#   csar_intactness = max(1 - extinctions, 0)          -> recomputed from the summed extinctions
# Deltas between periods are recomputed on the collapsed values. Checks that areas and extinctions are conserved.
collapse_bio_cells_to_ns <- function(cell_bio) {
  wmean <- function(x, w) { ok <- !is.na(x) & !is.na(w) & w > 0; if (any(ok)) sum(x[ok] * w[ok]) / sum(w[ok]) else NA_real_ }
  sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  ext <- intersect(c('total_area_km2', 'abn_crplnd_km2', 'abn_grslnd_km2', 'abn_mngfor_km2', 'total_abandoned_km2', 'restored_km2'),
                   names(cell_bio))
  out <- cell_bio[, c(
    list(n_regions = .N,
         bii_score      = wmean(bii_score, total_area_km2),
         bii_score_prod = wmean(bii_score_prod, total_area_km2),
         committed_extinctions = sum_na(committed_extinctions)),
    lapply(.SD, function(x) sum(x, na.rm = TRUE))
  ), by = .(ns, year), .SDcols = ext]
  out[, csar_intactness := fifelse(is.na(committed_extinctions), NA_real_, pmax(1 - committed_extinctions, 0))]
  for (v in c(ext, 'committed_extinctions')) {
    a <- sum(cell_bio[[v]], na.rm = TRUE); b <- sum(out[[v]], na.rm = TRUE)
    if (abs(a - b) > 1e-6 * max(1, abs(a)))
      stop(sprintf("collapse_bio_cells_to_ns: %s not conserved (%.6g before, %.6g after)", v, a, b), call. = FALSE)
  }
  setorder(out, ns, year)
  out[, `:=`(bio_delta_bii         = bii_score - data.table::shift(bii_score),
             bio_delta_bii_prod    = bii_score_prod - data.table::shift(bii_score_prod),
             bio_delta_extinctions = committed_extinctions - data.table::shift(committed_extinctions),
             bio_delta_csar        = csar_intactness - data.table::shift(csar_intactness)), by = ns]
  first <- out[, .I[1L], by = ns]$V1
  for (d in c('bio_delta_bii', 'bio_delta_bii_prod', 'bio_delta_extinctions', 'bio_delta_csar'))
    set(out, i = first[is.na(out[[d]][first])], j = d, value = 0)
  n_border <- uniqueN(out[n_regions > 1L, ns])
  if (n_border > 0) cli::cli_alert_info('Collapsed {n_border} cells shared by several countries to one raster value each.')
  out[]
}

run_act4cap_biodiversity_postprocess <- function(model,
                                                 scenario,
                                                 downscale_outputs,
                                                 out_dir,
                                                 bio_dir = 'vendor/ACT4CAPbiodiversity',
                                                 trial = FALSE,
                                                 force = FALSE,
                                                 ncores = 4,
                                                 resolution = '10km',
                                                 run_date = NULL,
                                                 version_tag = NULL,
                                                 macro_output = NULL,
                                                 gamble_dir = NULL,
                                                 ...) {
  is_trial <- isTRUE(trial) || identical(trial, "1") || identical(trial, 1L)
  res_label <- normalize_grid_resolution(resolution)
  res_col   <- paste0('EEA_', res_label, 'ID')

  cli_h3('ACT4CAP Biodiversity Assessment [{toupper(model)} | {scenario}]')
  cli_alert_info('Biodiversity Engine: {bio_dir} (Mode: {fifelse(is_trial, "TRIAL", "PRODUCTION")}, Resolution: {res_label})')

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

  bio_out_dir         <- fn$biodiversity$dir_path
  bii_csv             <- fn$biodiversity$bii_csv
  csar_csv            <- fn$biodiversity$csar_csv
  composite_rds       <- fn$biodiversity$composite_rds
  target_cell_parquet <- fn$biodiversity$cell_parquet
  raster_prefix       <- fn$biodiversity$raster_prefix

  # Check if outputs already exist (unless force = TRUE or downscaling was freshly recomputed)
  upstream_fresh <- identical(downscale_outputs$cached, FALSE)
  # A stage is complete only when its composite RDS exists: it is written last, after the summaries, the cell parquet
  # and every raster, and lists the rasters. A run that failed part-way (job 22770: CSVs and parquet written, rasters
  # failed) leaves no RDS and is recomputed instead of being reused as complete.
  stage_complete <- function() {
    if (!all(file.exists(c(bii_csv, csar_csv, target_cell_parquet, composite_rds)))) return(FALSE)
    rs <- tryCatch(readRDS(composite_rds)$rasters, error = function(e) NULL)
    length(rs) > 0 && all(file.exists(rs))
  }
  if (!force && !upstream_fresh && stage_complete()) {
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
      rasters        = readRDS(composite_rds)$rasters,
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

  # 2. Locate authentic Land Use Change Transitions (luc)
  luc_file <- if (!is.null(downscale_outputs$luc_parquet) && file.exists(downscale_outputs$luc_parquet)) {
    downscale_outputs$luc_parquet
  } else if (!is.null(downscale_outputs$luc_file) && file.exists(downscale_outputs$luc_file)) {
    downscale_outputs$luc_file
  } else if (!is.null(downscale_outputs$out_folder) && is_accessible_dir(downscale_outputs$out_folder)) {
    lu_hint <- downscale_outputs$lu_file
    if (!is.null(lu_hint) && file.exists(lu_hint) && exists('find_luc_companion')) {
      find_luc_companion(lu_hint, scenario)
    } else {
      cands <- list.files(
        downscale_outputs$out_folder,
        pattern = sprintf('_luc_%s\\.(parquet|csv)$', tolower(scenario)),
        full.names = TRUE,
        ignore.case = TRUE
      )
      pqs <- cands[grepl('\\.parquet$', cands, ignore.case = TRUE)]
      pool <- if (length(pqs) > 0) pqs else cands
      if (length(pool) > 1) {
        stop(sprintf(
          "Ambiguous _luc_%s files in '%s': %s",
          tolower(scenario), downscale_outputs$out_folder, paste(basename(pool), collapse = ", ")
        ), call. = FALSE)
      }
      if (length(pool) == 1) pool[1] else NULL
    }
  } else {
    NULL
  }

  if (is.null(luc_file) || !file.exists(luc_file)) {
    stop(sprintf(
      "Authentic Land Use Change transition table (_luc_%s.parquet) not found for %s (%s). Synthesizing gross transitions from net land-use stocks via 'OLD' is prohibited.",
      tolower(scenario), toupper(model), scenario
    ), call. = FALSE)
  }

  # Master grid parquet for SimUID -> EEA_<res>ID spatial aggregation
  # The same 1 km master mapping the downscaling run used (its sources_metadata.csv); stops if it is not available
  master_map_file <- resolve_run_grid_mapping(downscale_outputs$lu_file, gamble_dir)
  cli_alert_success('Master grid mapping of the downscaling run: {basename(master_map_file)}')

  if (!has_pkg) {
    stop(sprintf(
      'ACT4CAPbiodiversity package could not be loaded from %s. Silent fallbacks are prohibited.',
      bio_dir
    ), call. = FALSE)
  }

  cli_alert_info('Ingesting authentic Land Use Change transition data: {basename(luc_file)}')
  luc_dt <- read_cell_tabular_data(luc_file, nrows = Inf)
  if (is.null(luc_dt) || nrow(luc_dt) == 0) {
    stop(sprintf(
      'Land-use transition table %s is empty for %s (%s).',
      basename(luc_file), toupper(model), scenario
    ), call. = FALSE)
  }

  # Harmonize and validate column names for ACT4CAPbiodiversity
  for (col in c('times', 'time')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'year', skip_absent = TRUE)
  for (col in c('from', 'source_class')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'from_class', skip_absent = TRUE)
  for (col in c('to', 'target_class')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'to_class', skip_absent = TRUE)
  for (col in c('area_km2', 'crp_area_km2', 'area')) if (col %in% names(luc_dt)) setnames(luc_dt, col, 'value', skip_absent = TRUE)
  if (!('Ns_reg' %in% names(luc_dt)) && 'region' %in% names(luc_dt)) setnames(luc_dt, 'region', 'Ns_reg')
  if (!('Ns_reg' %in% names(luc_dt))) {
    stop("Transition table lacks required region column ('Ns_reg' or 'region').", call. = FALSE)
  }
  if (!('ns' %in% names(luc_dt)) && res_col %in% names(luc_dt)) setnames(luc_dt, res_col, 'ns')
  missing_luc_cols <- setdiff(c('ns', 'Ns_reg', 'year', 'from_class', 'to_class', 'value'), names(luc_dt))
  if (length(missing_luc_cols) > 0) {
    stop(sprintf(
      "Transition table %s lacks required column(s): %s",
      basename(luc_file), paste(missing_luc_cols, collapse = ', ')
    ), call. = FALSE)
  }
  ns_int <- suppressWarnings(as.integer(luc_dt$ns))
  yr_int <- suppressWarnings(as.integer(luc_dt$year))
  val_num <- suppressWarnings(as.numeric(luc_dt$value))
  if (any(is.na(ns_int)) || any(is.na(yr_int)) || any(is.na(val_num))) {
    stop(sprintf(
      "Transition table %s contains non-numeric/NA values in ns (%d NA), year (%d NA), or value (%d NA).",
      basename(luc_file), sum(is.na(ns_int)), sum(is.na(yr_int)), sum(is.na(val_num))
    ), call. = FALSE)
  }
  if (any(val_num < 0)) {
    stop(sprintf(
      "Transition table %s contains %d negative area transition(s) (min=%g).",
      basename(luc_file), sum(val_num < 0), min(val_num)
    ), call. = FALSE)
  }
  luc_dt[, `:=`(ns = ns_int, year = yr_int, value = val_num)]
  luc_dt <- luc_dt[value > 0]
  if (nrow(luc_dt) == 0) {
    stop(sprintf('No positive land-use transition records in %s for %s (%s).', basename(luc_file), toupper(model), scenario), call. = FALSE)
  }

  if (is_trial && uniqueN(luc_dt$ns) > 250L) {
    keep_ns <- head(sort(unique(luc_dt$ns)), 250L)
    luc_dt <- luc_dt[ns %in% keep_ns]
    cli_alert_info('TRIAL mode: sliced to {length(keep_ns)} grid cells across all {uniqueN(luc_dt$year)} timesteps ({nrow(luc_dt)} transition rows).')
  }

  cli_alert_info('Processing {nrow(luc_dt)} land-use transition records through ACT4CAPbiodiversity...')

  # Every land class of the transitions must be in the package's AgMIP crosswalk (agmip_lc_class): a class missing there
  # gets no BII/cSAR coefficient and its area drops out without notice. MAGNET's 2026-12 outputs carry OLD|FOR and
  # *_other classes (about 1.18 million km2 of transitions into them in full_magnet_dec); how to classify them is open.
  lc_cw <- local({ e <- new.env(); utils::data("agmip_lc_class", package = "ACT4CAPbiodiversity", envir = e); e$agmip_lc_class$LC })
  unmapped <- luc_dt[!(from_class %in% lc_cw) | !(to_class %in% lc_cw)]
  if (nrow(unmapped) > 0) {
    um <- unique(c(setdiff(unmapped$from_class, lc_cw), setdiff(unmapped$to_class, lc_cw)))
    km2 <- vapply(um, function(cl) sum(luc_dt[to_class == cl, value]), numeric(1))
    stop(sprintf(
      "Land classes of %s (%s) missing from the ACT4CAPbiodiversity AgMIP crosswalk (agmip_lc_class): %s. Their area would get no BII/cSAR coefficient. Add them to the crosswalk (a classification decision) before running biodiversity.",
      toupper(model), scenario, paste(sprintf("%s (%.0f km2 into)", um, km2), collapse = ", ")), call. = FALSE)
  }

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
  # Filter out the synthetic pre-initial year (first_year - 10) added internally by ACT4CAPbiodiversity::get_abn_lu()
  input_years <- sort(unique(luc_dt$year))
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

  bii_simu_dt  <- bii_simu_dt[year %in% input_years]
  csar_simu_dt <- csar_simu_dt[year %in% input_years]
  if ('times' %in% names(bii_reg_dt))  bii_reg_dt  <- bii_reg_dt[times %in% input_years]
  if ('times' %in% names(csar_reg_dt)) csar_reg_dt <- csar_reg_dt[times %in% input_years]
  if ('times' %in% names(abn_dt))      abn_dt      <- abn_dt[times %in% input_years]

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

  # Regional BII Summary + regional abandonment/restoration totals
  setnames(bii_reg_dt, 'times', 'year', skip_absent = TRUE)
  setnames(bii_reg_dt, 'REGION', 'Ns_reg', skip_absent = TRUE)
  bii_summary <- bii_reg_dt[, .(
    total_area_km2      = round(value, 2),
    bii_overall_index   = round(score, 4),
    bii_prod_weighted   = round(score_prod, 4)
  ), by = .(Ns_reg, year)]

  abn_reg_dt <- cell_bio[, .(
    total_abandoned_km2 = round(sum(total_abandoned_km2, na.rm = TRUE), 2),
    restored_km2        = round(sum(restored_km2, na.rm = TRUE), 2)
  ), by = .(Ns_reg, year)]
  bii_summary <- merge(bii_summary, abn_reg_dt, by = c('Ns_reg', 'year'), all.x = TRUE)
  bii_summary[is.na(total_abandoned_km2), total_abandoned_km2 := 0.0]
  bii_summary[is.na(restored_km2), restored_km2 := 0.0]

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
    cell_bio[, (dcol) := fifelse(seq_len(.N) == 1L & is.na(get(dcol)), 0.0, get(dcol)), by = .(ns, Ns_reg)]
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
  write_cell_tabular_data(cell_bio, cell_parquet)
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
  # One raster cell = one 10 km cell, but cell_bio has one row per (cell, country): a cell on a border has one row
  # per country (the start map is built per ns x Ns_reg). Collapse to the cell before rasterising (this caused the
  # "Duplicate grid cell IDs" stop of job 22770). The per-country rows stay in the cell parquet.
  cell_bio_ns <- collapse_bio_cells_to_ns(cell_bio)
  avail_raster_cols <- intersect(raster_cols, names(cell_bio_ns))

  tifs <- export_indicators_to_geotiff(
    cell_dt = cell_bio_ns,
    indicator_cols = avail_raster_cols,
    out_dir = bio_out_dir,
    prefix = raster_prefix,
    resolution = resolution,
    mapping_file = master_map_file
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
      has_act4cap_pkg   = has_pkg,
      master_mapping    = master_map_file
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
