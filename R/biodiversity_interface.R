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

# Fingerprint of the vendored package: sha256 of every file that can change results (code, data, crosswalk) and the
# vendor record. Stored with the outputs; outputs made with another fingerprint are not reused.
bio_pkg_fingerprint <- function(bio_dir) {
  files <- c(file.path(bio_dir, c('DESCRIPTION', 'NAMESPACE', '.vendor_commit')),
             sort(list.files(file.path(bio_dir, 'R'), '\\.R$', full.names = TRUE)),
             sort(list.files(file.path(bio_dir, 'data'), '\\.rda$', full.names = TRUE)))
  missing <- files[!file.exists(files)]
  if (length(missing)) stop('bio_pkg_fingerprint: missing in the vendored package: ', paste(missing, collapse = ', '), call. = FALSE)
  sha <- vapply(files, cli::hash_file_sha256, character(1))
  root <- normalizePath(bio_dir, winslash = '/')
  rel <- substring(normalizePath(files, winslash = '/'), nchar(root) + 2L)
  list(files = stats::setNames(unname(sha), rel),
       fingerprint = cli::hash_sha256(paste(rel, sha, collapse = '\n')),
       vendor_commit = readLines(file.path(bio_dir, '.vendor_commit'), warn = FALSE))
}

# Loads the vendored package and says how. Where devtools is installed the vendored source is loaded with
# load_all(); in the container (no devtools) the package installed at image build from the same vendored directory
# (Dockerfile: R CMD INSTALL /app/vendor/ACT4CAPbiodiversity) is attached. The route taken is returned and recorded.
ensure_act4cap_biodiversity_pkg <- function(bio_dir = 'vendor/ACT4CAPbiodiversity') {
  if (is.null(bio_dir) || !nzchar(bio_dir) || !dir.exists(bio_dir) || !file.exists(file.path(bio_dir, 'DESCRIPTION')))
    stop(sprintf("ACT4CAPbiodiversity package directory not found or missing DESCRIPTION: '%s'.", as.character(bio_dir)), call. = FALSE)
  if (requireNamespace('devtools', quietly = TRUE)) {
    devtools::load_all(bio_dir, quiet = TRUE)
    return(list(loaded_via = 'devtools::load_all', path = normalizePath(bio_dir, winslash = '/')))
  }
  if (basename(bio_dir) == 'ACT4CAPbiodiversity' && requireNamespace('ACT4CAPbiodiversity', quietly = TRUE)) {
    suppressPackageStartupMessages(library('ACT4CAPbiodiversity', character.only = TRUE))
    return(list(loaded_via = 'installed package (built from the vendored directory)',
                path = normalizePath(find.package('ACT4CAPbiodiversity'), winslash = '/')))
  }
  stop(sprintf("Cannot load ACT4CAPbiodiversity from '%s': neither devtools nor installed package available.", bio_dir), call. = FALSE)
}

# Years the biodiversity outputs cover. ACT4CAPbiodiversity puts the start state (the from-side of the first
# transitions) at <first transition year> - 10. That is the real start map of the run (2020 for the 2026-12 runs),
# not a synthetic year: it must be one of the run's periods, and it is kept (it was dropped before 2026-12-22, so the
# outputs had no start year and the first period's changes were set to 0).
bio_output_years <- function(transition_years, run_periods) {
  first <- min(transition_years)
  before <- run_periods[run_periods < first]
  if (!length(before))
    stop(sprintf('bio_output_years: no period before the first transition year %d in the run (%s).',
                 first, paste(sort(unique(run_periods)), collapse = ', ')), call. = FALSE)
  if (max(before) != first - 10L)
    stop(sprintf('bio_output_years: ACT4CAPbiodiversity places the start state at %d, but the period before %d in the run is %d.',
                 first - 10L, first, max(before)), call. = FALSE)
  sort(unique(c(first - 10L, transition_years)))
}

# Outside-model land (classes ending in "_other"): zones of the start map that the macro model gives no target, kept
# unchanged by the downscaling (e.g. MAGNET 2026-12: GBR, GRC, CYP, MLT). It is exogenous to the model, so no
# downstream model scores it (decision 2026-12-22): its rows are taken out before ACT4CAPbiodiversity and its area is
# reported per region and year. It must never change class; a transition from or into it stops the run.
# What a biodiversity result depends on. The downscaling it reads must carry a stamp (R/cascade_interface.R) made by
# the same code state; its stamp file enters byte for byte, so a recomputed downscaling never meets old results.
# Downscaling units -> 10 km cell ids. With the GAMBLE prior (2026-12-24) gamble-cascade's units are 10 km cells split
# by country and written '<cell>_<ISO3>' (e.g. 100538_AUT); without it they are plain cell ids. Biodiversity works per
# cell and region: the suffix is dropped and the parts of one cell in one region are added up (a merged region such as
# CAPRI's BLX holds BEL and LUX parts of the same cell). Ids in another form, or a country suffix found in more than one
# region, stop. Numeric ids pass unchanged.
bio_cell_ids <- function(dt, file) {
  dt <- as.data.table(dt)
  if (is.numeric(dt$ns)) return(dt)
  ns <- as.character(dt$ns)
  bad <- !grepl('^[0-9]+(_[A-Z]{3})?$', ns)
  if (any(bad)) stop(sprintf("%s: %d cell id(s) are neither '<cell>' nor '<cell>_<ISO3>', e.g. %s.", basename(file), sum(bad),
                             paste(utils::head(unique(ns[bad]), 3), collapse = ', ')), call. = FALSE)
  has_suf <- grepl('_', ns, fixed = TRUE)
  if (any(has_suf)) {
    m <- unique(data.table(suf = sub('^[0-9]+_', '', ns[has_suf]), Ns_reg = dt$Ns_reg[has_suf]))
    multi <- m[, .(regions = paste(sort(Ns_reg), collapse = '/'), n = .N), by = suf][n > 1]
    if (nrow(multi)) stop(sprintf('%s: country suffix(es) found in more than one region: %s.', basename(file),
                                  paste(multi$suf, multi$regions, collapse = '; ')), call. = FALSE)
  }
  dt[, ns := as.integer(sub('_[A-Z]{3}$', '', ns))]
  keys <- setdiff(names(dt), c('value', 'rebalancing_applied', 'downscaling_area_flag'))
  dt[, .(value = sum(value)), by = keys]
}

bio_stage_stamp <- function(model, scenario, downscale_outputs, pkg_fp, max_uncovered_share, trial) {
  lu <- downscale_outputs$lu_file
  sp <- if (!is.null(lu) && nzchar(lu)) file.path(dirname(lu), 'act4cap_downscale_stamp.json') else NA_character_
  if (is.na(sp) || !file.exists(sp))
    stop(sprintf('Downscaled output %s has no act4cap_downscale_stamp.json: the code and macro input that made it are unknown, so biodiversity is not computed from it.',
                 as.character(lu)), call. = FALSE)
  ds <- jsonlite::read_json(sp)
  state <- act4cap_code_state()$state
  if (!identical(ds$orchestrator_code_state, state))
    stop(sprintf('Downscaled output in %s was made by code state %s, this run is %s: rerun the downscaling with this code.',
                 dirname(lu), as.character(ds$orchestrator_code_state %||% 'none'), state), call. = FALSE)
  if (!identical(tolower(ds$model), tolower(model)) || !identical(tolower(ds$scenario), tolower(scenario)))
    stop(sprintf('Downscaled output in %s is for %s/%s, not %s/%s.', dirname(lu), ds$model, ds$scenario, model, scenario), call. = FALSE)
  list(model = tolower(model), scenario = tolower(scenario), orchestrator_code_state = state,
       input_file = ds$input_file, input_sha256 = ds$input_sha256, downscale_stamp_sha256 = cli::hash_file_sha256(sp),
       bio_pkg_fingerprint = pkg_fp$fingerprint, max_uncovered_share = max_uncovered_share, trial = isTRUE(trial))
}

bio_outside_model <- function(luc_dt) {
  is_out <- function(x) grepl('_other$', x)
  dt <- as.data.table(luc_dt)
  moved <- dt[xor(is_out(from_class), is_out(to_class)) | (is_out(from_class) & from_class != to_class)]
  if (nrow(moved))
    stop(sprintf('Outside-model (*_other) land changes class in %d transition row(s), %.6g km2, e.g. %s: it is exogenous and must stay unchanged.',
                 nrow(moved), sum(moved$value),
                 paste(utils::head(unique(sprintf('%s -> %s (%s %d)', moved$from_class, moved$to_class, moved$Ns_reg, moved$year)), 5),
                       collapse = '; ')), call. = FALSE)
  out <- dt[is_out(from_class)]
  # A region is either in the model or outside it (gamble-cascade relabels whole zones). A region holding both
  # *_other land and model land means a zone was relabelled only in part, and its model land would be scored
  # without the macro model ever determining it (MAGNET 2026-12-23: GBR cropland kept as CRP|ARA).
  mixed <- dt[Ns_reg %in% unique(out$Ns_reg) & !is_out(from_class), .(km2 = sum(value)), by = .(Ns_reg, from_class, year)]
  if (nrow(mixed)) {
    mixed <- mixed[, .(km2 = max(km2)), by = .(Ns_reg, from_class)][order(-km2)]
    stop(sprintf('Region(s) %s hold both outside-model (*_other) land and model land: %s. A zone outside the model must be *_other land only; fix the outside-model relabelling in the downscaling.',
                 paste(unique(mixed$Ns_reg), collapse = ', '),
                 paste(utils::head(sprintf('%s %s (%.0f km2)', mixed$Ns_reg, mixed$from_class, mixed$km2), 8), collapse = '; ')),
         call. = FALSE)
  }
  first <- min(dt$year)
  per_year <- if (nrow(out)) out[, .(outside_model_km2 = sum(value)), by = .(Ns_reg, year)] else
    data.table(Ns_reg = character(), year = integer(), outside_model_km2 = numeric())
  # the start state (first transition year - 10) holds what the first transitions start from
  per_year <- rbind(per_year[year == first][, year := first - 10L], per_year)
  list(model = dt[!is_out(from_class)], outside = per_year, classes = sort(unique(out$from_class)))
}

# Share of the area that got no BII or no cSAR value, over all regions, per period (from get_biodiversity()$coverage)
bio_uncovered_shares <- function(coverage) {
  cv <- as.data.table(coverage)
  cv[, .(area_km2 = sum(area_km2),
         bii_uncovered_share  = sum(area_km2 - bii_area_km2) / sum(area_km2),
         csar_uncovered_share = sum(outside_ecoregions_km2 + eco_no_cf_km2) / sum(area_km2)), by = times]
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
                                                 max_uncovered_share = 0.02,
                                                 ...) {
  if (!is.numeric(max_uncovered_share) || length(max_uncovered_share) != 1L || is.na(max_uncovered_share) ||
      max_uncovered_share < 0 || max_uncovered_share > 1)
    stop(sprintf('max_uncovered_share must be one number in [0, 1], got %s.', format(max_uncovered_share)), call. = FALSE)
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
  coverage_csv        <- file.path(bio_out_dir, sprintf('biodiversity_link_coverage_%s.csv', fn$tag))
  manifest_json       <- file.path(bio_out_dir, sprintf('biodiversity_link_manifest_%s.json', fn$tag))

  # Fingerprint of the vendored package (code, data, crosswalk), recorded with the outputs
  pkg_fp <- bio_pkg_fingerprint(bio_dir)
  bio_stamp <- bio_stage_stamp(model, scenario, downscale_outputs, pkg_fp, max_uncovered_share, is_trial)

  # Check if outputs already exist (unless force = TRUE or downscaling was freshly recomputed)
  upstream_fresh <- identical(downscale_outputs$cached, FALSE)
  # A stage is complete only when its composite RDS exists: it is written last, after the summaries, the cell parquet
  # and every raster, and lists the rasters. A run that failed part-way (job 22770: CSVs and parquet written, rasters
  # failed) leaves no RDS and is recomputed instead of being reused as complete. Outputs are reused only with a stamp
  # identical to this run's (code state, macro input, the downscaling read, package fingerprint, settings).
  stage_complete <- function() {
    if (!all(file.exists(c(bii_csv, csar_csv, target_cell_parquet, coverage_csv, composite_rds)))) return(FALSE)
    rds <- tryCatch(readRDS(composite_rds), error = function(e) NULL)
    if (is.null(rds) || !stamps_identical(rds$metadata$stamp, bio_stamp)) {
      cli_alert_info('Existing biodiversity outputs were made from other code, inputs or settings; recomputing in a fresh folder.')
      return(FALSE)
    }
    rs <- rds$rasters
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
      coverage_csv   = coverage_csv,
      rasters        = readRDS(composite_rds)$rasters,
      bio_dir        = bio_out_dir,
      tag            = fn$tag,
      cached         = TRUE
    ))
  }

  prepare_fresh_stage_dir(bio_out_dir, 'Biodiversity')

  # 1. Load ACT4CAPbiodiversity package (stops if it cannot be loaded)
  pkg_load <- ensure_act4cap_biodiversity_pkg(bio_dir)
  has_pkg <- TRUE
  cli_alert_info('ACT4CAPbiodiversity: {pkg_load$loaded_via} ({pkg_load$path}); fingerprint {substr(pkg_fp$fingerprint, 1, 12)}; {pkg_fp$vendor_commit[grepl("^upstream_commit", pkg_fp$vendor_commit)]}')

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
  }  # The transitions must come from the stamped folder of the downscaled land use (bio_stage_stamp)
  if (!identical(normalizePath(dirname(luc_file), winslash = '/'), normalizePath(dirname(downscale_outputs$lu_file), winslash = '/')))
    stop(sprintf('Transitions file %s is not in the folder of the stamped land-use output (%s).', luc_file, dirname(downscale_outputs$lu_file)), call. = FALSE)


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
  luc_dt <- bio_cell_ids(luc_dt, luc_file)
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
  # Periods of the run: every year of the transition table (also years with only zero rows) and of the land-use file
  run_periods <- unique(luc_dt$year)
  if (!is.null(downscale_outputs$lu_file) && file.exists(downscale_outputs$lu_file) &&
      grepl('\\.parquet$', downscale_outputs$lu_file, ignore.case = TRUE)) {
    run_periods <- unique(c(run_periods, as.integer(arrow::read_parquet(downscale_outputs$lu_file, col_select = 'year')$year)))
  }
  luc_dt <- luc_dt[value > 0]
  if (nrow(luc_dt) == 0) {
    stop(sprintf('No positive land-use transition records in %s for %s (%s).', basename(luc_file), toupper(model), scenario), call. = FALSE)
  }
  # Outside-model land (*_other) is exogenous: taken out here, reported in the coverage table and the manifest
  outside <- bio_outside_model(luc_dt)
  luc_dt <- outside$model
  if (nrow(luc_dt) == 0)
    stop(sprintf('All land of %s (%s) is outside-model (*_other); nothing for biodiversity.', toupper(model), scenario), call. = FALSE)
  if (length(outside$classes))
    cli_alert_info(sprintf('Outside-model land left out of biodiversity (exogenous, no class change): %s; %.0f km2 in %s.',
                           paste(outside$classes, collapse = ', '), sum(outside$outside[year == min(year), outside_model_km2]),
                           paste(sort(unique(outside$outside$Ns_reg)), collapse = ', ')))

  if (is_trial && uniqueN(luc_dt$ns) > 250L) {
    keep_ns <- head(sort(unique(luc_dt$ns)), 250L)
    luc_dt <- luc_dt[ns %in% keep_ns]
    cli_alert_info('TRIAL mode: sliced to {length(keep_ns)} grid cells across all {uniqueN(luc_dt$year)} timesteps ({nrow(luc_dt)} transition rows).')
  }

  cli_alert_info('Processing {nrow(luc_dt)} land-use transition records through ACT4CAPbiodiversity...')

  # Every land class of the transitions must be in the package's AgMIP crosswalk (agmip_lc_class): a class missing there
  # gets no BII/cSAR coefficient and its area drops out without notice. (*_other land is already taken out above.)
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
  # Contract: per region and year, get_abdlnd() keeps the land area of the transitions (its start state is the
  # from-side of the first transitions), and the start state equals the run's land-use map of that year.
  abn_tot <- as.data.table(abn_lu_dt)[, .(abn_km2 = sum(value)), by = .(Ns_reg = REGION, year = as.integer(times))]
  luc_tot <- luc_dt[, .(luc_km2 = sum(value)), by = .(Ns_reg, year)]
  start_year <- min(luc_dt$year) - 10L
  luc_tot <- rbind(luc_tot, luc_dt[year == min(year), .(Ns_reg, year = start_year, luc_km2 = value)][, .(luc_km2 = sum(luc_km2)), by = .(Ns_reg, year)])
  if (!is.null(downscale_outputs$lu_file) && grepl('\\.parquet$', downscale_outputs$lu_file, ignore.case = TRUE)) {
    lu_start <- bio_cell_ids(as.data.table(arrow::read_parquet(downscale_outputs$lu_file, col_select = c('Ns_reg', 'year', 'ns', 'lu', 'value'))),
                             downscale_outputs$lu_file)[
      year == start_year & ns %in% unique(luc_dt$ns) & !grepl('_other$', lu), .(lu_km2 = sum(value)), by = Ns_reg]
    luc_tot <- merge(luc_tot, lu_start[, .(Ns_reg, year = start_year, lu_km2)], by = c('Ns_reg', 'year'), all.x = TRUE)
  }
  area_chk <- merge(luc_tot, abn_tot, by = c('Ns_reg', 'year'), all = TRUE)
  area_chk[, rel_gap := abs(abn_km2 - luc_km2) / pmax(luc_km2, 1e-9)]
  if ('lu_km2' %in% names(area_chk)) area_chk[year == start_year, rel_gap := pmax(rel_gap, abs(lu_km2 - luc_km2) / pmax(luc_km2, 1e-9))]
  bad_area <- area_chk[is.na(rel_gap) | rel_gap > 1e-6]
  if (nrow(bad_area))
    stop(sprintf('Land area not conserved through the abandonment step for %s (%s): %s', toupper(model), scenario,
                 paste(utils::head(sprintf('%s %d (transitions %.6g, abandonment step %.6g km2)', bad_area$Ns_reg, bad_area$year,
                                           bad_area$luc_km2, bad_area$abn_km2), 10), collapse = '; ')), call. = FALSE)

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
  # Output years: the start state (first transition year - 10, a period of the run) and every transition year
  input_years <- bio_output_years(sort(unique(luc_dt$year)), run_periods)
  missing_years <- setdiff(input_years, unique(bio_calc_res$bii_simu$times))
  if (length(missing_years))
    stop(sprintf('ACT4CAPbiodiversity returned no BII for year(s) %s of %s (%s).', paste(missing_years, collapse = ', '),
                 toupper(model), scenario), call. = FALSE)

  # Coverage: area per region and period that got no BII (no forest share) or no cSAR factor (outside the ecoregion
  # map, ecoregions without factors). Written with the outputs; above max_uncovered_share (over all regions, any
  # period) the run stops.
  coverage_dt <- as.data.table(bio_calc_res$coverage)
  if (!nrow(coverage_dt)) stop('ACT4CAPbiodiversity returned no coverage table.', call. = FALSE)
  setnames(coverage_dt, c('REGION', 'times'), c('Ns_reg', 'year'))
  coverage_dt <- coverage_dt[year %in% input_years]
  unc <- bio_uncovered_shares(setnames(copy(coverage_dt), c('Ns_reg', 'year'), c('REGION', 'times')))
  # outside-model land: reported beside the coverage, not part of the biodiversity area or the uncovered shares
  coverage_dt <- merge(coverage_dt, outside$outside[year %in% input_years], by = c('Ns_reg', 'year'), all = TRUE)
  coverage_dt[is.na(outside_model_km2), outside_model_km2 := 0]
  coverage_dt[, `:=`(model = toupper(model), scenario = scenario)]
  setcolorder(coverage_dt, c('model', 'scenario', 'Ns_reg', 'year'))
  safe_fwrite(coverage_dt, coverage_csv)
  cli_alert_info(sprintf('Area without BII: %.3f%%, without cSAR: %.3f%% (largest share over the periods; per region in %s)',
                         100 * max(unc$bii_uncovered_share), 100 * max(unc$csar_uncovered_share), basename(coverage_csv)))
  if (max(unc$bii_uncovered_share, unc$csar_uncovered_share) > max_uncovered_share)
    stop(sprintf('Biodiversity coverage: %.3f%% of the area has no BII and %.3f%% no cSAR value, above max_uncovered_share = %.3f%% (BIO_MAX_UNCOVERED_SHARE). See %s.',
                 100 * max(unc$bii_uncovered_share), 100 * max(unc$csar_uncovered_share), 100 * max_uncovered_share,
                 coverage_csv), call. = FALSE)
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

  # 9. Manifest (JSON, readable without R) and composite RDS, written last
  manifest <- list(
    model = toupper(model), scenario = scenario, tag = fn$tag, trial = is_trial, created = format(Sys.time(), '%Y-%m-%d %H:%M:%S %Z'),
    stamp = bio_stamp,
    orchestrator_code = act4cap_code_state()[c('state', 'commit', 'dirty', 'source')],
    bio_pkg = c(pkg_load, pkg_fp),
    inputs = list(luc_file = normalizePath(luc_file, winslash = '/'), luc_sha256 = cli::hash_file_sha256(luc_file),
                  lu_file = if (!is.null(downscale_outputs$lu_file)) normalizePath(downscale_outputs$lu_file, winslash = '/') else NA,
                  master_mapping = normalizePath(master_map_file, winslash = '/'),
                  master_mapping_sha256 = cli::hash_file_sha256(master_map_file)),
    years = input_years,
    max_uncovered_share = max_uncovered_share,
    uncovered_shares = unc,
    outside_model = list(classes = outside$classes, note = 'exogenous *_other land, left out of biodiversity (no class assigned)',
                         km2_by_year = outside$outside[, .(outside_model_km2 = sum(outside_model_km2)), by = year],
                         regions = sort(unique(outside$outside$Ns_reg))),
    outputs = list(bii_csv = basename(bii_csv), csar_csv = basename(csar_csv), cell_parquet = basename(cell_parquet),
                   coverage_csv = basename(coverage_csv), rasters = basename(unlist(tifs))))
  jsonlite::write_json(manifest, manifest_json, auto_unbox = TRUE, pretty = TRUE, digits = NA)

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
      bio_pkg           = c(pkg_load, pkg_fp),
      stamp             = bio_stamp,
      master_mapping    = master_map_file,
      years             = input_years,
      coverage_csv      = coverage_csv,
      manifest_json     = manifest_json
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
    coverage_csv  = coverage_csv,
    manifest_json = manifest_json,
    rasters       = tifs,
    bio_dir       = bio_out_dir,
    tag           = fn$tag,
    cached        = FALSE
  ))
}
