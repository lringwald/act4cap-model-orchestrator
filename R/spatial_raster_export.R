# =============================================================================
# R/spatial_raster_export.R — Spatially Explicit GeoTIFF Raster Exporter
# =============================================================================
# Converts cell-level post-processing indicators (Biodiversity Link BII/cSAR/MSA,
# SWAT+ water quality) into standard European EPSG:3035 GeoTIFF rasters at any
# supported EEA grid resolution (1km, 2km, 3km, 4km, 5km, 10km, 20km, 30km,
# 40km, 50km, 100km, 200km) anchored on one_kmID_master_mapping_*.parquet.
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(cli)
  if (requireNamespace('terra', quietly = TRUE)) library(terra)
})

if (!exists('is_accessible_dir')) {
  if (file.exists('R/version_labels.R')) source('R/version_labels.R')
}

normalize_grid_resolution <- function(resolution = '10km') {
  supported <- c(1L, 2L, 3L, 4L, 5L, 10L, 20L, 30L, 40L, 50L, 100L, 200L)
  if (is.null(resolution) || length(resolution) != 1L || !nzchar(trimws(as.character(resolution)))) {
    stop("Grid resolution cannot be empty.", call. = FALSE)
  }
  raw_res <- trimws(tolower(as.character(resolution)))
  if (!grepl("^[0-9]+(km)?$", raw_res)) {
    stop(sprintf(
      "Invalid grid resolution '%s'. Supported EEA resolutions: %s",
      as.character(resolution), paste0(supported, "km", collapse = ", ")
    ), call. = FALSE)
  }
  res_num <- suppressWarnings(as.integer(sub("km$", "", raw_res)))
  if (is.na(res_num) || !(res_num %in% supported)) {
    stop(sprintf(
      "Unsupported grid resolution '%s'. Supported EEA resolutions: %s",
      as.character(resolution), paste0(supported, "km", collapse = ", ")
    ), call. = FALSE)
  }
  paste0(res_num, 'km')
}

# Search for master mapping parquet across container, cluster FUSE mount, and local paths
find_master_grid_parquet <- function(gamble_dir = NULL) {
  # 1. Direct check if gamble_dir is provided
  if (!is.null(gamble_dir) && nzchar(gamble_dir)) {
    aux_d <- file.path(gamble_dir, 'data', 'aux_files')
    if (is_accessible_dir(aux_d)) {
      found <- list.files(aux_d, pattern = 'one_kmID_master_mapping_.*\\.parquet$', full.names = TRUE)
      if (length(found) > 0) return(sort(found, decreasing = TRUE)[1])
    }
  }

  cands <- c(
    if (nzchar(Sys.getenv('CASCADING_GAMBLE_DIR', ''))) file.path(Sys.getenv('CASCADING_GAMBLE_DIR'), 'data', 'aux_files'),
    '/tmp/gamble-cascade-live/data/aux_files',
    '/mnt/wdrv/ACT4CAP-model-pipeline/01_interimmodel/gamble-cascade/data/aux_files',
    'g:/My Drive/R/cascadinggamble-core/data/aux_files',
    '../cascadinggamble-core/data/aux_files',
    'data/aux_files',
    'inputs/aux_files',
    'T:/ACT4CAP-model-pipeline/01_interimmodel/gamble-cascade/data/aux_files',
    'W:/ACT4CAP-model-pipeline/01_interimmodel/gamble-cascade/data/aux_files'
  )
  for (cd in cands) {
    if (!is.null(cd) && nzchar(cd) && is_accessible_dir(cd)) {
      found <- list.files(cd, pattern = 'one_kmID_master_mapping_.*\\.parquet$', full.names = TRUE)
      if (length(found) > 0) return(sort(found, decreasing = TRUE)[1])
    }
  }
  return(NULL)
}

load_master_grid_lookup <- function(resolution = '10km', gamble_dir = NULL) {
  res_label <- normalize_grid_resolution(resolution)
  id_col <- paste0('EEA_', res_label, 'ID')
  x_col  <- paste0('x_', res_label, 'ID')
  y_col  <- paste0('y_', res_label, 'ID')

  tmp_cache <- file.path(tempdir(), sprintf('master_grid_%s_lookup.rds', res_label))
  if (file.exists(tmp_cache)) {
    return(readRDS(tmp_cache))
  }

  latest_pq <- find_master_grid_parquet(gamble_dir)
  if (is.null(latest_pq)) {
    stop('Master grid mapping parquet (one_kmID_master_mapping_*.parquet) not found. Spatial GeoTIFF export cannot proceed.', call. = FALSE)
  }
  cli::cli_alert_info('Building {res_label} grid lookup from {basename(latest_pq)}...')

  if (!requireNamespace('arrow', quietly = TRUE)) {
    stop('Package arrow is required to read master grid mapping parquet.', call. = FALSE)
  }

  mg <- as.data.table(arrow::read_parquet(
    latest_pq,
    col_select = c(id_col, x_col, y_col),
    memory_map = FALSE
  ))
  setnames(mg, c(id_col, x_col, y_col), c('grid_id', 'x_coord', 'y_coord'))
  mg_u <- unique(mg[!is.na(grid_id)], by = 'grid_id')
  setorder(mg_u, x_coord, y_coord)

  # Keep backward-compatible column aliases alongside generic grid_id / x_coord / y_coord
  mg_u[, (id_col) := grid_id]
  mg_u[, (x_col)  := x_coord]
  mg_u[, (y_col)  := y_coord]

  # Cache in /tmp for subsequent calls within the same run
  tryCatch(saveRDS(mg_u, tmp_cache), error = function(e) NULL)
  return(mg_u)
}

safe_writeRaster <- function(r, path, ...) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp_path <- file.path(dirname(path), sprintf(".tmp_%s_%s", Sys.getpid(), basename(path)))
  ok <- tryCatch({
    terra::writeRaster(r, tmp_path, overwrite = TRUE, ...)
    atomic_replace_file(tmp_path, path)
  }, error = function(e) {
    tryCatch(unlink(tmp_path, force = TRUE), error = function(e2) NULL)
    stop(sprintf("Failed to write GeoTIFF raster to %s: %s", path, conditionMessage(e)), call. = FALSE)
  })
  if (!isTRUE(ok)) {
    stop(sprintf("Failed to write GeoTIFF raster to %s", path), call. = FALSE)
  }
  invisible(TRUE)
}

export_indicators_to_geotiff <- function(cell_dt,
                                         indicator_cols,
                                         out_dir,
                                         prefix,
                                         years = NULL,
                                         gamble_dir = NULL,
                                         resolution = '10km') {
  if (!requireNamespace('terra', quietly = TRUE)) {
    stop('Package terra is required for GeoTIFF export.', call. = FALSE)
  }

  if (is.null(cell_dt) || nrow(cell_dt) == 0) {
    stop('Cannot export GeoTIFFs from an empty cell table.', call. = FALSE)
  }

  res_label <- normalize_grid_resolution(resolution)
  id_col <- paste0('EEA_', res_label, 'ID')

  lookup <- load_master_grid_lookup(resolution = res_label, gamble_dir = gamble_dir)
  if (is.null(lookup)) {
    stop('Master grid lookup parquet could not be resolved; GeoTIFF export aborted.', call. = FALSE)
  }

  raster_dir <- file.path(out_dir, 'rasters')
  if (!dir.exists(raster_dir)) dir.create(raster_dir, recursive = TRUE)

  # Ensure spatial identifier column is normalized to 'ns'
  dt <- copy(cell_dt)
  if (!('ns' %in% names(dt))) {
    cand_id_cols <- unique(c(id_col, grep('^EEA_[0-9]+kmID$', names(dt), value = TRUE)))
    if (length(cand_id_cols) > 0 && cand_id_cols[1] %in% names(dt)) {
      setnames(dt, cand_id_cols[1], 'ns')
    }
  }
  if (!('ns' %in% names(dt))) {
    stop(sprintf("Cell table lacks spatial identifier ('ns' / '%s').", id_col), call. = FALSE)
  }

  target_years <- if (is.null(years)) sort(unique(dt$year)) else intersect(years, unique(dt$year))
  if (length(target_years) == 0) {
    stop('No matching simulation years found in cell table for GeoTIFF export.', call. = FALSE)
  }

  created_tifs <- character(0)

  for (yr in target_years) {
    dt_yr <- dt[year == yr]
    if (nrow(dt_yr) == 0) next

    # Enforce unique spatial cell keys before rasterization
    if (anyDuplicated(dt_yr$ns) > 0) {
      stop(sprintf(
        "Duplicate grid cell IDs (ns) found for year %s (%d duplicates); keys (ns, year) must be unique before rasterization.",
        yr, sum(duplicated(dt_yr$ns))
      ), call. = FALSE)
    }

    # Merge with master grid for the requested resolution
    m <- merge(lookup[, .(grid_id, x_coord, y_coord)], dt_yr, by.x = 'grid_id', by.y = 'ns', all.x = TRUE)
    setorder(m, x_coord, y_coord)

    for (ind in indicator_cols) {
      if (!(ind %in% names(m))) next

      has_res <- grepl('[0-9]+km', prefix, ignore.case = TRUE)
      tif_name <- if (has_res) {
        sprintf('%s_%s_%s.tif', prefix, ind, yr)
      } else {
        sprintf('%s_%s_%s_%s.tif', prefix, ind, yr, res_label)
      }
      tif_path <- file.path(raster_dir, tif_name)

      xyz_df <- as.data.frame(m[, .(x = x_coord, y = y_coord, z = get(ind))])
      r <- terra::rast(xyz_df, type = 'xyz', crs = 'EPSG:3035')
      names(r) <- sprintf('%s_%s', ind, yr)

      safe_writeRaster(r, tif_path, gdal = c('COMPRESS=DEFLATE'))
      created_tifs <- c(created_tifs, tif_path)
    }
  }

  if (length(created_tifs) > 0) {
    cli::cli_alert_success('Exported {length(created_tifs)} spatially explicit {res_label} GeoTIFF rasters (EPSG:3035) to {basename(raster_dir)}/')
  }

  return(created_tifs)
}
