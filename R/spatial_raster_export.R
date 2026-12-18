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

# The 1 km master mapping a downscaling run used, read from that run's <prefix>_sources_metadata.csv ("Master Mapping
# Grid"), so post-processing uses the same vintage as the downscaling. The newest-by-name search this replaces picked the
# 2026-08-12 file on WKUBE while gamble-cascade pins 2026-11-27c (data-integrity P5: never mix versions).
# The recorded path is used if it exists; otherwise the same file name must be in <gamble_dir>/data/aux_files.
resolve_run_grid_mapping <- function(lu_file, gamble_dir = NULL) {
  if (is.null(lu_file) || !nzchar(lu_file) || !file.exists(lu_file))
    stop("resolve_run_grid_mapping: the downscaled land-use file is needed to find the run's mapping: '", lu_file, "'", call. = FALSE)
  prefix <- sub("_lu_.*$", "", basename(lu_file))
  src_f <- file.path(dirname(lu_file), paste0(prefix, "_sources_metadata.csv"))
  if (!file.exists(src_f))
    stop("resolve_run_grid_mapping: ", basename(src_f), " not found next to ", basename(lu_file),
         "; cannot tell which master mapping the downscaling used.", call. = FALSE)
  src <- data.table::fread(src_f, header = FALSE, fill = TRUE)
  hit <- unique(src[V2 == "Master Mapping Grid", V3])
  if (length(hit) != 1L)
    stop(sprintf("resolve_run_grid_mapping: expected one 'Master Mapping Grid' entry in %s, found %d.", basename(src_f), length(hit)), call. = FALSE)
  if (file.exists(hit)) return(hit)
  alt <- if (!is.null(gamble_dir) && nzchar(gamble_dir)) file.path(gamble_dir, "data", "aux_files", basename(hit)) else NA_character_
  if (!is.na(alt) && file.exists(alt)) return(alt)
  stop(sprintf("resolve_run_grid_mapping: the run used %s, which is not available here (looked at %s and %s). No other vintage is substituted.",
               basename(hit), hit, alt), call. = FALSE)
}

load_master_grid_lookup <- function(resolution = '10km', mapping_file) {
  res_label <- normalize_grid_resolution(resolution)
  id_col <- paste0('EEA_', res_label, 'ID')
  x_col  <- paste0('x_', res_label, 'ID')
  y_col  <- paste0('y_', res_label, 'ID')
  if (missing(mapping_file) || is.null(mapping_file) || !file.exists(mapping_file))
    stop('load_master_grid_lookup: mapping_file is required (resolve_run_grid_mapping()).', call. = FALSE)

  # Cache per mapping file and resolution (a cache keyed by resolution alone could serve another vintage)
  tmp_cache <- file.path(tempdir(), sprintf('master_grid_%s_%s_lookup.rds', res_label, tools::file_path_sans_ext(basename(mapping_file))))
  if (file.exists(tmp_cache)) {
    return(readRDS(tmp_cache))
  }
  cli::cli_alert_info('Building {res_label} grid lookup from {basename(mapping_file)}...')

  if (!requireNamespace('arrow', quietly = TRUE)) {
    stop('Package arrow is required to read master grid mapping parquet.', call. = FALSE)
  }

  mg <- as.data.table(arrow::read_parquet(
    mapping_file,
    col_select = tidyselect::all_of(c(id_col, x_col, y_col)),
    memory_map = FALSE
  ))
  setnames(mg, c(id_col, x_col, y_col), c('grid_id', 'x_coord', 'y_coord'))
  mg_u <- unique(mg[!is.na(grid_id)], by = 'grid_id')
  setorder(mg_u, x_coord, y_coord)

  # Keep backward-compatible column aliases alongside generic grid_id / x_coord / y_coord
  mg_u[, (id_col) := grid_id]
  mg_u[, (x_col)  := x_coord]
  mg_u[, (y_col)  := y_coord]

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
                                         mapping_file,
                                         resolution = '10km') {
  if (!requireNamespace('terra', quietly = TRUE)) {
    stop('Package terra is required for GeoTIFF export.', call. = FALSE)
  }

  if (is.null(cell_dt) || nrow(cell_dt) == 0) {
    stop('Cannot export GeoTIFFs from an empty cell table.', call. = FALSE)
  }

  res_label <- normalize_grid_resolution(resolution)
  id_col <- paste0('EEA_', res_label, 'ID')

  lookup <- load_master_grid_lookup(resolution = res_label, mapping_file = mapping_file)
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

    # Cells the grid lookup does not know would vanish from the raster without notice: stop instead
    unknown <- setdiff(dt_yr$ns, lookup$grid_id)
    if (length(unknown) > 0) {
      stop(sprintf(
        "%d cell ID(s) for year %s are not in the %s grid lookup (e.g. %s); they would be dropped from the rasters.",
        length(unknown), yr, res_label, paste(head(unknown, 5), collapse = ", ")
      ), call. = FALSE)
    }

    # Merge with master grid for the requested resolution
    m <- merge(lookup[, .(grid_id, x_coord, y_coord)], dt_yr, by.x = 'grid_id', by.y = 'ns', all.x = TRUE)
    setorder(m, x_coord, y_coord)

    missing_inds <- setdiff(indicator_cols, names(m))
    if (length(missing_inds) > 0) {
      stop(sprintf(
        "Requested GeoTIFF indicator column(s) missing from cell_dt for year %s: %s",
        yr, paste(missing_inds, collapse = ", ")
      ), call. = FALSE)
    }

    for (ind in indicator_cols) {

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
