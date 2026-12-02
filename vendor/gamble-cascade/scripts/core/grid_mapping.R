# grid_mapping.R -- resolve the 1 km master mapping of the current pipeline.
# Kept apart from aux_codes.R so core_orchestrator.R can resolve the mapping before aux_codes.R (which
# loads the downscaling engine) is sourced. One implementation for every pipeline and standalone script.
#
# Project convention (user decision 2026-12-01): the NEWEST mapping vintage by name is used, unless the
# pipeline's config.R names one (grid_mapping_file). File names are never hard-coded in scripts.
# Vintages are one_kmID_master_mapping_<YYYY-MM-DD>[letter].parquet; the name order is the vintage order
# (2026-11-27 < 2026-11-27b < 2026-11-27c). Sidecars (_manifest.json, _recodes.csv, ...) and .rds copies
# never match. The choice is logged, registered as a source, and carried in cache names that depend on it.

GRID_MAPPING_PATTERN <- "^one_kmID_master_mapping_[0-9]{4}-[0-9]{2}-[0-9]{2}[a-z]?\\.parquet$"

# Newest vintage by name in `dir` (NA when there is none).
latest_grid_mapping_file <- function(dir = "data/aux_files") {
  cands <- list.files(dir, pattern = GRID_MAPPING_PATTERN, full.names = TRUE)
  if (!length(cands)) return(NA_character_)
  sort(cands, decreasing = TRUE, method = "radix")[1]   # radix: C-locale order, independent of the machine
}

# `spec` defaults to current_model_cfg$grid_mapping_file. Set (non-empty): that file, a path or a name in
# `aux_dir`; a missing file stops, no other vintage is substituted. Unset or "": the newest vintage by
# name in `aux_dir`; none found stops.
resolve_grid_mapping_file <- function(spec = NULL, aux_dir = "data/aux_files") {
  if (is.null(spec) && exists("current_model_cfg") && is.list(current_model_cfg))
    spec <- current_model_cfg$grid_mapping_file
  if (!is.null(spec) && nzchar(spec)) {
    f <- if (file.exists(spec)) spec else file.path(aux_dir, spec)
    if (!file.exists(f) || dir.exists(f))
      stop(sprintf("resolve_grid_mapping_file: grid mapping '%s' named in config.R not found (also looked in %s). No other vintage is substituted.",
                   spec, aux_dir), call. = FALSE)
    how <- "named in config"
  } else {
    f <- latest_grid_mapping_file(aux_dir)
    if (is.na(f))
      stop(sprintf("resolve_grid_mapping_file: no master mapping matching %s in %s.", GRID_MAPPING_PATTERN, aux_dir),
           call. = FALSE)
    how <- "newest by name"
  }
  message(sprintf(">>> Grid mapping (%s): %s (%.1f MB, modified %s)", how, f, file.size(f) / 2^20,
                  format(file.mtime(f), "%Y-%m-%d %H:%M")))
  if (exists("register_source_file", mode = "function")) register_source_file("Mapping", "Master Mapping Grid", f)
  f
}
