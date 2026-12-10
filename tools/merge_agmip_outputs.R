#!/usr/bin/env Rscript
# =============================================================================
# tools/merge_agmip_outputs.R — Merge GLOBIOM, CAPRI, and MAGNET AgMIP CSVs
# =============================================================================
# Creates a single harmonized AgMIP CSV from:
#   - 20260319_MAGNET_AgMIP_accelerator.csv
#   - CAPRI_act4cap27_results_20261210.csv
#   - Latest/declared GLOBIOM generic output CSV (e.g. 20261130_GLOBIOM_generic_output_383.csv)
#
# Normalizes model-specific scenario labels into the 6 canonical Act4Cap slugs:
#   base, biodiversity, techadoption, techadoption_biodiversity,
#   ghg_pricing, ghg_pricing_biodiversity
#
# Usage:
#   Rscript tools/merge_agmip_outputs.R \
#     [--input-dir <macro_models_dir>] \
#     [--magnet <path>] [--capri <path>] [--globiom <path>] \
#     [--out <merged_csv_path>]
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

if (file.exists("R/version_labels.R")) {
  source("R/version_labels.R")
}

# Canonical scenario mapping per model (keys are lowercase raw scenario strings)
AGMIP_SCENARIO_MAP <- list(
  capri = c(
    "bd0_p0"    = "base",
    "bd1_p0"    = "biodiversity",
    "bd0_ts100" = "techadoption",
    "bd1_ts100" = "techadoption_biodiversity",
    "bd0_cp100" = "ghg_pricing",
    "bd1_cp100" = "ghg_pricing_biodiversity"
  ),
  # Raw labels as written in 20261130_GLOBIOM_generic_output_383.csv (lowercased).
  # The file also holds 24 carbon-price sensitivity runs (GHGPRICE_/GHGADDON_ at
  # 10..200); only the *_100 runs belong to the Act4Cap scenario set.
  globiom = c(
    "ssp2-baseline-baseline"     = "base",
    "ssp2-baseline-biod"         = "biodiversity",
    "ssp2-ghgaddon_100-baseline" = "techadoption",
    "ssp2-ghgaddon_100-biod"     = "techadoption_biodiversity",
    "ssp2-ghgprice_100-baseline" = "ghg_pricing",
    "ssp2-ghgprice_100-biod"     = "ghg_pricing_biodiversity"
  ),
  magnet = c(
    "gdpendoaglink_act4capa"     = "base",
    "gdpendoaglink_act4capb"     = "biodiversity",
    "gdpendoaglink_act4capc_bis" = "techadoption",
    "gdpendoaglink_act4capd_bis" = "techadoption_biodiversity",
    "gdpendoaglink_act4cape_bis" = "ghg_pricing",
    "gdpendoaglink_act4capf_bis" = "ghg_pricing_biodiversity"
  )
)

DEFAULT_MODEL_FILES <- list(
  magnet = "20260319_MAGNET_AgMIP_accelerator.csv",
  capri  = "CAPRI_act4cap27_results_20261210.csv"
)

resolve_input_root <- function(explicit_dir = NULL) {
  if (!is.null(explicit_dir) && nzchar(explicit_dir)) {
    ok <- if (exists("is_accessible_dir")) is_accessible_dir(explicit_dir) else dir.exists(explicit_dir)
    if (!ok) {
      stop(sprintf("Explicit --input-dir not accessible: '%s'.", explicit_dir), call. = FALSE)
    }
    return(explicit_dir)
  }
  cands <- c(
    "/mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/macro_models",
    "T:/ACT4CAP-model-pipeline/00_inputs/macro_models",
    "W:/ACT4CAP-model-pipeline/00_inputs/macro_models",
    "00_inputs/macro_models"
  )
  for (cdir in unique(cands)) {
    if (exists("is_accessible_dir")) {
      if (is_accessible_dir(cdir)) return(cdir)
    } else if (dir.exists(cdir)) {
      return(cdir)
    }
  }
  stop(sprintf(
    "Macro models input root not found. Checked: %s",
    paste(cands, collapse = ", ")
  ), call. = FALSE)
}

find_model_csv <- function(input_root, model_name, explicit_path = NULL) {
  if (!is.null(explicit_path) && nzchar(explicit_path)) {
    if (!file.exists(explicit_path)) {
      stop(sprintf("Explicit %s CSV not found: %s", toupper(model_name), explicit_path), call. = FALSE)
    }
    return(explicit_path)
  }

  target_fname <- DEFAULT_MODEL_FILES[[model_name]]
  if (!is.null(target_fname)) {
    hits <- Sys.glob(c(
      file.path(input_root, target_fname),
      file.path(input_root, model_name, target_fname),
      file.path(input_root, "*", target_fname),
      file.path(input_root, "*", "*", target_fname)
    ))
    hits <- unique(normalizePath(hits[file.exists(hits)], winslash = "/", mustWork = FALSE))
    # Windows paths are case-insensitive: the "magnet" and "*" globs both find
    # MAGNET/<file>, spelled differently. Count each file once.
    if (.Platform$OS.type == "windows") hits <- hits[!duplicated(tolower(hits))]
    if (length(hits) == 0) {
      stop(sprintf("Required %s CSV '%s' not found under %s.", toupper(model_name), target_fname, input_root), call. = FALSE)
    }
    if (length(hits) > 1) {
      stop(sprintf(
        "Ambiguous %s CSV matches for '%s' under %s: %s. Pass --%s explicitly.",
        toupper(model_name), target_fname, input_root, paste(hits, collapse = "; "), model_name
      ), call. = FALSE)
    }
    return(hits[1])
  }

  # GLOBIOM: pick latest *GLOBIOM*.csv under <input_root>/globiom or <input_root>
  search_dirs <- unique(c(file.path(input_root, model_name), input_root))
  search_dirs <- search_dirs[dir.exists(search_dirs)]
  cands <- unlist(lapply(search_dirs, function(d) {
    list.files(d, pattern = "globiom.*\\.csv$", full.names = TRUE, ignore.case = TRUE)
  }), use.names = FALSE)
  cands <- unique(cands[file.exists(cands)])
  if (length(cands) == 0) {
    stop(sprintf("No GLOBIOM CSV found under %s.", input_root), call. = FALSE)
  }
  bnames <- basename(cands)
  finfo <- file.info(cands)
  date_prefix <- ifelse(grepl("^[0-9]{8}", bnames), substr(bnames, 1, 8), NA_character_)
  ord <- order(date_prefix, finfo$mtime, decreasing = TRUE, na.last = TRUE)
  cands[ord[1]]
}

# Read an AgMIP CSV whose header may name one column fewer than its rows hold.
# CAPRI_act4cap27_results_2026* files have the header
#   Model,Scenario,Region,Item,Variable,Year,Unit,Value
# but 9 fields per row: an unnamed source tag ("AgMIPdata") sits before Value.
# A plain fread() then shifts every name by one column. That layout is accepted
# only when the extra column is the second-to-last one and holds text while the
# last holds numbers; any other header/row mismatch stops.
read_agmip_csv <- function(csv_path, model_name) {
  # Parse the header line on its own: fread() on the whole file would already
  # have padded the names to the row width with a guessed "V1".
  hdr <- unlist(data.table::fread(text = readLines(csv_path, n = 1L, warn = FALSE),
                                  header = FALSE, colClasses = "character"),
                use.names = FALSE)
  first_rows <- data.table::fread(csv_path, header = FALSE, skip = 1L, nrows = 100L,
                                  colClasses = "character")
  n_data <- ncol(first_rows)
  if (n_data == length(hdr)) {
    return(data.table::fread(csv_path))
  }
  if (n_data != length(hdr) + 1L || tolower(trimws(hdr[length(hdr)])) != "value") {
    stop(sprintf(
      "%s CSV '%s': header names %d columns but rows hold %d; layout not recognized.",
      toupper(model_name), basename(csv_path), length(hdr), n_data
    ), call. = FALSE)
  }
  col_names <- c(hdr[-length(hdr)], "source", hdr[length(hdr)])
  dt <- data.table::fread(csv_path, header = FALSE, skip = 1L, col.names = col_names)
  val_col <- col_names[length(col_names)]
  if (!is.numeric(dt[[val_col]]) || is.numeric(dt[["source"]])) {
    stop(sprintf(
      "%s CSV '%s': unnamed extra column is not a text tag before a numeric Value; layout not recognized.",
      toupper(model_name), basename(csv_path)
    ), call. = FALSE)
  }
  message(sprintf(
    ">>> [%s] Header names %d columns, rows hold %d: read with an extra 'source' column (values: %s), which is dropped.",
    toupper(model_name), length(hdr), n_data, paste(unique(dt[["source"]]), collapse = ", ")
  ))
  dt
}

read_and_normalize_model_csv <- function(csv_path, model_name, scen_map) {
  if (!file.exists(csv_path)) {
    stop(sprintf("Input CSV for %s does not exist: %s", toupper(model_name), csv_path), call. = FALSE)
  }
  dt <- read_agmip_csv(csv_path, model_name)
  data.table::setnames(dt, tolower(trimws(names(dt))))

  # Convert wide year columns (e.g. 2000, 2010, ..., 2050) to long format if needed
  year_cols <- grep("^[0-9]{4}$", names(dt), value = TRUE)
  if (!("year" %in% names(dt)) && length(year_cols) > 0) {
    id_cols <- setdiff(names(dt), year_cols)
    dt <- data.table::melt(
      dt,
      id.vars = id_cols,
      measure.vars = year_cols,
      variable.name = "year",
      value.name = "value",
      variable.factor = FALSE
    )
    dt[, year := as.integer(year)]
  }

  req_cols <- c("model", "scenario", "region", "variable", "item", "unit", "year", "value")
  missing_cols <- setdiff(req_cols, names(dt))
  if (length(missing_cols) > 0) {
    stop(sprintf(
      "%s CSV '%s' lacks required column(s): %s",
      toupper(model_name), basename(csv_path), paste(missing_cols, collapse = ", ")
    ), call. = FALSE)
  }

  dt <- dt[, ..req_cols]
  dt[, model := tolower(trimws(as.character(model)))]
  dt <- dt[model == tolower(model_name)]
  if (nrow(dt) == 0) {
    stop(sprintf("No rows with model=='%s' found in '%s'.", model_name, basename(csv_path)), call. = FALSE)
  }

  dt[, `:=`(
    scenario_raw = tolower(trimws(as.character(scenario))),
    region       = as.character(region),
    variable     = as.character(variable),
    item         = as.character(item),
    unit         = as.character(unit),
    year         = as.integer(year),
    value        = as.numeric(value)
  )]

  avail_raw <- unique(dt$scenario_raw)
  missing_scens <- setdiff(names(scen_map), avail_raw)
  if (length(missing_scens) > 0) {
    stop(sprintf(
      "%s CSV '%s' is missing expected scenario(s): [%s]. Found: [%s]",
      toupper(model_name), basename(csv_path),
      paste(missing_scens, collapse = ", "),
      paste(avail_raw, collapse = ", ")
    ), call. = FALSE)
  }

  dropped_scens <- setdiff(avail_raw, names(scen_map))
  if (length(dropped_scens) > 0) {
    message(sprintf(
      ">>> [%s] Dropping %d unmapped scenario(s): %s",
      toupper(model_name), length(dropped_scens), paste(dropped_scens, collapse = ", ")
    ))
  }

  dt <- dt[scenario_raw %in% names(scen_map)]
  dt[, scenario := unname(scen_map[scenario_raw])]
  dt[, scenario_raw := NULL]
  dt <- dt[, ..req_cols]
  dt <- unique(dt)

  # Guard against conflicting duplicate keys
  key_cols <- c("model", "scenario", "region", "variable", "item", "unit", "year")
  dup_n <- anyDuplicated(dt, by = key_cols)
  if (dup_n > 0) {
    dup_row <- dt[dup_n]
    stop(sprintf(
      "%s CSV '%s' has conflicting duplicate values for key (%s, %s, %s, %s, %s, %s, %s).",
      toupper(model_name), basename(csv_path),
      dup_row$model, dup_row$scenario, dup_row$region, dup_row$variable,
      dup_row$item, dup_row$unit, dup_row$year
    ), call. = FALSE)
  }

  dt
}

merge_agmip_outputs <- function(magnet_csv = NULL,
                                capri_csv = NULL,
                                globiom_csv = NULL,
                                input_dir = NULL,
                                out_csv = NULL) {
  resolved_files <- list(
    magnet  = if (!is.null(magnet_csv) && nzchar(magnet_csv)) magnet_csv else NULL,
    capri   = if (!is.null(capri_csv) && nzchar(capri_csv)) capri_csv else NULL,
    globiom = if (!is.null(globiom_csv) && nzchar(globiom_csv)) globiom_csv else NULL
  )

  need_root <- any(vapply(resolved_files, is.null, logical(1))) || is.null(out_csv) || !nzchar(out_csv)
  input_root <- if (need_root) resolve_input_root(input_dir) else input_dir

  for (m in c("magnet", "capri", "globiom")) {
    resolved_files[[m]] <- find_model_csv(input_root, m, resolved_files[[m]])
    message(sprintf(">>> [%s] Using input: %s", toupper(m), resolved_files[[m]]))
  }

  parts <- lapply(c("globiom", "capri", "magnet"), function(m) {
    dt_m <- read_and_normalize_model_csv(resolved_files[[m]], m, AGMIP_SCENARIO_MAP[[m]])
    message(sprintf(
      ">>> [%s] Normalized %d rows across %d scenarios (%s)",
      toupper(m), nrow(dt_m), data.table::uniqueN(dt_m$scenario),
      paste(sort(unique(dt_m$scenario)), collapse = ", ")
    ))
    dt_m
  })

  merged <- data.table::rbindlist(parts, use.names = TRUE)
  if (is.null(out_csv) || !nzchar(out_csv)) {
    out_csv <- file.path(input_root, "merged", sprintf("%s_act4cap_agmip_merge.csv", format(Sys.Date(), "%Y%m%d")))
  }

  if (exists("safe_fwrite")) {
    safe_fwrite(merged, out_csv)
  } else {
    dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
    tmp <- file.path(dirname(out_csv), sprintf(".tmp_%d_%s", Sys.getpid(), basename(out_csv)))
    data.table::fwrite(merged, tmp)
    file.rename(tmp, out_csv)
  }

  counts <- merged[, .N, by = .(model, scenario)]
  prov <- list(
    generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    output_csv    = out_csv,
    total_rows    = nrow(merged),
    sources       = lapply(names(resolved_files), function(m) {
      p <- resolved_files[[m]]
      list(model = m, path = p, bytes = file.info(p)$size)
    }),
    scenario_mapping = AGMIP_SCENARIO_MAP,
    row_counts       = counts
  )
  prov_path <- paste0(out_csv, ".provenance.json")
  json_txt <- jsonlite::toJSON(prov, pretty = TRUE, auto_unbox = TRUE)
  if (exists("atomic_replace_file")) {
    tmp_j <- file.path(dirname(prov_path), sprintf(".tmp_%d_%s", Sys.getpid(), basename(prov_path)))
    writeLines(json_txt, tmp_j, useBytes = TRUE)
    atomic_replace_file(tmp_j, prov_path)
  } else {
    writeLines(json_txt, prov_path, useBytes = TRUE)
  }

  message(sprintf(">>> Wrote merged AgMIP CSV (%d rows): %s", nrow(merged), out_csv))
  invisible(list(out_csv = out_csv, provenance_json = prov_path, total_rows = nrow(merged), row_counts = counts))
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  get_arg <- function(flag) {
    idx <- match(flag, args)
    if (!is.na(idx) && idx < length(args)) args[idx + 1L] else NULL
  }
  merge_agmip_outputs(
    magnet_csv  = get_arg("--magnet"),
    capri_csv   = get_arg("--capri"),
    globiom_csv = get_arg("--globiom"),
    input_dir   = get_arg("--input-dir"),
    out_csv     = get_arg("--out")
  )
}

