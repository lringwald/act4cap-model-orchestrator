# =============================================================================
# SCRIPT: generate_agmip_reports.R
# PURPOSE: Two Exploratory-tier HTML reports for one finished AgMIP run
#          (reporting-publication rulebook), adapted from the BIOCLIMA3_CAPRI
#          transition report and regional summary (generate_transition_report.R,
#          generate_regional_summary.R):
#   1. <run_id>_transitions_report.html  - the regional gross transition targets
#      (Step 3, compute_agmip_transitions.R) before downscaling
#   2. <run_id>_regional_summary.html    - the downscaled land use (lu/luc parquet)
#      by EU, country and class, with CSV tables
#
# AgMIP differs from BIOCLIMA3_CAPRI: regions are countries (Ns_reg = ISO3C), there
# are several periods (base year -> each model year) and several scenarios (each
# compared with the base scenario), and the classes are the model's own (CRP|ARA|...,
# GRS, FOR|..., ONV, OLD, BUI, *_other) without management-intensity tiers.
#
# Usage:
#   Rscript pipelines/AGMIP/generate_agmip_reports.R <run_dir> [<temp_dir>]
#   <temp_dir> defaults to the run manifest's paths$temp. Nothing is guessed: the
#   run's own manifest, transitions intermediate and outputs must exist.
# =============================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(rmarkdown)
  library(cli)
})

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || !nzchar(args[1])) stop("Usage: generate_agmip_reports.R <run_dir> [<temp_dir>]")
run_dir <- normalizePath(args[1], winslash = "/", mustWork = TRUE)

# ---- 1. The run: manifest, ids, temp dir -------------------------------------
man_f <- list.files(run_dir, pattern = "_run_manifest\\.json$", full.names = TRUE)
if (length(man_f) != 1) stop("Expected exactly one *_run_manifest.json in ", run_dir, ", found ", length(man_f))
man    <- jsonlite::fromJSON(man_f, simplifyVector = TRUE)
run_id <- man$run$run_id
if (is.null(run_id) || !nzchar(run_id)) stop("The manifest has no run$run_id: ", man_f)
temp_dir <- if (length(args) >= 2 && nzchar(args[2])) args[2] else man$paths$temp
if (is.null(temp_dir) || !dir.exists(temp_dir)) stop("Temp dir not found (argument 2 or manifest paths$temp): ", temp_dir)
temp_dir <- normalizePath(temp_dir, winslash = "/")
cli_h1("AgMIP reports for {run_id}")

pkg_dir <- if (dir.exists("pipelines/AGMIP")) normalizePath("pipelines/AGMIP", winslash = "/") else
  stop("Run from the repository root (pipelines/AGMIP not found under ", getwd(), ")")
report_sha <- tryCatch(trimws(system("git rev-parse --short HEAD", intern = TRUE)[1]), error = function(e) NA_character_)

prior_src <- if (is.null(man$pixel_prior_models$prior_source)) "none" else as.character(man$pixel_prior_models$prior_source)
meta <- list(
  run_id        = run_id,
  run_dir       = run_dir,
  temp_dir      = temp_dir,
  model         = sub("^ACT4CAP_AgMIP_", "", man$run$run_basename),
  run_commit    = substr(as.character(man$pipeline_code$commit), 1, 8),
  run_branch    = as.character(man$pipeline_code$branch),
  run_dirty     = isTRUE(man$pipeline_code$dirty),
  engine_commit = substr(as.character(man$engine_cascade_core$commit), 1, 8),
  engine_pin_ok = isTRUE(man$engine_cascade_core$matches_pin),
  prior_source  = prior_src,
  predictor     = if (prior_src == "none") "none" else basename(dirname(man$pixel_prior_models$predictor$path)),
  c1_status     = if (prior_src == "none") "n/a" else as.character(man$pixel_prior_models$c1$status),
  c1_override   = isTRUE(man$pixel_prior_models$c1$override),
  input_dir     = as.character(man$paths$input_dir),
  started_at    = as.character(man$run$started_at),
  finished_at   = as.character(man$finished$at),
  report_sha    = report_sha,
  build_time    = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
)

# ---- 2. Class taxonomy (sector) ----------------------------------------------
# Outside-model zones carry *_other classes (and CRP|ARA in MAGNET); they are flagged
# by class name here and by the outside_model_zones intermediate below.
agmip_sector <- function(cls) {
  fcase(
    grepl("_other$", cls),     "Outside model (_other)",
    grepl("^CRP\\|ARA", cls),  "Cropland (arable)",
    grepl("^CRP\\|PRM", cls),  "Cropland (permanent)",
    grepl("^CRP", cls),        "Cropland",
    grepl("^GRS", cls),        "Grassland",
    grepl("^FOR", cls),        "Forest",
    grepl("^ONV", cls),        "Other natural vegetation",
    grepl("^OLD", cls),        "Other land",
    grepl("^NLD", cls),        "Other land",
    grepl("^BUI", cls),        "Built-up",
    default = "Other"
  )
}

# ---- 3. Transition targets (Step 3) ------------------------------------------
tr_f <- list.files(temp_dir, pattern = paste0("^AgMIP_transitions_AGMIP_", man$run$run_basename, "_", man$run$run_date, "\\.qs$"),
                   full.names = TRUE)
if (length(tr_f) != 1) stop("Expected one AgMIP_transitions_AGMIP_", man$run$run_basename, "_", man$run$run_date, ".qs in ", temp_dir,
                            ", found ", length(tr_f))
tr <- as.data.table(qs2::qs_read(tr_f))
need <- c("scenario", "Ns_reg", "year", "from_class", "to_class", "value")
if (length(miss <- setdiff(need, names(tr)))) stop("Transitions lack columns: ", paste(miss, collapse = ", "))
tr <- tr[, .(value = sum(value)), by = .(scenario, Ns_reg, year = as.integer(year), from_class, to_class)]

oz_f <- list.files(temp_dir, pattern = paste0("^outside_model_zones_AGMIP_", man$run$run_basename, "_", man$run$run_date, "\\.qs$"),
                   full.names = TRUE)
outside <- if (length(oz_f) == 1) as.data.table(qs2::qs_read(oz_f)) else NULL

cov_f    <- file.path(temp_dir, "AgMIP_harmonization_coverage.csv")
coverage <- if (file.exists(cov_f)) fread(cov_f) else NULL
ipf_f    <- file.path(run_dir, paste0(run_id, "_ipf_diagnostics.csv"))
ipf      <- if (file.exists(ipf_f)) fread(ipf_f) else NULL
harm_f   <- file.path(run_dir, paste0(run_id, "_harmonization_check.csv"))
harm     <- if (file.exists(harm_f)) fread(harm_f) else NULL

scens     <- sort(unique(tr$scenario))
scen_base <- if ("base" %in% scens) "base" else stop("The transitions have no 'base' scenario (", paste(scens, collapse = ", "), ")")

# ---- 4. Downscaled land use (lu / luc parquet) -------------------------------
lu_files  <- list.files(run_dir, pattern = paste0("^", run_id, "_lu_.+\\.parquet$"),  full.names = TRUE)
luc_files <- list.files(run_dir, pattern = paste0("^", run_id, "_luc_.+\\.parquet$"), full.names = TRUE)
if (!length(lu_files))  stop("No ", run_id, "_lu_*.parquet in ", run_dir)
if (!length(luc_files)) stop("No ", run_id, "_luc_*.parquet in ", run_dir)

cli_alert_info("Reading {length(lu_files)} lu parquet file(s)")
lu_reg <- rbindlist(lapply(lu_files, function(f) {
  dt <- as.data.table(arrow::read_parquet(f, memory_map = FALSE))
  dt[, .(area_km2 = sum(value, na.rm = TRUE)), by = .(scenario, Ns_reg, year = as.integer(year), lu, flag = downscaling_area_flag)]
}), use.names = TRUE)
flag_tab <- lu_reg[, .(area_km2 = sum(area_km2)), by = .(scenario, flag)]
lu_reg   <- lu_reg[, .(area_km2 = sum(area_km2)), by = .(scenario, Ns_reg, year, lu)]
lu_reg[, sector := agmip_sector(lu)]

years   <- sort(unique(lu_reg$year))
if (length(years) < 2) stop("Need at least two years in the lu output, found: ", paste(years, collapse = ", "))
# The engine writes the start map as the base-year state of every lu file, so the first lu year is the
# base year (the manifest does not record it)
base_year <- years[1]
# compute_agmip_transitions.R injects base-year rows that are persistence only (the start state); they are
# not a period and are dropped here, after checking they hold no class change
if (tr[year == base_year & from_class != to_class & value > 0, .N]) stop("Base-year transition rows hold class changes; expected persistence only")
tr <- tr[year != base_year]
if (!nrow(tr) || min(tr$year) <= base_year) stop("Transition years (", paste(sort(unique(tr$year)), collapse = ", "), ") do not follow the base year ", base_year)
y_end   <- max(years)

# Region x class x year table, change against the base year of the same scenario
lu_reg <- merge(lu_reg, lu_reg[year == base_year, .(scenario, Ns_reg, lu, area_base_km2 = area_km2)],
                by = c("scenario", "Ns_reg", "lu"), all.x = TRUE)
lu_reg[is.na(area_base_km2), area_base_km2 := 0]
lu_reg[, delta_km2 := area_km2 - area_base_km2]
# ... and against the base scenario in the same year
lu_reg <- merge(lu_reg, lu_reg[scenario == scen_base, .(Ns_reg, lu, year, area_basescen_km2 = area_km2)],
                by = c("Ns_reg", "lu", "year"), all.x = TRUE)
lu_reg[is.na(area_basescen_km2), area_basescen_km2 := 0]
lu_reg[, diff_vs_base_km2 := area_km2 - area_basescen_km2]
setcolorder(lu_reg, c("scenario", "Ns_reg", "year", "sector", "lu"))
setorder(lu_reg, scenario, Ns_reg, year, sector, lu)
fwrite(lu_reg, file.path(run_dir, paste0(run_id, "_country_class_summary.csv")))
cli_alert_success("Saved {run_id}_country_class_summary.csv ({nrow(lu_reg)} rows)")

cli_alert_info("Reading {length(luc_files)} luc parquet file(s)")
luc_reg <- rbindlist(lapply(luc_files, function(f) {
  dt <- as.data.table(arrow::read_parquet(f, memory_map = FALSE))
  dt[, .(area_km2 = sum(value, na.rm = TRUE)), by = .(scenario, Ns_reg, year = as.integer(year), from_class, to_class)]
}), use.names = TRUE)
luc_reg[, `:=`(from_sector = agmip_sector(from_class), to_sector = agmip_sector(to_class))]
fwrite(luc_reg[from_class != to_class], file.path(run_dir, paste0(run_id, "_country_gross_flows.csv")))
cli_alert_success("Saved {run_id}_country_gross_flows.csv")

ac_f <- file.path(run_dir, paste0(run_id, "_area_conservation.csv"))
ps_f <- file.path(run_dir, paste0(run_id, "_performance_summary.csv"))
area_cons <- if (file.exists(ac_f)) fread(ac_f) else NULL
perf_sum  <- if (file.exists(ps_f)) fread(ps_f) else NULL

# ---- 5. Render ---------------------------------------------------------------
bundle <- c(meta, list(
  base_year = base_year, y_end = y_end, years = years, scen_base = scen_base, scens = scens,
  transitions = tr, outside = outside, coverage = coverage, ipf = ipf, harm = harm,
  lu_reg = lu_reg, luc_reg = luc_reg, flag_tab = flag_tab, area_cons = area_cons, perf_sum = perf_sum,
  sources = list(transitions = tr_f, outside = if (length(oz_f)) oz_f else NA_character_, coverage = cov_f,
                 lu = basename(lu_files), luc = basename(luc_files), manifest = man_f)
))
bundle_path <- file.path(tempdir(), paste0(run_id, "_agmip_report_bundle.rds"))
saveRDS(bundle, bundle_path)

render_one <- function(template, out_name) {
  cli_alert_info("Rendering {out_name}")
  rmarkdown::render(
    input             = file.path(pkg_dir, template),
    output_file       = out_name,
    output_dir        = run_dir,
    intermediates_dir = tempdir(),
    knit_root_dir     = getwd(),
    params            = list(bundle_path = bundle_path),
    envir             = new.env(),
    quiet             = TRUE
  )
  cli_alert_success("Written {file.path(run_dir, out_name)}")
}
render_one("agmip_transition_report_template.Rmd", paste0(run_id, "_transitions_report.html"))
render_one("agmip_regional_summary_template.Rmd",  paste0(run_id, "_regional_summary.html"))
