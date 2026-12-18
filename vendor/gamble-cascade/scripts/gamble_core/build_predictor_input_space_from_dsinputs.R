#!/usr/bin/env Rscript
# =============================================================================
# build_predictor_input_space_from_dsinputs.R -- predictor input space with time-varying socio covariates,
#   from a gamble-core downscaling-inputs table (tools/build_downscale_inputs.R)
# =============================================================================
#   Rscript scripts/gamble_core/build_predictor_input_space_from_dsinputs.R \
#       --src <agmip_downscale_inputs_10km.rds> --src-sha256 <sha> --src-store <acc://...> \
#       --predictor <gamble_predictor.rds> --design <pixel_model_inputs_*.rds> --out <dir> \
#       [--base-year 2020] [--socio-cols log1p_Pop,log1p_GDP]
#
# The source has one row per downscaling unit (10 km cell x ISO3C, the country BEFORE any region recode) and year,
# with the fit's input covariates built by the design builder's definitions (gamble-core codes/downscale_inputs.R),
# NA covariates replaced by the country mean (n_imputed). Writes, into <out>:
#   input_space.parquet  ns (= <cell>_<ISO3C>) | group (= ISO3C, the fit's group key) | <predictor input columns> |
#                        n_filled (= n_imputed) | n_outside_range | outside_cols   -- the BASE-YEAR row of every unit
#   socio_by_year.parquet  ns | year | <socio columns>  -- every year of the source (product levels, no anchoring
#                        to the fit's values; user decision 2026-12-10), read per downscaling period by
#                        gamble_predictor_integration.R (input_space_by_year)
#   provenance.json      the source (path, store, sha256, attributes), predictor and design SHA-256, the rules,
#                        outside-fit-range counts per year, output SHA-256 (read_predictor_input_space() checks them)
# Rules (declared): every non-socio covariate is the base year's (the fit's contemporaneous year; climate stays
# static, as in the LAMASUS projection decision 2026-11-26); only the socio columns vary by period. Fit range =
# [min, max] of the column over the design rows; a unit is outside when any input column is outside it.
# =============================================================================
suppressPackageStartupMessages({ library(data.table); library(arrow); library(jsonlite) })
args <- commandArgs(trailingOnly = TRUE)
opt <- function(k, d = NULL) { i <- match(paste0("--", k), args); if (is.na(i)) { if (is.null(d)) stop("missing --", k); d } else args[i + 1] }
SRC <- opt("src"); SRC_SHA <- tolower(opt("src-sha256")); SRC_STORE <- opt("src-store", "")
PRED <- opt("predictor"); DES <- opt("design"); OUT <- opt("out")
BASE <- as.integer(opt("base-year", "2020"))
SOCIO <- strsplit(opt("socio-cols", "log1p_Pop,log1p_GDP"), ",")[[1]]
sha <- function(f) digest::digest(file = f, algo = "sha256")

src_sha <- sha(SRC)
if (!identical(src_sha, SRC_SHA)) stop(sprintf("source %s has SHA-256 %s, expected %s", SRC, src_sha, SRC_SHA))
x <- as.data.table(readRDS(SRC))
pred <- readRDS(PRED); des <- readRDS(DES)
ic <- pred$input_cols
need <- c("ns", "ISO3C", "year", ic, "n_imputed")
miss <- setdiff(need, names(x)); if (length(miss)) stop("source lacks columns: ", paste(miss, collapse = ", "))
if (length(setdiff(SOCIO, ic))) stop("socio columns that are not predictor inputs: ", paste(setdiff(SOCIO, ic), collapse = ", "))
if (x[, anyNA(.SD), .SDcols = c("ns", "ISO3C", "year", ic)]) stop("source has NA keys or covariates")
x[, unit := paste0(ns, "_", ISO3C)]
if (x[, anyDuplicated(paste(unit, year))]) stop("source has more than one row per unit and year")
if (!BASE %in% x$year) stop("base year ", BASE, " not in the source (years: ", paste(sort(unique(x$year)), collapse = ", "), ")")
years <- sort(unique(x$year))
n_units <- x[year == BASE, .N]
if (x[, .N, by = year][, any(N != n_units)]) stop("the source does not hold the same units in every year")

# fit range per input column, over the design rows (raw design scale, as predict() expects)
dcols <- intersect(ic, colnames(des$X_mat))
if (length(setdiff(ic, dcols))) stop("design X_mat lacks predictor input columns: ", paste(setdiff(ic, dcols), collapse = ", "))
rng <- lapply(dcols, function(cc) range(des$X_mat[, cc], na.rm = TRUE)); names(rng) <- dcols
outside <- function(dt) {
  o <- sapply(ic, function(cc) dt[[cc]] < rng[[cc]][1] - 1e-9 | dt[[cc]] > rng[[cc]][2] + 1e-9)
  if (!is.matrix(o)) o <- matrix(o, nrow = nrow(dt), dimnames = list(NULL, ic))
  list(n = rowSums(o), cols = apply(o, 1, function(r) paste(ic[r], collapse = ",")))
}

b <- x[year == BASE]
ob <- outside(b)
is <- b[, c("unit", "ISO3C", ic, "n_imputed"), with = FALSE]
setnames(is, c("unit", "ISO3C", "n_imputed"), c("ns", "group", "n_filled"))
is[, `:=`(n_outside_range = as.integer(ob$n), outside_cols = ob$cols)]
setorder(is, ns)
sy <- x[, c("unit", "year", SOCIO), with = FALSE]; setnames(sy, "unit", "ns"); setorder(sy, ns, year)

extrap <- rbindlist(lapply(years, function(y) {
  d <- x[year == y]
  data.table(year = y, col = SOCIO, units_below = sapply(SOCIO, function(cc) sum(d[[cc]] < rng[[cc]][1] - 1e-9)),
             units_above = sapply(SOCIO, function(cc) sum(d[[cc]] > rng[[cc]][2] + 1e-9)),
             fit_min = sapply(SOCIO, function(cc) rng[[cc]][1]), fit_max = sapply(SOCIO, function(cc) rng[[cc]][2]))
}))

dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
f_is <- file.path(OUT, "input_space.parquet"); f_sy <- file.path(OUT, "socio_by_year.parquet")
write_parquet(is, f_is); write_parquet(sy, f_sy)
gc_commit <- tryCatch(system2("git", c("rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA_character_)
gc_dirty <- tryCatch(length(system2("git", c("status", "--porcelain", "--", "scripts/gamble_core"), stdout = TRUE)) > 0, error = function(e) NA)
prov <- list(
  built = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), code_commit = gc_commit, code_dirty = gc_dirty,
  builder = "scripts/gamble_core/build_predictor_input_space_from_dsinputs.R",
  unit = "10 km x ISO3C (country before any region recode)", unit_key = "EEA_10kmID _ ISO3C", group_col = "ISO3C",
  base_year = BASE, years = years, socio_cols = SOCIO,
  rules = list(
    base = sprintf("every input column from the source's %d row (the fit's covariate year); climate and the rest static", BASE),
    socio = "socio columns per downscaling period from socio_by_year.parquet: product levels, no anchoring to the fit's values (user decision 2026-12-10); SSP2 for every scenario (user decision 2026-12-14)",
    fill = "NA covariates were replaced by the country mean in the source (n_imputed -> n_filled)",
    fit_range = "[min, max] over the design's X_mat rows"),
  inputs = list(
    source = list(path = normalizePath(SRC, winslash = "/"), store = SRC_STORE, sha256 = src_sha,
                  rows = nrow(x), units = n_units, provenance = attr(x, "provenance")),
    predictor = list(path = normalizePath(PRED, winslash = "/"), sha256 = sha(PRED)),
    design = list(path = normalizePath(DES, winslash = "/"), sha256 = sha(DES))),
  output = list(file = "input_space.parquet", sha256 = sha(f_is), units = nrow(is),
                socio_by_year = list(file = "socio_by_year.parquet", sha256 = sha(f_sy), rows = nrow(sy))),
  verification = list(units_filled = sum(is$n_filled > 0), units_outside_fit_range_base = sum(is$n_outside_range > 0)),
  fallback = list(rule = "country mean (source n_imputed)", units = sum(is$n_filled > 0)),
  extrapolation = extrap)
write_json(prov, file.path(OUT, "provenance.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
message(sprintf("input space: %d units (base %d), %d socio rows over years %s; filled %d; base units outside the fit range %d",
                nrow(is), BASE, nrow(sy), paste(years, collapse = ","), sum(is$n_filled > 0), sum(is$n_outside_range > 0)))
print(extrap)
