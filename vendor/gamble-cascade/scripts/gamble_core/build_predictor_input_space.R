#!/usr/bin/env Rscript
# =============================================================================
# build_predictor_input_space.R -- the predictor's covariates on the DOWNSCALING units (design dump)
# =============================================================================
#   Rscript scripts/gamble_core/build_predictor_input_space.R <out_dir> <design.rds> <predictor.rds> \
#           <master_inputs.parquet> <mapping dir> [<unit_res_km> <unit_col>]
#
# The downscaling units differ from the fit's (e.g. LAMASUS_GLOBIOM: fit 10 km x GLOB_NUTS3, downscaling
# 10 km x GLOB_country; BIOCLIMA3_CAPRI: fit 10 km x NUTS3, downscaling 5 km x CAPRI_NUTS; AGMIP: fit
# 10 km x NUTS3, downscaling 10 km x ISO3C). The predictor's covariates for those units are built here with
# the design builder's own aggregation rules (gamble-core drivers/run_lu_pixel_model.R, commit recorded in the
# design) from the SAME inputs the design recorded (master inputs and master-mapping vintage, SHA-256 checked):
#   1. VERIFY: the rules are applied to the fit's own units (design resolution, intersect and mapping-row
#      exclusions) and must reproduce the design on every design unit (stop beyond 1e-6 relative).
#   2. BUILD on the requested units <unit_res_km> x <unit_col> (default: the design's own definition), from
#      every mapping row (no fit exclusions: every downscaling unit needs covariates). Output:
#        - other units than the design's: ALL units;
#        - the design's own units: only those WITHOUT a design row (the design rows are used as they are).
#      Each unit carries the fit's group label (`group`: the design's RE group column per 1 km row, sliced to
#      2 characters where the fit sliced it, majority by weight over the unit) and `region_na` (unit column NA).
#   3. FALLBACK where a covariate is missing over the whole unit (decision 2026-12-02):
#        constant-sum share blocks (soil) -> all-zero row. The fit codes these blocks zero-sum (the block's
#          coefficients sum to 0 per class and draw, checked here), so a zero row adds exactly 0 to every class
#          utility: no information, the same as a uniform composition.
#        continuous covariates -> the design mean over the design rows that carry data for it (yield: rows not
#          coded 0/0 by the builder's missing-yield rule; GDP/Pop: rows > 0, where the builder would have given
#          log1p(0) = 0; others: all rows).
#      Every filled value is flagged (fill_<column>, n_filled) and counted in provenance.json.
#   4. EXTRAPOLATION flags: continuous covariates outside the fit's range (design min/max): n_outside_range,
#      outside_cols.
# The fit itself is not touched: estimation keeps its complete-case sample.
#
# Builder rules reproduced (gamble-core 7f8d495, drivers/run_lu_pixel_model.R):
#   units      ID = EEA_<res>kmID "_" <intersect col> (:885); fit check: mapping rows excluded as the design
#              recorded them (<col> != TRUE, :831; <intersect> in {values}, :838), row counts checked
#   weight     pixel_weight = GLOB_5arcminID_area_km2, 1 where NA or 0 (:867-868); rows unique on
#              (INSPIRE id, EEA_1kmID, ID, pixel_weight) (:906)
#   intensive  weighted.mean(x, pixel_weight, na.rm = TRUE) per unit (:1520)
#   extensive  GDP, Pop: sum(x * pixel_weight, na.rm = TRUE), then log1p (:1526, :1922)
#   year cols  spei48 = spei48_2018 (renamed to the cov year 2020, :667), GHM_HI/GHM_TI = <v>_2020
#   soil       per variable: cells counted by class value, x pixel_weight, summed, normalised per unit -> <v>_s<class> (:913-946)
#   yield      yield_level = rowMeans(Low, Med, High, na.rm = TRUE), yield_response = High - Low (:1695-1696)
# =============================================================================
suppressMessages({ library(data.table); library(arrow) })
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
a <- commandArgs(TRUE)
if (length(a) < 5) stop("usage: see header")
out_dir <- a[1]; des_f <- a[2]; pred_f <- a[3]; mi_f <- a[4]; map_dir <- a[5]
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

des <- readRDS(des_f); pred <- readRDS(pred_f)
if (!identical(colnames(des$X_mat), pred$design_cols)) stop("design and predictor do not match (design columns)")
ip <- des$input_provenance
mi_sha <- gp_sha256_file(mi_f)
if (!identical(mi_sha, ip$master_parquet$sha256)) stop(sprintf("master inputs %s (SHA %s) are not the design's (%s)", mi_f, mi_sha, ip$master_parquet$sha256))
gm_f <- file.path(map_dir, ip$grid_mapping$file)
gm_sha <- gp_sha256_file(gm_f)
if (!identical(gm_sha, ip$grid_mapping$sha256)) stop(sprintf("%s does not match the SHA-256 the design recorded", gm_f))
res <- des$pixel_res_km; icol <- des$pixel_intersect
if (is.null(icol) || !nzchar(icol)) stop("design without an intersect column: not handled here")
u_res <- if (length(a) >= 7) as.integer(a[6]) else res
u_col <- if (length(a) >= 7) a[7] else icol
same_units <- identical(as.integer(u_res), as.integer(res)) && identical(u_col, icol)
cov_year <- ip$years$cov_years
if (!identical(as.integer(cov_year), 2020L)) stop("cov year ", cov_year, ": the year-column rules below are written for 2020")
if (!is.null(ip$socio_parquet) || length(ip$covariates$held) || length(ip$covariates$socio_overridden))
  stop("design with a socio parquet or held covariates: not handled here")
gcol <- des$re_group_col; gsliced <- isTRUE(des$re_group_sliced)
# mapping row exclusions the design recorded (builder :828-842, applied in this order): "<col> != TRUE"
# (DRIVER_REQUIRE_TRUE) and "<intersect> in {v1,v2}" (DRIVER_EXCLUDE_INTERSECT_VALUES)
excl <- ip$mapping_exclusions %||% list()
req_true <- sub(" != TRUE$", "", grep(" != TRUE$", names(excl), value = TRUE))
ex_int <- grep(" in \\{", names(excl), value = TRUE)
if (length(excl) != length(req_true) + length(ex_int)) stop("design mapping exclusions not handled here: ", paste(names(excl), collapse = "; "))
ex_vals <- if (length(ex_int)) {
  if (!all(startsWith(ex_int, paste0(icol, " in {")))) stop("intersect exclusion on another column: ", paste(ex_int, collapse = "; "))
  trimws(strsplit(sub("^.* in \\{(.*)\\}$", "\\1", ex_int), ",")[[1]])
} else character(0)

# ---- mapping (the design's vintage) ------------------------------------------------------------------------
fit_id <- paste0("EEA_", res, "kmID"); u_id <- paste0("EEA_", u_res, "kmID")
mcols <- unique(c("INSPIRE_Europe_buffer_1kmID", "EEA_1kmID", fit_id, u_id, icol, u_col, gcol, "GLOB_5arcminID_area_km2", req_true))
miss_m <- setdiff(mcols, names(open_dataset(gm_f)$schema)); if (length(miss_m)) stop("mapping lacks ", paste(miss_m, collapse = ", "))
gm0 <- as.data.table(read_parquet(gm_f, col_select = mcols))
gm0[, `:=`(INSPIRE_Europe_buffer_1kmID = as.integer(INSPIRE_Europe_buffer_1kmID), EEA_1kmID = as.integer(EEA_1kmID),
           w = as.numeric(GLOB_5arcminID_area_km2))]
gm0[is.na(w) | w == 0, w := 1]
unit_map <- function(g, idc, rc) unique(g[, .(INSPIRE_Europe_buffer_1kmID, EEA_1kmID, ID = paste0(get(idc), "_", get(rc)), w)])

# fit units: the design's exclusions
gfit <- gm0
for (cc in req_true) {
  drop <- !(as.logical(gfit[[cc]]) %in% TRUE)
  if (sum(drop) != excl[[paste(cc, "!= TRUE")]]$rows) stop(cc, " exclusion: ", sum(drop), " rows, the design recorded ", excl[[paste(cc, "!= TRUE")]]$rows)
  gfit <- gfit[!drop]
}
if (length(ex_vals)) {
  drop <- as.character(gfit[[icol]]) %in% ex_vals
  if (sum(drop) != excl[[ex_int]]$rows) stop(ex_int, " exclusion: ", sum(drop), " rows, the design recorded ", excl[[ex_int]]$rows)
  gfit <- gfit[!drop]
}

# ---- 1 km covariates ---------------------------------------------------------------------------------------
mean_raw <- c(Slope_rad = "Slope_rad", Elevation = "Elevation", Aspect_cos_mean = "Aspect_cos_mean", Aspect_sin_mean = "Aspect_sin_mean",
              allPA_share = "allPA_share", CISI = "CISI", Growing_Degree_Days_gdd5 = "Growing_Degree_Days_gdd5",
              Precipitation_Seasonality_bio15 = "Precipitation_Seasonality_bio15", Annual_Precipitation_bio12 = "Annual_Precipitation_bio12",
              spei48 = "spei48_2018", GHM_HI = "GHM_HI_2020", GHM_TI = "GHM_TI_2020",
              yield_index_Low = "yield_index_Low", yield_index_Med = "yield_index_Med", yield_index_High = "yield_index_High")
sum_raw <- c(GDP = "GDP_2020", Pop = "Pop_2020")
soil_vars <- c("OC_TOP", "ROO", "AWC_TOP", "VS")
x1 <- as.data.table(dplyr::collect(dplyr::select(open_dataset(mi_f), dplyr::all_of(c("INSPIRE_Europe_buffer_1kmID", unname(mean_raw), unname(sum_raw), soil_vars)))))
x1[, INSPIRE_Europe_buffer_1kmID := as.integer(INSPIRE_Europe_buffer_1kmID)]
for (j in setdiff(names(x1), "INSPIRE_Europe_buffer_1kmID")) if (is.double(x1[[j]])) set(x1, which(is.nan(x1[[j]])), j, NA_real_)
setnames(x1, unname(c(mean_raw, sum_raw)), names(c(mean_raw, sum_raw)))
soil_cnt <- lapply(setNames(soil_vars, soil_vars), function(v) x1[!is.na(get(v)), .N, by = .(INSPIRE_Europe_buffer_1kmID, val = get(v))])
x1[, (soil_vars) := NULL]; gc(verbose = FALSE)
cols <- pred$input_cols
soil_blocks <- pred$const_sum_blocks[intersect(soil_vars, names(pred$const_sum_blocks))]

# the builder's aggregation over a unit map (INSPIRE id, EEA_1kmID, ID, w)
aggregate_units <- function(gm, check_extra_on = NULL) {
  j1 <- x1[gm, on = "INSPIRE_Europe_buffer_1kmID", nomatch = 0L]
  U <- j1[, c(lapply(.SD[, names(mean_raw), with = FALSE], function(v) weighted.mean(v, w, na.rm = TRUE)),
              lapply(.SD[, names(sum_raw), with = FALSE], function(v) sum(v * w, na.rm = TRUE)),
              setNames(lapply(.SD[, names(sum_raw), with = FALSE], function(v) all(is.na(v))), paste0(".allna_", names(sum_raw)))),
          by = ID, .SDcols = c(names(mean_raw), names(sum_raw), "w")]
  rm(j1); gc(verbose = FALSE)
  for (j in names(mean_raw)) set(U, which(is.nan(U[[j]])), j, NA_real_)
  U[, `:=`(log1p_GDP = log1p(GDP), log1p_Pop = log1p(Pop))][, c("GDP", "Pop") := NULL]
  U[, yield_level := rowMeans(.SD, na.rm = TRUE), .SDcols = c("yield_index_Low", "yield_index_Med", "yield_index_High")]
  U[is.nan(yield_level), yield_level := NA_real_]
  U[, yield_response := yield_index_High - yield_index_Low][, c("yield_index_Low", "yield_index_Med", "yield_index_High") := NULL]
  for (v in soil_vars) {                                         # class columns <v>_s<class value>, as the builder's dcast
    s <- soil_cnt[[v]][gm, on = "INSPIRE_Europe_buffer_1kmID", nomatch = 0L][, .(a = sum(N * w)), by = .(ID, val)]
    s[, a := a / pmax(1e-9, sum(a)), by = ID]
    s <- dcast(s, ID ~ paste0(v, "_s", val), value.var = "a", fill = 0)
    U <- merge(U, s, by = "ID", all.x = TRUE)
  }
  for (v in names(soil_blocks)) {
    # a class the design dropped as empty (no modelled unit occupies it): no area on design units (fit check);
    # on other units its area is dropped and the block renormalised, as the fit has no coefficient for it
    extra <- setdiff(grep(paste0("^", v, "_s"), names(U), value = TRUE), soil_blocks[[v]])
    if (length(extra) && !is.null(check_extra_on)) {
      on_des <- U[ID %in% check_extra_on, sum(unlist(.SD), na.rm = TRUE), .SDcols = extra]
      if (on_des > 1e-9) stop("soil classes ", paste(extra, collapse = ", "), " have area on design units but are not design columns")
    }
    if (length(extra)) U[, (extra) := NULL]
    for (cc in setdiff(soil_blocks[[v]], names(U))) U[, (cc) := NA_real_]
    has <- U[, Reduce(`|`, lapply(.SD, function(z) !is.na(z))), .SDcols = soil_blocks[[v]]]
    for (cc in soil_blocks[[v]]) set(U, which(has & is.na(U[[cc]])), cc, 0)
    if (length(extra)) {
      rs <- U[, rowSums(.SD), .SDcols = soil_blocks[[v]]]
      ok <- has & rs > 0
      for (cc in soil_blocks[[v]]) set(U, which(ok), cc, U[[cc]][ok] / rs[ok])
      none <- has & rs == 0                                     # only dropped classes: no usable soil information
      for (cc in soil_blocks[[v]]) set(U, which(none), cc, NA_real_)
    }
  }
  miss_cols <- setdiff(cols, names(U)); if (length(miss_cols)) stop("aggregation lacks input columns: ", paste(miss_cols, collapse = ", "))
  U
}

# ---- 1. verification on the fit's own units ----------------------------------------------------------------
Ufit <- aggregate_units(unit_map(gfit, fit_id, icol), check_extra_on = des$row_ID)
D <- data.table(ID = des$row_ID, des$X_mat[, cols, drop = FALSE])
R <- Ufit[D[, .(ID)], on = "ID"]
if (R[, anyNA(log1p_GDP)]) stop(R[is.na(log1p_GDP), .N], " design units not rebuilt (unit IDs differ)")
Rm <- as.matrix(R[, ..cols]); Rm[!is.finite(Rm)] <- 0                # the builder's X_mat[!is.finite] <- 0
Dm <- as.matrix(D[, ..cols])
rel <- abs(Rm - Dm) / pmax(1, abs(Dm))
ver <- data.table(column = cols, max_rel_diff = apply(rel, 2, max), rows_diff = colSums(rel > 1e-6))
print(ver[order(-max_rel_diff)][1:10])
fwrite(ver, file.path(out_dir, "verification_vs_design.csv"))
if (any(ver$rows_diff > 0)) stop("the rebuild differs from the design (see table): the aggregation rules are not the builder's")
cat(sprintf(">>> verified: rebuild == design on all %d design units x %d input columns (max rel diff %.2e)\n",
            nrow(D), length(cols), max(ver$max_rel_diff)))

# ---- 2. the requested units --------------------------------------------------------------------------------
if (same_units) {
  S <- Ufit[!ID %in% des$row_ID]
  gsrc <- gfit
} else {
  gsrc <- gm0                                                   # every mapping row: every downscaling unit
  S <- aggregate_units(unit_map(gsrc, u_id, u_col))
}
rm(Ufit); gc(verbose = FALSE)
S <- S[, c("ID", cols, paste0(".allna_", names(sum_raw))), with = FALSE]
for (v in names(sum_raw)) { lc <- paste0("log1p_", v); al <- paste0(".allna_", v); S[get(al) == TRUE, (lc) := NA_real_] }
S[, paste0(".allna_", names(sum_raw)) := NULL]
# group label per unit (the fit's RE group column; sliced as the fit sliced it), majority by weight
gl <- gsrc[, .(ID = paste0(get(if (same_units) fit_id else u_id), "_", get(if (same_units) icol else u_col)),
               g = as.character(get(gcol)), w)]
if (gsliced) gl[, g := substr(g, 1, 2)]
gl <- gl[!is.na(g), .(a = sum(w)), by = .(ID, g)][order(-a)][, .(group = g[1], groups_in_unit = .N), by = ID]
S <- merge(S, gl, by = "ID", all.x = TRUE)
S[, region_na := grepl("_NA$", ID)]

# ---- 3. fallback ---------------------------------------------------------------------------------------------
for (b in names(soil_blocks)) {                                 # premise of the zero-row fallback
  idx <- match(soil_blocks[[b]], pred$cov_names)
  zs <- max(abs(apply(pred$draws$pooled[idx, , , drop = FALSE], c(2, 3), sum)))
  if (zs > 1e-8) stop(sprintf("soil block %s is not zero-sum in the fit (max |sum| %.2e): a zero row would not be neutral", b, zs))
}
fills <- list()
for (b in names(soil_blocks)) {
  bc <- soil_blocks[[b]]; na_row <- S[, Reduce(`&`, lapply(.SD, is.na)), .SDcols = bc]
  part <- S[, Reduce(`|`, lapply(.SD, is.na)), .SDcols = bc] & !na_row
  if (any(part)) stop("soil block ", b, ": ", sum(part), " units with a partly missing block")
  for (cc in bc) set(S, which(na_row), cc, 0)
  S[, (paste0("fill_", b)) := na_row]
  fills[[b]] <- list(rule = "zero row (zero-sum block: utility contribution 0)", units = sum(na_row))
}
cont <- setdiff(cols, unlist(soil_blocks))
data_rows <- function(cn) {                                          # design rows that carry data for cn
  if (cn %in% c("yield_level", "yield_response")) return(!(D$yield_level == 0 & D$yield_response == 0))
  if (cn %in% c("log1p_GDP", "log1p_Pop")) return(D[[cn]] > 0)
  rep(TRUE, nrow(D))
}
for (cn in cont) {
  na <- is.na(S[[cn]])
  if (!any(na)) next
  dr <- data_rows(cn); val <- mean(D[[cn]][dr])
  set(S, which(na), cn, val)
  S[, (paste0("fill_", cn)) := na]
  fills[[cn]] <- list(rule = "design mean over design rows with data", value = val, design_rows_used = sum(dr), units = sum(na))
}
if (S[, anyNA(.SD), .SDcols = cols]) stop("internal: NA left after the fallback")
fill_cols <- grep("^fill_", names(S), value = TRUE)
S[, n_filled := if (length(fill_cols)) rowSums(.SD) else 0, .SDcols = fill_cols]

# ---- 4. extrapolation flags (fit range) ------------------------------------------------------------------------
rng <- vapply(cont, function(cn) range(D[[cn]]), numeric(2))
out <- vapply(cont, function(cn) S[[cn]] < rng[1, cn] | S[[cn]] > rng[2, cn], logical(nrow(S)))
if (!is.matrix(out)) out <- matrix(out, nrow = nrow(S), dimnames = list(NULL, cont))
S[, n_outside_range := rowSums(out)]
S[, outside_cols := apply(out, 1, function(r) paste(cont[r], collapse = "|"))]
setnames(S, "ID", "ns")
setcolorder(S, c("ns", "group", cols))

out_f <- file.path(out_dir, "input_space.parquet")
tmp <- paste0(out_f, ".tmp"); write_parquet(S, tmp); file.rename(tmp, out_f)
prov <- list(
  built = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
  code_commit = tryCatch(system("git rev-parse HEAD", intern = TRUE), error = function(e) NA),
  code_dirty = tryCatch(length(system("git status --porcelain scripts/gamble_core", intern = TRUE)) > 0, error = function(e) NA),
  design_model = des$model_label,
  fit_unit = sprintf("%s km x %s", res, icol), fit_mapping_exclusions = names(excl),
  unit = sprintf("%s km x %s", u_res, u_col), unit_key = sprintf("EEA_%skmID _ %s", u_res, u_col),
  units_written = if (same_units) "units of the fit's definition without a design row" else "every unit of the mapping (no fit exclusions)",
  group_col = gcol, group_sliced = gsliced,
  inputs = list(design = list(path = des_f, sha256 = gp_sha256_file(des_f), builder_commit = ip$gamble_core$commit),
                predictor = list(path = pred_f, sha256 = gp_sha256_file(pred_f)),
                master_inputs = list(path = mi_f, sha256 = mi_sha),
                grid_mapping = list(path = gm_f, sha256 = gm_sha)),
  output = list(file = "input_space.parquet", sha256 = gp_sha256_file(out_f), units = nrow(S), columns = cols,
                units_region_na = sum(S$region_na), units_several_groups = sum(S$groups_in_unit > 1, na.rm = TRUE)),
  verification = list(design_units = nrow(D), max_rel_diff = max(ver$max_rel_diff),
                      rule = "rebuild on the fit's units == design X_mat (non-finite -> 0) on every design unit, 1e-6 relative"),
  fallback = fills,
  extrapolation = list(units_outside_range = sum(S$n_outside_range > 0), by_column = as.list(colSums(out))))
writeLines(jsonlite::toJSON(prov, auto_unbox = TRUE, pretty = TRUE, digits = NA), file.path(out_dir, "provenance.json"))
fmt <- function(x) format(x, big.mark = ",")
writeLines(c(
  sprintf("# Predictor input space: %s on %s (%s)", des$model_label, prov$unit, if (same_units) "units without a design row" else "downscaling units"), "",
  "Generated by `scripts/gamble_core/build_predictor_input_space.R` (see its header for the rules). Do not edit by hand.",
  "`provenance.json` holds the input hashes, the verification, the fallback values and counts; `read_predictor_input_space()`",
  "refuses a file whose hash, design or predictor does not match.", "",
  sprintf("- Design: `%s` (SHA-256 `%s`), fit units %s, builder gamble-core `%s`; predictor `%s`.", basename(des_f),
          substr(prov$inputs$design$sha256, 1, 8), prov$fit_unit, substr(ip$gamble_core$commit, 1, 7), basename(dirname(pred_f))),
  sprintf("- Verified: the rules reproduce the design on all %s design units x %d input columns (max relative difference %.1e).",
          fmt(nrow(D)), length(cols), max(ver$max_rel_diff)),
  sprintf("- `input_space.parquet`: %s units, key `ns` = %s (%s), mapping `%s`; `group` = the fit's %s%s.", fmt(nrow(S)),
          prov$unit_key, prov$units_written, ip$grid_mapping$file, gcol, if (gsliced) " (first 2 characters, as the fit sliced it)" else ""),
  sprintf("- Units whose %s is NA (key ends in `_NA`): %s; units spanning several groups: %s (majority group by area).",
          u_col, fmt(sum(S$region_na)), fmt(sum(S$groups_in_unit > 1, na.rm = TRUE))),
  "- Fallback where a covariate is missing over the whole unit (decision 2026-12-02): soil share blocks -> all-zero row",
  "  (zero-sum blocks in the fit: utility contribution 0, same as a uniform composition); continuous covariates -> design",
  "  mean over the design rows with data. Flags: `fill_<column>`, `n_filled`; fit-range flags: `n_outside_range`, `outside_cols`.", "",
  "| Column | Rule | Units filled | Value |", "| :--- | :--- | ---: | ---: |",
  vapply(names(fills), function(n) sprintf("| %s | %s | %s | %s |", n, fills[[n]]$rule, fmt(fills[[n]]$units),
         if (is.null(fills[[n]]$value)) "0" else format(signif(fills[[n]]$value, 6))), character(1)), "",
  "Rebuild when the design, the master inputs, the mapping vintage or the predictor changes."), file.path(out_dir, "README.md"))
cat(sprintf(">>> %d units (%s) written to %s\n", nrow(S), prov$unit, out_f))
print(rbindlist(lapply(names(fills), function(n) data.table(column = n, units = fills[[n]]$units, value = fills[[n]]$value %||% NA_real_))))
