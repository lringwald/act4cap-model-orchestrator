#!/usr/bin/env Rscript
# =============================================================================
# test_gamble_predictor_socio_by_year.R -- time-varying socio covariates in the predictor adapter (REAL data, AGMIP)
# =============================================================================
#   Rscript scripts/tests/test_gamble_predictor_socio_by_year.R <start_map.qs (AGMIP, units 10 km x ISO3C)> [regions]
#
# With the AGMIP predictor config (agmip-d77d3f4, input space with socio_by_year.parquet), on the given regions at
# the start-map state:
#  1. for periods 2030 and 2050: adapter utilities == predict(pred, units with log1p_Pop / log1p_GDP of that year,
#     the adapter's own lag columns, mundlak_means = group means over ALL predicted domain units with that year's
#     covariates), every (unit, class), |d| < 1e-10 (AGMIP classes map to one predictor class each)
#  2. the socio covariates move the utilities between 2030 and 2050 (max |dV| > 0) and the Mundlak means of
#     log1p_GDP differ between the years
#  3. non-socio covariates are the input space's base-year values in every period
#  4. units of a merged region (BLX) carry their own fitted group (BEL / LUX), not the region label
#  5. a year missing from socio_by_year stops; a unit with covariates but without a value for the year stops
# Needs GAMBLE_HOME (gamble-core with output/prod_fits/agmip-d77d3f4 and the design) and the C.1 evidence.
# =============================================================================
suppressMessages(library(data.table))
a <- commandArgs(TRUE)
sm_f <- a[1]; regions <- if (length(a) >= 2) strsplit(a[2], ",")[[1]] else c("LUX", "AUT")
Sys.setenv(AGMIP_PRIOR_SOURCE = "gamble_predictor")
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "AGMIP", "config.R"))
source(file.path("scripts", "core", "grid_mapping.R"))
pcfg <- current_model_cfg$gamble_predictor
pcfg$missing_units <- "neutral"
ok <- TRUE
chk <- function(nm, cond, det = "") { ok <<- ok && isTRUE(cond)
  cat(sprintf("  [%s] %-78s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det)) }

sm <- as.data.table(qs2::qs_read(sm_f))
if ("scenario" %in% names(sm)) sm <- sm[scenario == sort(unique(scenario))[1]]
if ("times" %in% names(sm)) sm <- sm[times == min(times)]
sm <- sm[area_km2 > 0]
domain <- sm[, .(area_km2 = sum(area_km2)), by = .(ns = as.character(ns), Ns_reg = as.character(Ns_reg))]
classes <- unique(as.character(sm$lu_class))
gp <- prepare_gamble_predictor_prior(pcfg, domain, classes, resolve_grid_mapping_file(current_model_cfg$grid_mapping_file))
pred <- gp$pred; units <- gp$adapter$units; ad <- gp$adapter
SY <- as.data.table(arrow::read_parquet(file.path(pcfg$input_space_dir, "socio_by_year.parquet")))
socio <- c("log1p_Pop", "log1p_GDP")
base_is <- as.data.table(arrow::read_parquet(file.path(pcfg$input_space_dir, "input_space.parquet")))

trace <- file.path(tempdir(), "gp_trace"); unlink(trace, recursive = TRUE); dir.create(trace)
Sys.setenv(LAMASUS_PREDICTOR_TRACE_DIR = trace)
# the adapter reads the trace dir when it is built: rebuild it with the same inputs
ad <- make_gamble_predictor_adapter(pred, gp$units, gp$class_map, build_split_composition(pred, gp$design, gp$units),
                                    mode = "mean", missing_units = "neutral", pooled_regions = pcfg$pooled_regions,
                                    stlag_partial = pcfg$stlag_partial, socio_by_year = list(data = SY, cols = socio),
                                    trace_dir = trace)
ref_V <- function(y, reg, L) {
  u <- as.data.frame(ad$units[Ns_reg == reg][order(ns)])
  v <- SY[year == y][.(u$ns), on = "ns"]
  for (cc in socio) u[[cc]] <- v[[cc]]
  for (j in colnames(L)) u[[j]] <- L[u$ns, j]
  dom <- as.data.frame(ad$units[predict_row == TRUE]); vd <- SY[year == y][.(dom$ns), on = "ns"]
  for (cc in socio) dom[[cc]] <- vd[[cc]]
  for (j in c(pred$nbhd_lag$cols, pred$nbhd_lag$nodata_col)) dom[[j]] <- 0
  MMy <- mundlak_group_means(pred, dom)
  pr <- which(u$predict_row)
  U <- predict(pred, u[pr, , drop = FALSE], stat = "mean", output = "utility", mundlak_means = MMy,
               unseen = if (any(u$pooled_ok[pr])) "pooled" else "error")
  list(U = U, ns = u$ns[pr], MM = MMy)
}
cm1 <- gp$class_map[!is.na(predictor_class)]
for (reg in regions) {
  cat(sprintf("\n== %s\n", reg))
  ar <- sm[Ns_reg == reg, .(ns = as.character(ns), from_class = as.character(lu_class), value = area_km2)]
  res <- list()
  for (y in c(2030L, 2050L)) {
    before <- list.files(trace, pattern = "^V_")
    invisible(ad$utilities(ar$from_class[1], ar$ns[1], ar$from_class[1], y, ar))
    tf <- setdiff(list.files(trace, pattern = "^V_"), before)
    tr <- qs2::qs_read(file.path(trace, tf[length(tf)]))
    R <- ref_V(y, reg, tr$lag)
    kk <- intersect(colnames(tr$V), cm1$globiom_class)
    d <- max(vapply(kk, function(k) max(abs(tr$V[R$ns, k] - R$U[, cm1[globiom_class == k, predictor_class]])), 0))
    chk(sprintf("1. %d: adapter V == predict(year covariates, year Mundlak means)", y), d < 1e-10,
        sprintf("max |dV| %.1e over %d units x %d classes", d, length(R$ns), length(kk)))
    res[[as.character(y)]] <- list(V = tr$V, MM = R$MM)
  }
  dv <- max(abs(res[["2030"]]$V - res[["2050"]]$V))
  chk("2. utilities move between 2030 and 2050", dv > 0, sprintf("max |dV| %.3f", dv))
  gcols <- grep("log1p_GDP", colnames(res[["2030"]]$MM), value = TRUE)
  dm <- max(abs(res[["2030"]]$MM[, gcols, drop = FALSE] - res[["2050"]]$MM[, gcols, drop = FALSE]))
  chk("2. Mundlak means of log1p_GDP differ between 2030 and 2050", dm > 0, sprintf("max |d| %.3f", dm))
  u <- ad$units[Ns_reg == reg]; b <- base_is[.(u$ns), on = "ns"]
  other <- setdiff(pred$input_cols, socio)
  db <- max(vapply(other, function(cc) max(abs(u[[cc]] - b[[cc]]), na.rm = TRUE), 0))
  chk("3. non-socio covariates are the base-year input space values", db < 1e-12, sprintf("max |d| %.1e", db))
}
if ("BLX" %in% ad$units$Ns_reg) {
  g <- ad$units[Ns_reg == "BLX", unique(get(pred$groups$col))]
  chk("4. BLX units carry their own fitted groups", length(g) && all(g %in% c("BEL", "LUX")) && all(g %in% pred$groups$levels),
      paste(g, collapse = ","))
} else cat("  [SKIP] 4. no BLX region in this start map\n")
reg <- regions[1]; ar <- sm[Ns_reg == reg, .(ns = as.character(ns), from_class = as.character(lu_class), value = area_km2)]
e1 <- tryCatch({ ad$utilities(ar$from_class[1], ar$ns[1], ar$from_class[1], 2045L, ar); "no error" }, error = function(e) conditionMessage(e))
chk("5. a year missing from socio_by_year stops", grepl("no year 2045", e1), e1)
SYm <- SY[!(year == 2030L & ns == ad$units[Ns_reg == reg & has_cov == TRUE, ns][1])]
ad2 <- make_gamble_predictor_adapter(pred, gp$units, gp$class_map, build_split_composition(pred, gp$design, gp$units),
                                     mode = "mean", missing_units = "neutral", pooled_regions = pcfg$pooled_regions,
                                     stlag_partial = pcfg$stlag_partial, socio_by_year = list(data = SYm, cols = socio))
e2 <- tryCatch({ ad2$utilities(ar$from_class[1], ar$ns[1], ar$from_class[1], 2030L, ar); "no error" }, error = function(e) conditionMessage(e))
chk("5. a unit with covariates but no value for the year stops", grepl("have no values", e2), substr(e2, 1, 90))
cat(if (ok) "\nALL PASS\n" else "\nSOME CHECKS FAILED\n")
if (!ok) quit(status = 1)
