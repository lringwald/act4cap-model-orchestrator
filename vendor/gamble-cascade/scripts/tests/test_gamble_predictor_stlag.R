#!/usr/bin/env Rscript
# =============================================================================
# test_gamble_predictor_stlag.R -- the spatial lag the adapter feeds to the predictor, on real data
# =============================================================================
#   Rscript scripts/tests/test_gamble_predictor_stlag.R <start_map.qs> <targets.qs> [countries, default Luxembourg,Austria]
#
# For each region and the base-year state, recomputes the lag INDEPENDENTLY (plain loops over cells,
# no data.table joins, no predictor code) and compares it with what the adapter passes to predict():
#   1. units with all 8 neighbour cells in their region: the fit's definition (mean of the 8 neighbours);
#   2. units whose neighbourhood the region border cuts and that the fit saw complete: mean over the
#      present neighbour cells and the unit's own cell (stlag_partial = "region_border");
#   3. units the fit saw incomplete (all-zero design lag) and that are incomplete here: all zero;
#   4. every lag row: class shares + NODATA = 1, counts add up to the region's units.
# Uses the interim predictor with the C.1 override (test only).
# =============================================================================
suppressMessages(library(data.table))
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "LAMASUS_GLOBIOM", "config.R"))
source(file.path("scripts", "core", "grid_mapping.R"))
a <- commandArgs(TRUE)
countries <- if (length(a) >= 3) strsplit(a[3], ",")[[1]] else c("Luxembourg", "Austria")
sm <- as.data.table(qs2::qs_read(a[1])); tg <- as.data.table(qs2::qs_read(a[2]))
for (cc in c("GLOB_CSYS", "GLOB_CTYP")) if (!cc %in% names(sm)) sm[, (cc) := ""]
sm[, from_class := gsub("_$", "", gsub("_+", "_", paste(GLOB_lu_class, GLOB_CSYS, GLOB_CTYP, sep = "_")))]
ok <- TRUE
chk <- function(nm, cond, det = "") { cat(sprintf("  [%s] %-78s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det)); if (!isTRUE(cond)) ok <<- FALSE }

for (country in countries) {
  s <- sm[GLOB_country == country & LUM_area_km2 > 0, .(value = sum(LUM_area_km2)), by = .(ns = as.character(ns), Ns_reg = as.character(Ns_reg), from_class)]
  dom <- s[, .(area_km2 = sum(value)), by = .(ns, Ns_reg)]
  pcfg <- current_model_cfg$gamble_predictor; pcfg$allow_c1_hard <- TRUE; pcfg$missing_units <- "neutral"
  gp <- suppressWarnings(prepare_gamble_predictor_prior(pcfg, dom, unique(c(s$from_class, tg$from_class, tg$to_class)),
                                                        resolve_grid_mapping_file(current_model_cfg$grid_mapping_file)))
  ad <- gp$adapter; e <- environment(ad$utilities); sl <- gp$pred$nbhd_lag; cls <- sl$classes; r <- sl$res_m
  cat(sprintf("\n== %s ==\n", country))
  for (reg in unique(dom$Ns_reg)) {
    st <- s[Ns_reg == reg, .(ns, from_class, value)]
    ns_reg <- sort(unique(st$ns))
    # --- what the adapter feeds to predict() ---
    ad$env$cur_time <- "base"; S <- e$lag_state(st, ns_reg)
    nd <- as.data.frame(ad$units[.(ns_reg)])
    L <- lag_columns(gp$pred, nd, as.data.frame(S)[, cls, drop = FALSE])$nbhd
    P <- e$partial_lag(nd, S); L[P$rows, ] <- P$L
    # --- independent: per-cell composition (shares over lag classes, sub-units averaged), plain loops ---
    M <- as.matrix(as.data.frame(S)[, cls]); rs <- rowSums(M); M <- M / ifelse(rs > 0, rs, 1)
    ck <- paste(round(nd$X), round(nd$Y))
    cellc <- sapply(split(seq_len(nrow(M)), ck), function(ix) colMeans(M[ix, , drop = FALSE]))
    cellc <- t(cellc)
    ref <- matrix(0, nrow(nd), length(cls) + 1, dimnames = list(NULL, c(sl$cols, sl$nodata_col)))
    rule <- character(nrow(nd))
    for (i in seq_len(nrow(nd))) {
      x <- round(nd$X[i]); y <- round(nd$Y[i]); nbk <- character(0)
      for (dx in c(-r, 0, r)) for (dy in c(-r, 0, r)) if (!(dx == 0 && dy == 0)) nbk <- c(nbk, paste(x + dx, y + dy))
      pres <- nbk[nbk %in% rownames(cellc)]
      if (length(pres) == 8) { v <- colMeans(cellc[pres, , drop = FALSE]); rule[i] <- "fit_8" }
      else if (isTRUE(nd$fit_lag_complete[i])) { v <- colMeans(cellc[c(pres, paste(x, y)), , drop = FALSE]); rule[i] <- "partial" }
      else { v <- rep(0, length(cls)); rule[i] <- "zero" }
      ref[i, ] <- c(v, max(0, 1 - sum(v)))
    }
    d <- abs(L - ref)
    cat(sprintf("  %s: %d units (fit_8 %d, partial %d, zero %d)\n", reg, nrow(nd), sum(rule == "fit_8"), sum(rule == "partial"), sum(rule == "zero")))
    chk("1. complete neighbourhood: adapter lag == mean of the 8 neighbours", max(c(0, d[rule == "fit_8", ])) < 1e-12,
        sprintf("max |d| %.1e over %d units", max(c(0, d[rule == "fit_8", ])), sum(rule == "fit_8")))
    chk("2. cut by the region border, complete in the fit: == mean(present + own cell)", max(c(0, d[rule == "partial", ])) < 1e-12,
        sprintf("max |d| %.1e over %d units", max(c(0, d[rule == "partial", ])), sum(rule == "partial")))
    chk("3. incomplete in the fit and here: all zero (NODATA = 1)", max(c(0, d[rule == "zero", ])) < 1e-12,
        sprintf("max |d| %.1e over %d units", max(c(0, d[rule == "zero", ])), sum(rule == "zero")))
    chk("4. every row sums to 1; rule counts add up; adapter's rows == independent partial rows",
        max(abs(rowSums(L) - 1)) < 1e-12 && length(P$rows) == sum(rule == "partial") && identical(sort(P$rows), which(rule == "partial")),
        sprintf("max |rowsum-1| %.1e", max(abs(rowSums(L) - 1))))
  }
}
cat(if (ok) "\nALL PASS\n" else "\nSOME CHECKS FAILED\n")
if (!ok) quit(status = 1)
