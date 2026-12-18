#!/usr/bin/env Rscript
# =============================================================================
# test_gamble_predictor_adapter.R -- the integrated predictor path reproduces predict() (REAL data)
# =============================================================================
#   Rscript scripts/tests/test_gamble_predictor_adapter.R <start_map.qs> <targets.qs> [regions, comma-separated]
#
# On the given regions at the base-year state (the harmonized start map):
#  1. utilities: adapter$utilities(from, ns, to) == predict(pred, newdata, y_lag_state, output = "utility",
#     from_class = <member of from>)[, <member of to>] for every single-member (from, to) pair, |d| < 1e-10;
#     the reference state is built here independently of the adapter's state code
#  2. probabilities: in mode "draw", exp(V_k - logsumexp_all) == sum of predict(draw, output = "prob") over
#     the members of k, for EVERY GLOBIOM class (single and multi-member), |d| < 1e-10
#  3. mode "mean" for a multi-member class == mean over draws of the per-draw log-sum-exp, |d| < 1e-10
#  4. counts: every region unit has a row; predicted + neutral = units; nothing dropped
# The reference spatial lag: lag_columns() (the fit's definition) on the reference state, with the rows the
# region border cuts replaced by the mean over the present neighbour cells and the own cell, computed here
# with plain loops (stlag_partial = "region_border"; checked in detail by test_gamble_predictor_stlag.R).
# Uses the configured interim predictor; the C.1 override and missing_units = "neutral" are set HERE, for
# the test only.
# =============================================================================
suppressMessages(library(data.table))
ref_lag <- function(pred, nd, ref) {        # independent reference lag (see header)
  sl <- pred$nbhd_lag; cls <- sl$classes; r <- sl$res_m
  L <- lag_columns(pred, nd, as.data.frame(ref)[, cls, drop = FALSE])$nbhd
  M <- as.matrix(as.data.frame(ref)[, cls]); rs <- rowSums(M); M <- M / ifelse(rs > 0, rs, 1)
  ck <- paste(round(nd$X), round(nd$Y))
  cellc <- t(sapply(split(seq_len(nrow(M)), ck), function(ix) colMeans(M[ix, , drop = FALSE])))
  for (i in seq_len(nrow(nd))) {
    x <- round(nd$X[i]); y <- round(nd$Y[i]); nbk <- character(0)
    for (dx in c(-r, 0, r)) for (dy in c(-r, 0, r)) if (!(dx == 0 && dy == 0)) nbk <- c(nbk, paste(x + dx, y + dy))
    pres <- nbk[nbk %in% rownames(cellc)]
    if (length(pres) < 8 && isTRUE(nd$fit_lag_complete[i])) {
      v <- colMeans(cellc[c(pres, paste(x, y)), , drop = FALSE]); L[i, ] <- c(v, max(0, 1 - sum(v))) }
  }
  L
}
a <- commandArgs(TRUE)
sm_f <- a[1]; tg_f <- a[2]; regions <- if (length(a) >= 3) strsplit(a[3], ",")[[1]] else c("LuxembourgReg", "AustriaReg")
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "LAMASUS_GLOBIOM", "config.R"))
source(file.path("scripts", "core", "grid_mapping.R"))
pcfg <- current_model_cfg$gamble_predictor
pcfg$allow_c1_hard <- TRUE; pcfg$missing_units <- "neutral"
ok <- TRUE
chk <- function(nm, cond, det = "") { ok <<- ok && isTRUE(cond)
  cat(sprintf("  [%s] %-70s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det)) }

sm <- as.data.table(qs2::qs_read(sm_f)); tg <- as.data.table(qs2::qs_read(tg_f))
sm[, from_class := gsub("_$", "", gsub("_+", "_", paste(GLOB_lu_class, GLOB_CSYS, GLOB_CTYP, sep = "_")))]
run_classes <- unique(c(sm$from_class, tg$from_class, tg$to_class))
sm <- sm[Ns_reg %in% regions & LUM_area_km2 > 0]
areas_all <- sm[, .(value = sum(LUM_area_km2)), by = .(ns = as.character(ns), Ns_reg = as.character(Ns_reg), from_class)]
t0 <- Sys.time()
P <- suppressWarnings(prepare_gamble_predictor_prior(pcfg, areas_all[, .(area_km2 = sum(value)), by = .(ns, Ns_reg)], run_classes,
                                                     resolve_grid_mapping_file(current_model_cfg$grid_mapping_file)))
cat(sprintf("prepared in %.1f s; C.1 status '%s' (override %s); chains %s\n", as.numeric(Sys.time() - t0, units = "secs"),
            P$provenance$c1$status, P$provenance$c1$override, paste(P$provenance$c1$chains_used, collapse = ",")))
pred <- P$pred; ad <- P$adapter; cm <- P$class_map; gcol <- pred$groups$col
mem <- split(cm[!is.na(predictor_class), predictor_class], cm[!is.na(predictor_class), globiom_class])
single <- names(mem)[lengths(mem) == 1]

for (rg in regions) {
  cat(sprintf("\n== %s ==\n", rg))
  areas <- areas_all[Ns_reg == rg, .(ns, from_class, value)]
  ns_reg <- sort(unique(areas$ns))
  # ---- independent reference state over the lag classes (same declared split rule) ----
  u <- ad$units[ns %in% ns_reg]
  sc <- build_split_composition(pred, P$design, u)
  ref <- matrix(0, length(ns_reg), length(pred$classes), dimnames = list(ns_reg, pred$classes))
  for (r in seq_len(nrow(areas))) {
    m <- mem[[areas$from_class[r]]]; if (is.null(m)) next          # NODATA: no members
    i <- areas$ns[r]
    if (length(m) == 1) { ref[i, m] <- ref[i, m] + areas$value[r]; next }
    w <- sc$unit[i, m]
    if (any(is.na(w)) || sum(w) <= 0) { g <- u[ns == i][[gcol]]; w <- if (g %in% rownames(sc$group)) sc$group[g, m] else NA }
    if (any(is.na(w)) || sum(w) <= 0) w <- sc$all[m]
    ref[i, m] <- ref[i, m] + areas$value[r] * w / sum(w)
  }
  nd <- as.data.frame(u[match(ns_reg, ns)])
  Lr <- ref_lag(pred, nd, ref); for (j in colnames(Lr)) nd[[j]] <- Lr[, j]
  pr <- nd$predict_row
  stopifnot(is.logical(pr), sum(pr) > 0)
  cat(sprintf("  units %d, with covariates %d, predicted %d\n", length(ns_reg), sum(nd$has_cov), sum(pr)))
  # ---- 1. utilities, mode mean ----
  t1 <- Sys.time()
  from_cls <- intersect(single, unique(areas$from_class))
  to_cls <- intersect(single, unique(tg$to_class))
  dmax <- 0; npairs <- 0
  for (fc in from_cls) {
    Uref <- predict(pred, nd, output = "utility", from_class = mem[[fc]],
                    mundlak_means = ad$mundlak_means, unseen = "error")[pr, , drop = FALSE]
    Ua <- ad$utilities(from_class = fc, ns = nd$ns[pr], to_class = to_cls, timestep = "2010", areas = areas)
    dmax <- max(dmax, abs(Ua - Uref[, unlist(mem[to_cls]), drop = FALSE])); npairs <- npairs + length(to_cls)
  }
  cat(sprintf("  adapter time incl. one state build: %.1f s\n", as.numeric(Sys.time() - t1, units = "secs")))
  chk("1. utilities == predict(from_class) on single-member pairs", dmax < 1e-10,
      sprintf("max |dU| %.1e over %d units x %d pairs", dmax, sum(pr), npairs))
  # ---- 4. counts ----
  V <- ad$env$V
  lg <- ad$env$log[[length(ad$env$log)]]
  chk("4. one row per region unit; predicted + neutral = units", nrow(V) == length(ns_reg) && lg$predicted + lg$neutral == lg$units &&
        all(V[!pr, ] == 0), sprintf("%d units = %d predicted + %d neutral", lg$units, lg$predicted, lg$neutral))
  # ---- 2. probabilities, mode draw ----
  d <- 17L
  ad_d <- make_gamble_predictor_adapter(pred, P$units, cm, P$adapter$env$split_comp %||% build_split_composition(pred, P$design, P$units),
                                        mode = "draw", draw = d, missing_units = "neutral")
  invisible(ad_d$utilities(from_class = from_cls[1], ns = nd$ns[pr], to_class = to_cls[1], timestep = "2010", areas = areas))
  Vd <- ad_d$env$V[pr, , drop = FALSE]
  Pd <- predict(pred, nd, draw = d, output = "prob", mundlak_means = ad$mundlak_means, unseen = "error")[pr, , drop = FALSE]
  Ud <- predict(pred, nd, draw = d, output = "utility", mundlak_means = ad$mundlak_means, unseen = "error")[pr, , drop = FALSE]
  lse_all <- apply(Ud, 1, function(x) max(x) + log(sum(exp(x - max(x)))))
  dp <- max(vapply(names(mem), function(k) max(abs(exp(Vd[, k] - lse_all) - rowSums(Pd[, mem[[k]], drop = FALSE]))), numeric(1)))
  chk("2. draw mode: aggregated probabilities == predict(prob) summed over members", dp < 1e-10,
      sprintf("max |dP| %.1e over %d GLOBIOM classes", dp, length(mem)))
  # ---- 3. mode mean, multi-member classes: mean over draws of the per-draw lse ----
  A <- predict(pred, nd, draw = "all", output = "utility", mundlak_means = ad$mundlak_means, unseen = "error")[pr, , , drop = FALSE]
  multi <- names(mem)[lengths(mem) > 1]
  dm <- max(vapply(multi, function(k) { m <- mem[[k]]
    l <- apply(A[, m, , drop = FALSE], c(1, 3), function(x) max(x) + log(sum(exp(x - max(x)))))
    max(abs(rowMeans(l) - V[pr, k])) }, numeric(1)))
  jensen <- max(vapply(multi, function(k) { m <- mem[[k]]; Um <- apply(A[, m, , drop = FALSE], c(1, 2), mean)
    max(abs(apply(Um, 1, function(x) max(x) + log(sum(exp(x - max(x))))) - V[pr, k])) }, numeric(1)))
  chk("3. mean mode: multi-member classes = mean over draws of log-sum-exp", dm < 1e-10,
      sprintf("max |d| %.1e (%d classes); lse of mean utilities would differ by up to %.3f", dm, length(multi), jensen))
}
cat("\nsplit rules used (area km2):\n"); print(ad$env$split_rules)
cat(if (ok) "\nALL PASS\n" else "\nFAILURES\n"); quit(status = if (ok) 0 else 1)
