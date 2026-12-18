#!/usr/bin/env Rscript
# =============================================================================
# test_gamble_predictor_pooled.R -- pooled-effects fallback for regions without a fitted group (REAL data)
# =============================================================================
#   Rscript scripts/tests/test_gamble_predictor_pooled.R <start_map.qs> <targets.qs> [stand-in region, default LuxembourgReg]
#
# A. CyprusReg and MaltaReg (no fitted group, no design covariates), with the pooled opt-in:
#    every unit is reported as "no covariates", none gets a model utility, and missing_units = "stop" stops
#    listing them. (The pooled fallback needs their covariates first.)
# B. The pooled path itself, on a stand-in: the units of <stand-in region> relabelled to a group that is
#    not in the fit, region opted in. Checks, at the base-year state:
#    1. the Mundlak group means the adapter uses for the stand-in == the plain means of its own units;
#    2. utilities == X %*% (posterior mean of the POOLED coefficients), built here by hand from
#       pred$draws$pooled (no random-effect deviation), with X from gamble_design() on the adapter's lag;
#    3. they differ from the stand-in's own fitted-group utilities (the RE deviation is really dropped);
#    4. without the opt-in: missing_units = "stop" stops when the adapter is built; "neutral" gives utility 0
#       and reports the units as unseen group (the pooled coefficients are never used without the opt-in).
# Interim predictor with the C.1 override (test only).
# =============================================================================
suppressMessages(library(data.table))
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "LAMASUS_GLOBIOM", "config.R"))
source(file.path("scripts", "core", "grid_mapping.R"))
a <- commandArgs(TRUE)
stand_in <- if (length(a) >= 3) a[3] else "LuxembourgReg"
sm <- as.data.table(qs2::qs_read(a[1])); tg <- as.data.table(qs2::qs_read(a[2]))
for (cc in c("GLOB_CSYS", "GLOB_CTYP")) if (!cc %in% names(sm)) sm[, (cc) := ""]
sm[, from_class := gsub("_$", "", gsub("_+", "_", paste(GLOB_lu_class, GLOB_CSYS, GLOB_CTYP, sep = "_")))]
run_classes <- unique(c(sm$from_class, tg$from_class, tg$to_class))
gm <- resolve_grid_mapping_file(current_model_cfg$grid_mapping_file)
ok <- TRUE
chk <- function(nm, cond, det = "") { cat(sprintf("  [%s] %-74s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det)); if (!isTRUE(cond)) ok <<- FALSE }
st_of <- function(regs) sm[Ns_reg %in% regs & LUM_area_km2 > 0, .(value = sum(LUM_area_km2)), by = .(ns = as.character(ns), Ns_reg = as.character(Ns_reg), from_class)]

# ---- A. Cyprus and Malta ----
cat("== A. CyprusReg, MaltaReg ==\n")
s <- st_of(c("CyprusReg", "MaltaReg")); dom <- s[, .(area_km2 = sum(value)), by = .(ns, Ns_reg)]
pcfg <- current_model_cfg$gamble_predictor; pcfg$allow_c1_hard <- TRUE
pcfg$pooled_regions <- c("CyprusReg", "MaltaReg"); pcfg$missing_units <- "neutral"
pcfg$coverage_gate <- list(max_area_share = 1, max_uncovered_regions = Inf)   # CY/MT alone are 100% uncovered by design
pcfg0 <- pcfg; pcfg0$input_space_dir <- ""                          # without the input space: no covariates
P <- suppressWarnings(prepare_gamble_predictor_prior(pcfg0, dom, run_classes, gm))
u <- P$adapter$units
print(u[, .(units = .N, with_covariates = sum(has_cov), group_in_fit = sum(seen), pooled_opt_in = sum(pooled_ok), predicted = sum(predict_row)), by = Ns_reg])
chk("A1. no input space: no CY/MT unit has covariates, none is predicted (no silent utility)", u[, sum(has_cov) == 0 & sum(predict_row) == 0],
    sprintf("%d units", nrow(u)))
chk("A2. reported as regions without a fitted group", setequal(P$provenance$regions_without_fitted_group, c("CyprusReg", "MaltaReg")))
pcfg0$missing_units <- "stop"
e <- tryCatch({ suppressWarnings(prepare_gamble_predictor_prior(pcfg0, dom, run_classes, gm)); NULL }, error = function(e) conditionMessage(e))
chk("A3. no input space, missing_units = 'stop': stops and lists CY/MT", !is.null(e) && grepl("CyprusReg", e) && grepl("MaltaReg", e))
# with the input space (config): covariates from it, own group label, pooled coefficients
P <- suppressWarnings(prepare_gamble_predictor_prior(pcfg, dom, run_classes, gm))
u <- P$adapter$units
print(u[, .(units = .N, input_space = sum(cov_source == "input_space"), group = paste(unique(get(P$pred$groups$col)), collapse = "|"),
            pooled_opt_in = sum(pooled_ok), predicted = sum(predict_row)), by = Ns_reg])
chk("A4. input space: every CY/MT unit it holds is predicted with pooled coefficients",
    u[cov_source == "input_space", all(predict_row & pooled_ok & !seen)] && u[, sum(cov_source == "input_space")] > 0,
    sprintf("%d of %d units (the rest: keys not in the design's mapping vintage)", u[, sum(predict_row)], nrow(u)))
chk("A5. groups are the countries (Cyprus, Malta), not NA", u[cov_source == "input_space", setequal(unique(get(P$pred$groups$col)), c("Cyprus", "Malta"))])
chk("A6. Mundlak means exist for Cyprus and Malta", all(c("Cyprus", "Malta") %in% rownames(P$adapter$mundlak_means)))
s_cm <- s[ns %in% u[predict_row == TRUE, ns]]
fc_cm <- s_cm[, .(a = sum(value)), by = from_class][order(-a)]$from_class[1]
to_cm <- setdiff(names(P$adapter$members), fc_cm)
U_cm <- P$adapter$utilities(fc_cm, sort(unique(s_cm$ns)), to_cm, "base", s_cm[, .(ns, from_class, value)])
chk("A7. CY/MT utilities finite and not all zero", all(is.finite(U_cm)) && any(U_cm != 0), sprintf("%d units x %d to-classes", nrow(U_cm), ncol(U_cm)))

# ---- B. pooled path on a stand-in ----
cat(sprintf("\n== B. stand-in: %s relabelled to a group outside the fit ==\n", stand_in))
s <- st_of(stand_in); dom <- s[, .(area_km2 = sum(value)), by = .(ns, Ns_reg)]
pcfg$missing_units <- "neutral"; pcfg$pooled_regions <- character(0)
P <- suppressWarnings(prepare_gamble_predictor_prior(pcfg, dom, run_classes, gm))
pred <- P$pred; gcol <- pred$groups$col
u_seen <- copy(P$units)
u_new <- copy(P$units); u_new[, (gcol) := "STAND_IN_UNSEEN"]
stopifnot(!"STAND_IN_UNSEEN" %in% pred$groups$levels)
mk <- function(units, pooled) make_gamble_predictor_adapter(pred, units, P$class_map, build_split_composition(pred, P$design, units),
                                                            mode = "mean", missing_units = "neutral", pooled_regions = pooled)
ad_seen <- mk(u_seen, character(0)); ad_pool <- mk(u_new, stand_in)
cm <- P$class_map; mem <- split(cm[!is.na(predictor_class), predictor_class], cm[!is.na(predictor_class), globiom_class])
single <- names(mem)[lengths(mem) == 1]
st <- s[, .(ns, from_class, value)]; ns_reg <- sort(unique(st$ns))
fc <- intersect(single, st[, .(a = sum(value)), by = from_class][order(-a)]$from_class)[1]
tos <- setdiff(intersect(single, unique(tg$to_class)), fc)
U_pool <- ad_pool$utilities(fc, ns_reg, tos, "base", st)
U_seen <- ad_seen$utilities(fc, ns_reg, tos, "base", st)
# 1. Mundlak means of the unseen group = plain means of its own predicted units
pr <- ad_pool$units[predict_row == TRUE]
own <- sapply(pred$mundlak$mean_cols, function(m) mean(pr[[m]]))
mm <- ad_pool$mundlak_means["STAND_IN_UNSEEN", pred$mundlak$mean_cols]
chk("B1. Mundlak means of the unseen group == means over its own units", max(abs(mm - own)) < 1e-10, sprintf("max |d| %.1e", max(abs(mm - own))))
# 2. by hand: X (with the adapter's lag) %*% mean pooled coefficients, in the from-class gauge
e2 <- environment(ad_pool$utilities); ad_pool$env$cur_time <- "base"
S <- e2$lag_state(st, ns_reg); nd <- as.data.frame(ad_pool$units[.(ns_reg)])
L <- lag_columns(pred, nd, as.data.frame(S)[, pred$nbhd_lag$classes, drop = FALSE])$nbhd
Pl <- e2$partial_lag(nd, S); L[Pl$rows, ] <- Pl$L
for (j in colnames(L)) nd[[j]] <- L[, j]
rows <- which(nd$predict_row)
X <- gamble_design(pred, nd[rows, ], mundlak_means = ad_pool$mundlak_means)$X
B <- apply(pred$draws$pooled, c(1, 2), mean)                         # k x J posterior mean, pooled = no RE deviation
stopifnot(identical(rownames(B), colnames(X)))
eta <- X %*% B
base <- setdiff(pred$classes, colnames(B))                           # reference class (utility 0), if any
if (length(base)) eta <- cbind(eta, matrix(0, nrow(eta), length(base), dimnames = list(NULL, base)))
getU <- function(k) eta[, mem[[k]]]
Uh <- sapply(tos, function(k) getU(k) - getU(fc))
d2 <- max(abs(U_pool[rows, tos, drop = FALSE] - Uh))
chk("B2. utilities == X %*% mean(pooled coefficients), from-class gauge", d2 < 1e-10, sprintf("max |d| %.1e over %d units x %d to-classes", d2, length(rows), length(tos)))
d3 <- max(abs(U_pool[rows, ] - U_seen[rows, ]))
chk("B3. differ from the fitted group's utilities (RE deviation dropped)", d3 > 1e-3, sprintf("max |d| %.3f", d3))
e4 <- tryCatch({ make_gamble_predictor_adapter(pred, u_new, P$class_map, build_split_composition(pred, P$design, u_new),
                    mode = "mean", missing_units = "stop", pooled_regions = character(0)); NULL }, error = function(e) conditionMessage(e))
chk("B4a. no opt-in, missing_units = 'stop': stops when the adapter is built", !is.null(e4) && grepl("unseen_group", e4))
ad_no <- mk(u_new, character(0)); nm <- ad_no$info$no_model_units
U_no <- ad_no$utilities(fc, ns_reg, tos, "base", st)
chk("B4b. no opt-in, 'neutral': utility 0, reported as unseen group", all(U_no == 0) && sum(nm$unseen_group) == sum(u_new$has_cov),
    sprintf("%d units reported", sum(nm$unseen_group)))
cat(if (ok) "\nALL PASS\n" else "\nSOME CHECKS FAILED\n")
if (!ok) quit(status = 1)
