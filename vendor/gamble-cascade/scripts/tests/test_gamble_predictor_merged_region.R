#!/usr/bin/env Rscript
# =============================================================================
# test_gamble_predictor_merged_region.R -- a region missing from re_groups.csv, labelled by its units' own groups (REAL data)
# =============================================================================
#   Rscript scripts/tests/test_gamble_predictor_merged_region.R <run master mapping .parquet> <predictor.rds> <design.rds>
#   (the design's mapping vintage must sit next to the run mapping, as in a run)
#
# MAGNET reports Greece, Cyprus and Malta as one region, GCM, which the AGMIP crosswalk (built from the GLOBIOM and CAPRI
# start maps) does not list. The units keep their own countries (<cell>_GRC / _CYP / _MLT) in the input space. Checks, on
# every input-space unit of the three countries:
#  1. Ns_reg = GCM is accepted and recorded (regions_by_unit_group, regions_without_fitted_group);
#  2. per unit, group / fitted / pooled opt-in / predicted are the same as with Ns_reg = GRC, CYP, MLT (the GLOBIOM and
#     CAPRI case): Greek units use Greece's fit, Cypriot and Maltese units the pooled coefficients (pooled_regions CYP, MLT);
#  3. utilities are identical in both runs (the countries share no land border, so the region-border lag is the same);
#  4. without the opt-in, no Cypriot or Maltese unit in GCM is predicted (no silent pooled coefficients);
#  5. a missing region whose units have no input-space group still stops.
# Interim predictor with the C.1 override (test only).
# =============================================================================
suppressMessages(library(data.table))
a <- commandArgs(TRUE); stopifnot(length(a) == 3)
Sys.setenv(AGMIP_PRIOR_SOURCE = "gamble_predictor", AGMIP_GAMBLE_PREDICTOR = a[2], AGMIP_GAMBLE_DESIGN = a[3],
           AGMIP_ALLOW_C1_HARD = "1", AGMIP_MODEL = "magnet", AGMIP_OUTPUT_DIR = tempdir(), AGMIP_ALLOW_TEMP_OUTPUT = "1")
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "AGMIP", "config.R"))
pcfg <- current_model_cfg$gamble_predictor
pcfg$missing_units <- "neutral"; pcfg$coverage_gate <- list(max_area_share = 1, max_uncovered_regions = Inf)
ok <- TRUE
chk <- function(nm, cond, det = "") { cat(sprintf("  [%s] %-78s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det)); if (!isTRUE(cond)) ok <<- FALSE }
err <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))

is <- as.data.table(arrow::read_parquet(file.path(pcfg$input_space_dir, "input_space.parquet"), col_select = c("ns", "group")))
u3 <- is[sub("^[0-9]+_", "", ns) %in% c("GRC", "CYP", "MLT"), .(ns = as.character(ns), ctry = sub("^[0-9]+_", "", ns))]
cat(sprintf("units: %s\n", paste(u3[, .N, by = ctry][, sprintf("%s %d", ctry, N)], collapse = ", ")))
dom_sep <- u3[, .(ns, Ns_reg = ctry, area_km2 = 100)]
dom_gcm <- u3[, .(ns, Ns_reg = "GCM", area_km2 = 100)]
run_classes <- fread(file.path(pcfg$crosswalk_dir, "class_map.csv"))$globiom_class
prep <- function(dom, pooled) { p <- pcfg; p$pooled_regions <- pooled; suppressWarnings(prepare_gamble_predictor_prior(p, dom, run_classes, a[1])) }

A <- prep(dom_sep, c("CYP", "MLT"))
B <- prep(dom_gcm, c("CYP", "MLT"))
gcol <- B$pred$groups$col
chk("1a. Ns_reg GCM accepted, recorded with the units' own groups",
    identical(B$provenance$regions_by_unit_group$groups, "CYP|GRC|MLT"), B$provenance$regions_by_unit_group$groups)
chk("1b. GCM listed among the regions without a fitted group", "GCM" %in% B$provenance$regions_without_fitted_group)
cols <- c("ns", gcol, "seen", "pooled_ok", "predict_row")
ua <- A$adapter$units[, ..cols]; ub <- B$adapter$units[, ..cols]; setkey(ua, ns); setkey(ub, ns)
chk("2a. per unit: same group, fitted, pooled opt-in and predicted as with GRC/CYP/MLT", isTRUE(all.equal(ua, ub, check.attributes = FALSE)))
chk("2b. Greek units fitted (own group GRC); Cypriot and Maltese units pooled",
    ub[sub("^[0-9]+_", "", ns) == "GRC", all(seen & get(gcol) == "GRC")] && ub[sub("^[0-9]+_", "", ns) != "GRC", all(!seen & pooled_ok & predict_row)])
st <- rbind(u3[, .(ns, from_class = "GRS", value = 60)], u3[, .(ns, from_class = "FOR|MAN", value = 40)])
to <- setdiff(names(B$adapter$members), "GRS")
nsv <- sort(u3$ns)
Ua <- A$adapter$utilities("GRS", nsv, to, 2030L, st); Ub <- B$adapter$utilities("GRS", nsv, to, 2030L, st)
d <- max(abs(Ua - Ub))
chk("3. utilities identical (GCM vs GRC/CYP/MLT)", d < 1e-10 && all(is.finite(Ub)), sprintf("%d units x %d classes, max |diff| %.1e", nrow(Ub), ncol(Ub), d))
C <- prep(dom_gcm, character(0))
chk("4. without the opt-in, no CYP/MLT unit in GCM is predicted", C$adapter$units[sub("^[0-9]+_", "", ns) != "GRC", !any(predict_row)])
e <- err(prep(rbind(dom_gcm, data.table(ns = c("99999991_XXX", "99999992_XXX"), Ns_reg = "XXX", area_km2 = 100)), c("CYP", "MLT")))
chk("5. a missing region without input-space groups stops", !is.na(e) && grepl("regions missing from re_groups.csv: XXX", e) && grepl("XXX 2", e), substr(e, 1, 90))
if (!ok) stop("test_gamble_predictor_merged_region: FAILED")
cat("All checks passed.\n")
