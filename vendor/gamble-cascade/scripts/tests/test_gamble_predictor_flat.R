#!/usr/bin/env Rscript
# =============================================================================
# test_gamble_predictor_flat.R -- regions without a model utility are downscaled flat; the coverage gate (REAL data)
# =============================================================================
#   Rscript scripts/tests/test_gamble_predictor_flat.R <temp_dir> <run_tag> [scenario, default CP] [years, default 2010,2020] [resolution, default 10km_by_GLOB_NUTS3]
# e.g. P:/globiom/Projects/LAMASUS/DS_results/temp LAMASUS_CP_baseline_20261026
#
# Decision 2026-12-02: a region without covariates is downscaled WITHOUT MNL priors (flat); if that holds for the
# majority of the area, or for several or very large regions (= countries), the run stops.
# A. check_prior_coverage() on a SYNTHETIC unit table (labelled synthetic; areas made up for the rule check only):
#    one small uncovered region passes; > 50% of the area, 2 uncovered regions, or one region >= 100,000 km2 stop.
# B. real predictor, domain Luxembourg + Malta (Malta has no covariates): missing_units = "flat" declares
#    flat_regions = MaltaReg, Luxembourg keeps its model utilities, the gate passes and is in the provenance.
# C. real predictor, domain Luxembourg + Malta + Cyprus: the gate stops (2 uncovered regions).
# D. engine (cascade-core execute_luc_downscaling), Malta: the run WITH the adapter (Malta in flat_regions) gives
#    exactly the same LU/LUC outputs as the run WITHOUT any prior model, and the adapter is never called for Malta.
# Interim predictor with the C.1 override (test only).
# =============================================================================
suppressMessages({ library(data.table); library(cli) })
a <- commandArgs(TRUE)
T <- a[1]; run_tag <- a[2]; scen <- if (length(a) >= 3) a[3] else "CP"
ds_res <- if (length(a) >= 5) a[5] else "10km_by_GLOB_NUTS3"
yrs <- as.integer(strsplit(if (length(a) >= 4) a[4] else "2010,2020", ",")[[1]])
.engine <- Sys.getenv("TEST_ENGINE", "external/cascade-core"); suppressMessages(devtools::load_all(.engine, quiet = TRUE))
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "LAMASUS_GLOBIOM", "config.R"))
source(file.path("scripts", "core", "grid_mapping.R"))
f <- function(prefix, res = paste0(ds_res, "_")) file.path(T, sprintf("%s_%sLAMASUS_GLOBIOM_%s.qs", prefix, res, run_tag))
ok <- TRUE
chk <- function(nm, cond, det = "") { cat(sprintf("  [%s] %-80s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det)); if (!isTRUE(cond)) ok <<- FALSE }
err <- function(expr) tryCatch({ force(expr); NULL }, error = function(e) conditionMessage(e))

# ---- A. gate rules, SYNTHETIC table ----
cat("== A. check_prior_coverage on a synthetic unit table ==\n")
mk <- function(reg_area, uncovered) {                                 # one unit per 100 km2; uncovered regions: no model utility
  u <- rbindlist(lapply(names(reg_area), function(r) data.table(ns = paste0(r, "_", seq_len(reg_area[[r]] / 100)), Ns_reg = r,
                                                                predict_row = !r %in% uncovered)))
  list(units = u, area = u[, .(ns, area_km2 = 100)])
}
s1 <- mk(c(R1 = 50000, R2 = 40000, R3 = 3000), "R3")
chk("A1. one small uncovered region (3% of the area): passes", is.null(err(check_prior_coverage(s1$units, s1$area))))
s2 <- mk(c(R1 = 30000, R2 = 40000), "R2")
e2 <- err(check_prior_coverage(s2$units, s2$area))
chk("A2. 57% of the area uncovered: stops", !is.null(e2) && grepl("of the domain area", e2))
s3 <- mk(c(R1 = 80000, R2 = 3000, R3 = 2000), c("R2", "R3"))
e3 <- err(check_prior_coverage(s3$units, s3$area))
chk("A3. two uncovered regions (6% of the area): stops", !is.null(e3) && grepl("2 regions", e3))
s4 <- mk(c(R1 = 300000, R2 = 120000), "R2")
e4 <- err(check_prior_coverage(s4$units, s4$area))
chk("A4. one uncovered region of 120,000 km2 (29% of the area): stops", !is.null(e4) && grepl("large region", e4))
s5 <- mk(c(R1 = 80000, R2 = 3000), character(0)); s5$units[ns %in% paste0("R2_", 1:10), predict_row := FALSE]
chk("A5. 1,000 of 3,000 km2 of a region uncovered (< 50%): region not counted, passes",
    is.null(err(check_prior_coverage(s5$units, s5$area))) && length(check_prior_coverage(s5$units, s5$area)$uncovered_regions) == 0)

# ---- real inputs ----
sm <- as.data.table(qs2::qs_read(f("processed_ds_start_map")))
tg_all <- as.data.table(qs2::qs_read(f("LUC_targets_full", "")))
for (cc in c("GLOB_CSYS", "GLOB_CTYP")) if (!cc %in% names(sm)) sm[, (cc) := ""]
sm[, from_class := gsub("_$", "", gsub("_+", "_", paste(GLOB_lu_class, GLOB_CSYS, GLOB_CTYP, sep = "_")))]
start_all <- sm[LUM_area_km2 > 0, .(value = sum(LUM_area_km2)), by = .(ns = as.character(ns), Ns_reg = as.character(Ns_reg), GLOB_country, from_class)]
run_classes <- unique(c(start_all$from_class, tg_all$from_class, tg_all$to_class))
gm <- resolve_grid_mapping_file(current_model_cfg$grid_mapping_file)
pcfg <- current_model_cfg$gamble_predictor; pcfg$allow_c1_hard <- TRUE
# Malta and Cyprus serve as regions WITHOUT covariates here: the input space (which gives them covariates since
# 2026-12-02) and their pooled opt-in are switched off, so B-D test the flat mechanism itself.
pcfg$input_space_dir <- ""; pcfg$pooled_regions <- character(0)
stopifnot(identical(pcfg$missing_units, "flat"))
dom_of <- function(countries) start_all[GLOB_country %in% countries, .(area_km2 = sum(value)), by = .(ns, Ns_reg)]

# ---- B. Luxembourg + Malta ----
cat("\n== B. Luxembourg + Malta, missing_units = 'flat' ==\n")
P <- suppressWarnings(prepare_gamble_predictor_prior(pcfg, dom_of(c("Luxembourg", "Malta")), run_classes, gm))
u <- P$adapter$units
print(u[, .(units = .N, predicted = sum(predict_row)), by = Ns_reg])
chk("B1. flat_regions == MaltaReg (no unit with covariates)", identical(P$adapter$flat_regions, "MaltaReg"))
chk("B2. Luxembourg keeps model utilities", u[Ns_reg == "LuxembourgReg", sum(predict_row) > 0])
cv <- P$provenance$coverage
chk("B3. gate passed and is in the provenance (Malta the only uncovered region)",
    identical(cv$uncovered_regions, "MaltaReg") && identical(P$provenance$flat_regions, "MaltaReg"),
    sprintf("%.1f%% of %.0f km2 without a model utility", 100 * cv$total$share_without, cv$total$area_km2))

# ---- C. Luxembourg + Malta + Cyprus ----
cat("\n== C. Luxembourg + Malta + Cyprus ==\n")
eC <- err(suppressWarnings(prepare_gamble_predictor_prior(pcfg, dom_of(c("Luxembourg", "Malta", "Cyprus")), run_classes, gm)))
chk("C1. gate stops: 2 uncovered regions", !is.null(eC) && grepl("2 regions", eC) && grepl("CyprusReg", eC) && grepl("MaltaReg", eC))
if (!is.null(eC)) cat("   ", sub("\n.*", "", eC), "\n")

# ---- D. engine: Malta with the adapter == Malta without any prior model ----
cat("\n== D. execute_luc_downscaling, Malta, adapter (flat) vs no prior model ==\n")
out <- file.path(tempdir(), "flat_test"); dir.create(out, showWarnings = FALSE)
start_map <- start_all[GLOB_country == "Malta"]
tg <- tg_all[GLOB_country == "Malta" & scenario == scen][, Ns_reg := as.character(Ns_reg)]
mg <- unique(start_map[, .(ns, Ns_reg, GLOB_country)])
pr <- as.data.table(qs2::qs_read(f("LAMASUS_GLOBIOM_priors")))[GLOB_country == "Malta" & scenario == scen]
if (!nrow(tg)) stop("no ", scen, " targets for Malta in ", f("LUC_targets_full", ""))
run <- function(label, ...) {
  files <- list(lu_output = file.path(out, paste0(label, "_lu.csv")), luc_output = file.path(out, paste0(label, "_luc.csv")),
                diag_output = file.path(out, paste0(label, "_diag.csv")))
  for (x in files) if (file.exists(x)) file.remove(x)
  assign("mappings", list(mapping_grid = copy(mg)), envir = .GlobalEnv)
  set.seed(20261202)
  suppressMessages(execute_luc_downscaling(targets = copy(tg), start_map = copy(start_map), mapping_grid = copy(mg), priors = copy(pr),
                          region_cols = "Ns_reg", scen_cols = "scenario", time_col = "year", country_col = "GLOB_country",
                          files = files, downscale_resolution = ds_res, year_filter = yrs, base_year = 2000, ...))
  list(lu = fread(files$lu_output), luc = fread(files$luc_output))
}
n_log0 <- length(P$adapter$env$log)
A <- run("A_adapter", predict_model = P$adapter)
B <- run("B_noprior")
chk("D1. the adapter was never called for Malta", length(P$adapter$env$log) == n_log0)
srt <- function(x) { x <- copy(x); setcolorder(x, sort(names(x))); setorderv(x, names(x)); x }
dlu <- if (identical(dim(A$lu), dim(B$lu))) max(abs(srt(A$lu)$value - srt(B$lu)$value)) else Inf
dluc <- if (identical(dim(A$luc), dim(B$luc))) max(abs(srt(A$luc)$value - srt(B$luc)$value)) else Inf
chk("D2. LU outputs identical (adapter-flat vs no prior model)", identical(names(srt(A$lu)), names(srt(B$lu))) && dlu == 0,
    sprintf("%d rows, max |d| %.1e", nrow(A$lu), dlu))
chk("D3. LUC outputs identical", identical(names(srt(A$luc)), names(srt(B$luc))) && dluc == 0, sprintf("%d rows, max |d| %.1e", nrow(A$luc), dluc))
area_in <- sum(start_map$value)
chk("D4. area conserved in every period", A$lu[, .(a = sum(value)), by = year][, all(abs(a - area_in) < 1e-6 * area_in)],
    sprintf("%.0f km2", area_in))

cat(if (ok) "\nALL PASS\n" else "\nSOME CHECKS FAILED\n")
if (!ok) quit(status = 1)
