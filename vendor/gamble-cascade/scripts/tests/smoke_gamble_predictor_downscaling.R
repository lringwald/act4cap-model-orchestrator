#!/usr/bin/env Rscript
# =============================================================================
# smoke_gamble_predictor_downscaling.R -- one small slice downscaled with the predictor and with the legacy betas
# =============================================================================
#   Rscript scripts/tests/smoke_gamble_predictor_downscaling.R <temp_dir> <run_tag> <legacy_tag> <country> <scenario> <years> <out_dir>
# e.g. P:/.../temp LAMASUS_CP_baseline_20261026 merged_20261009 Luxembourg CP 2010,2020 <scratch>
#
# Same targets, start map and priors for both runs; only the MNL source differs:
#   A  predict_model = gamble_predictor adapter (posterior-mean utilities)
#   B  xmat_full / betas_full = the legacy high_res_xmat / high_res_betas intermediates (<legacy_tag>)
# Writes the LU/LUC outputs of both, the adapter log, a prior comparison (utilities of the largest
# from-class, period 1) and an allocation diff. SMOKE ONLY: interim predictor (C.1 override set here),
# neutral utilities for units without covariates (set here), outputs in <out_dir>, not in the pipeline.
# =============================================================================
suppressMessages({ library(data.table); library(cli) })
a <- commandArgs(TRUE)
T <- a[1]; run_tag <- a[2]; legacy_tag <- a[3]; country <- a[4]; scen <- a[5]; yrs <- as.integer(strsplit(a[6], ",")[[1]]); out <- a[7]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
f <- function(prefix, tag, res = "10km_by_NUTS3_") file.path(T, sprintf("%s_%sLAMASUS_GLOBIOM_%s.qs", prefix, res, tag))
.engine <- Sys.getenv("SMOKE_ENGINE", "external/cascade-core"); suppressMessages(devtools::load_all(.engine, quiet = TRUE))
cat("cascade-core:", normalizePath(.engine, winslash = "/"), system(paste("git -C", shQuote(.engine), "rev-parse --short HEAD"), intern = TRUE),
    if (length(system(paste("git -C", shQuote(.engine), "status --short -- R"), intern = TRUE))) "(+ working-tree edits)" else "(clean)", "
")
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "LAMASUS_GLOBIOM", "config.R"))
source(file.path("scripts", "core", "grid_mapping.R"))
set.seed(20261201)                                                    # execute_luc_downscaling jitters priors with runif()

tg <- as.data.table(qs2::qs_read(f("LUC_targets_full", run_tag, "")))[GLOB_country == country & scenario == scen]
sm <- as.data.table(qs2::qs_read(f("processed_ds_start_map", run_tag)))[GLOB_country == country]
for (cc in c("GLOB_CSYS", "GLOB_CTYP")) if (!cc %in% names(sm)) sm[, (cc) := ""]
sm[, from_class := gsub("_$", "", gsub("_+", "_", paste(GLOB_lu_class, GLOB_CSYS, GLOB_CTYP, sep = "_")))]
start_map <- sm[LUM_area_km2 > 0, .(value = sum(LUM_area_km2)), by = .(ns = as.character(ns), Ns_reg = as.character(Ns_reg), GLOB_country, from_class)]
tg[, Ns_reg := as.character(Ns_reg)]
mg <- unique(start_map[, .(ns, Ns_reg, GLOB_country)])
pr <- as.data.table(qs2::qs_read(f("LAMASUS_GLOBIOM_priors", run_tag)))[GLOB_country == country & scenario == scen]
cat(sprintf("slice: %s / %s, %d units, %.0f km2, %d target rows, %d prior rows, periods %s\n", country, scen, nrow(mg),
            sum(start_map$value), nrow(tg), nrow(pr), paste(yrs, collapse = ",")))
area_in <- sum(start_map$value)

run <- function(label, ...) {
  files <- list(lu_output = file.path(out, paste0(label, "_lu.csv")), luc_output = file.path(out, paste0(label, "_luc.csv")),
                diag_output = file.path(out, paste0(label, "_diag.csv")))
  for (x in files) if (file.exists(x)) file.remove(x)
  assign("mappings", list(mapping_grid = copy(mg)), envir = .GlobalEnv)
  set.seed(20261201)
  t0 <- Sys.time()
  execute_luc_downscaling(targets = copy(tg), start_map = copy(start_map), mapping_grid = copy(mg), priors = copy(pr),
                          region_cols = "Ns_reg", scen_cols = "scenario", time_col = "year", country_col = "GLOB_country",
                          files = files, downscale_resolution = "10km_by_NUTS3", year_filter = yrs, base_year = 2000, ...)
  cat(sprintf("%s: %.1f s\n", label, as.numeric(Sys.time() - t0, units = "secs")))
  list(lu = fread(files$lu_output), luc = fread(files$luc_output), diag = if (file.exists(files$diag_output)) fread(files$diag_output) else NULL)
}

if (identical(Sys.getenv("SMOKE_ONLY_B"), "1")) {                  # legacy path only (engine regression check)
  xm <- as.data.table(qs2::qs_read(f("high_res_xmat", legacy_tag)))[GLOB_country == country]
  bt <- as.data.table(qs2::qs_read(f("high_res_betas", legacy_tag)))[GLOB_country == country]
  xm[, Ns_reg := as.character(Ns_reg)]
  invisible(run("B_legacy", xmat_full = copy(xm), betas_full = copy(bt))); quit(status = 0)
}
# ---- A: predictor ----
pcfg <- current_model_cfg$gamble_predictor; pcfg$allow_c1_hard <- TRUE; pcfg$missing_units <- "neutral"
gp <- suppressWarnings(prepare_gamble_predictor_prior(pcfg, start_map[, .(area_km2 = sum(value)), by = .(ns, Ns_reg)], unique(c(start_map$from_class, tg$from_class, tg$to_class)),
                                                      resolve_grid_mapping_file(current_model_cfg$grid_mapping_file)))
A <- run("A_predictor", predict_model = gp$adapter)
fwrite(rbindlist(gp$adapter$env$log), file.path(out, "A_predictor_units.csv"))
jsonlite::write_json(gp$provenance, file.path(out, "A_predictor_provenance.json"), auto_unbox = TRUE, pretty = TRUE, force = TRUE)

# ---- B: legacy betas ----
xm <- as.data.table(qs2::qs_read(f("high_res_xmat", legacy_tag)))[GLOB_country == country]
bt <- as.data.table(qs2::qs_read(f("high_res_betas", legacy_tag)))[GLOB_country == country]
xm[, Ns_reg := as.character(Ns_reg)]
B <- run("B_legacy", xmat_full = copy(xm), betas_full = copy(bt))

# ---- checks and diffs ----
chk <- function(nm, cond, det = "") cat(sprintf("  [%s] %-62s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det))
for (nm in c("A", "B")) {
  R <- get(nm)
  per <- R$lu[, .(area = sum(value)), by = .(year)]
  chk(sprintf("%s: area conserved in every period", nm), all(abs(per$area - area_in) < 1e-6 * area_in),
      sprintf("max |d| %.2e km2 of %.0f", max(abs(per$area - area_in)), area_in))
  chk(sprintf("%s: every start-map unit in every period", nm), R$lu[, uniqueN(ns), by = year][, all(V1 == nrow(mg))],
      paste(R$lu[, uniqueN(ns), by = year]$V1, collapse = "/"))
  if (!is.null(R$diag) && "unmet" %in% names(R$diag)) cat(sprintf("    %s unmet demand: %.3f km2 (requested %.1f)\n", nm, sum(R$diag$unmet), sum(R$diag$target_requested)))
}
# allocation diff: per unit x class x period
k <- c("year", "ns", "lu")
la <- A$lu[, .(a = sum(value)), by = .(year, ns, lu)]
lb <- B$lu[, .(b = sum(value)), by = .(year, ns, lu)]
d <- merge(la, lb, by = k, all = TRUE); d[is.na(a), a := 0]; d[is.na(b), b := 0]
dd <- d[, .(area = sum(a), abs_diff_km2 = sum(abs(a - b)), share_moved = sum(abs(a - b)) / 2 / sum(a)), by = year]
cat("\nallocation A (predictor) vs B (legacy), per period:\n"); print(dd)
top <- d[, .(abs_diff_km2 = sum(abs(a - b))), by = .(year, lu)][order(-abs_diff_km2)][1:10]
cat("largest class differences:\n"); print(top)
fwrite(d, file.path(out, "allocation_diff.csv"))
# prior diff, period 1, the from-class with the largest area: utilities in the solver gauge
fc <- start_map[from_class %in% tg$from_class, .(a = sum(value)), by = from_class][order(-a)]$from_class[1]
tos <- intersect(unique(tg[year == yrs[1] & from_class == fc & value > 0, to_class]), unique(bt[from_class == fc, to_class]))
nsx <- sort(unique(start_map[from_class == fc, ns]))
UA <- gp$adapter$utilities(from_class = fc, ns = nsx, to_class = tos, timestep = as.character(yrs[1]),
                           areas = start_map[, .(ns, from_class, value)])
X <- dcast(xm[ns %in% nsx & times == "2000"], ns ~ ks, value.var = "value", fun.aggregate = mean)
Bm <- dcast(bt[from_class == fc & to_class %in% tos, .(value = max(value)), by = .(ks, to_class)], ks ~ to_class, value.var = "value", fill = 0)
kk <- intersect(Bm$ks, setdiff(names(X), "ns"))
UB <- as.matrix(X[match(nsx, ns), ..kk]) %*% as.matrix(Bm[match(kk, ks), ..tos]); UB[is.na(UB)] <- 0
pc <- data.table(from_class = fc, to_class = tos,
                 spearman = vapply(tos, function(t) suppressWarnings(cor(UA[, t], UB[, t], method = "spearman")), numeric(1)),
                 sd_predictor = apply(UA, 2, sd), sd_legacy = apply(UB, 2, sd),
                 mean_predictor = colMeans(UA), mean_legacy = colMeans(UB))
cat(sprintf("\nprior utilities, period %d, from-class %s (%d units, %d to-classes): predictor vs legacy\n", yrs[1], fc, length(nsx), length(tos)))
print(pc[order(spearman)], digits = 3)
fwrite(pc, file.path(out, "prior_diff.csv"))
