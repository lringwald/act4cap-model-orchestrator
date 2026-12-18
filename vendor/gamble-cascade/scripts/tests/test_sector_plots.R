# Tests for plot_area_reduction_by_landuse.R and plot_sector_income_intensity.R
#
# Both figure scripts must read the current run's sector-metrics bundle only, take
# caption numbers and axis limits from the run, and check the result-dependent
# statements in their captions (stop, or warn with verify_report_strict = FALSE).
#
# Synthetic data, test only. Run from the repository root:
#   Rscript scripts/tests/test_sector_plots.R

suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
repo <- normalizePath(".")
area_script <- file.path(repo, "pipelines/BMLEH_Los1_CAPRI/plot_area_reduction_by_landuse.R")
income_script <- file.path(repo, "pipelines/BMLEH_Los1_CAPRI/plot_sector_income_intensity.R")
prefix <- "DS_BMLEH_Los1_CAPRI_run_5km_20261104"

pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}

# Baseline: restricted 1000 kha (34 % grassland), unrestricted 500 kha (83 % cropland).
# Scenario a: restricted -60 kha (-6 %), unrestricted -40 kha (-8 %) -> "paradox" holds.
lu_rows <- function(scen, crop_in, past_in, crop_out, past_out)
  data.table(scenario = scen, Cropland_In_ha = crop_in, Cropland_Out_ha = crop_out, Pasture_In_ha = past_in,
             Pasture_Out_ha = past_out, TotalAg_In_ha = crop_in + past_in, TotalAg_Out_ha = crop_out + past_out)
econ_rows <- function(sector, gm_in, gm_out, pr_in, pr_out, lsu = FALSE) {
  d <- data.table(scenario = c("NoShockdefaulta", "SO1_DEdefaulta", "SO1_EU27defaulta"), Sector = sector,
                  GM_In_Mio = gm_in, GM_Out_Mio = gm_out, Profit_In_Mio = pr_in, Profit_Out_Mio = pr_out,
                  Tenant_In_Mio = 0, Tenant_Out_Mio = 0, Sub_In_Mio = 0, Sub_Out_Mio = 0)
  if (lsu) d[, `:=`(LSU_In_Mio = 2, LSU_Out_Mio = 1)]
  d
}
make_run <- function(lu = NULL, lsu_profit_in = c(20, 18, 21), lsu_profit_out = c(100, 99, 103), run_id = prefix) {
  base <- tempfile("sp_"); run_dir <- file.path(base, prefix); dir.create(run_dir, recursive = TRUE)
  if (is.null(lu)) lu <- rbind(lu_rows("NoShockdefaulta", 660e3, 340e3, 415e3, 85e3),
                               lu_rows("SO1_DEdefaulta", 610e3, 330e3, 377e3, 83e3),
                               lu_rows("SO1_EU27defaulta", 615e3, 332e3, 380e3, 84e3))
  # crop net-profit loss of 300 EUR/ha in restricted areas: outside the old fixed limits c(0, 220)
  crop <- econ_rows("Crop", c(900, 600, 650), c(500, 400, 420), c(400, 400 - 0.3 * 660, 210), c(200, 150, 160))
  # net-profit loss (baseline minus scenario): DE positive, EU-27 negative by default
  lsu <- econ_rows("Livestock", c(50, 45, 47), c(30, 28, 29), lsu_profit_in, lsu_profit_out, lsu = TRUE)
  saveRDS(list(lu = lu, crop = crop, lsu = lsu, run_id = run_id, eval_year = 2025L), file.path(run_dir, "sector_metrics_data.rds"))
  run_dir
}
run_fig <- function(script, run_dir, strict = TRUE, prefix_arg = prefix) {
  env <- new.env(parent = globalenv())
  sys.source(file.path(repo, "pipelines/BMLEH_Los1_CAPRI/report_objects.R"), envir = env)
  env$output_prefix <- prefix_arg
  env$paths <- list(output_dir = run_dir)
  env$current_model_cfg <- list(verify_report_strict = strict)
  old <- setwd(repo); on.exit(setwd(old))
  warn <- character()
  out <- capture.output(res <- withCallingHandlers(
    tryCatch({ suppressMessages(sys.source(script, envir = env)); "ok" }, error = function(e) e),
    warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") }))
  list(res = res, env = env, warn = warn)
}

cat("run context and bundle identity\n")
rd <- make_run()
r <- run_fig(area_script, rd, prefix_arg = "DS_BMLEH_Los1_CAPRI_run_5km_20261103")
check("area figure refuses a directory of another run", inherits(r$res, "error"))
r <- run_fig(income_script, make_run(run_id = "DS_BMLEH_Los1_CAPRI_run_5km_20261020"))
check("income figure refuses a bundle of another run", inherits(r$res, "error") && grepl("belongs to run", conditionMessage(r$res)))

cat("area reduction figure\n")
r <- run_fig(area_script, rd)
check("completes", identical(r$res, "ok"))
if (identical(r$res, "ok")) {
  cap <- r$env$caption_area
  check("caption numbers computed from the run (34 % grassland, 83 % cropland, +60 / +40 Tsd. ha, 60 %)",
        grepl("34 %igen Dauergrünlandanteil", cap, fixed = TRUE) && grepl("zu 83 % aus", cap, fixed = TRUE) &&
          grepl("mit +60 Tsd. ha 1,5-mal so viel", cap, fixed = TRUE) && grepl("(+40 Tsd. ha)", cap, fixed = TRUE) &&
          grepl("trägt somit 60 %", cap, fixed = TRUE))
  lim <- r$env$p_abs$scales$get_scales("y")$limits
  check("axis limits contain all bars", lim[1] <= min(r$env$df_plot$Abs_Change_kha) && lim[2] >= max(r$env$df_plot$Abs_Change_kha))
  check("figures written", file.exists(file.path(rd, "figures_final_report", "Flaechenrueckgang_nach_Nutzung_und_Gebietstyp.png")))
}
# restricted areas now lose less in absolute terms: the caption's statement no longer holds
lu_bad <- rbind(lu_rows("NoShockdefaulta", 660e3, 340e3, 415e3, 85e3),
                lu_rows("SO1_DEdefaulta", 650e3, 335e3, 340e3, 80e3),
                lu_rows("SO1_EU27defaulta", 655e3, 338e3, 380e3, 84e3))
r <- run_fig(area_script, make_run(lu = lu_bad))
check("stops when the caption's statement no longer holds", inherits(r$res, "error") && grepl("no longer supported", conditionMessage(r$res)))
r <- run_fig(area_script, make_run(lu = lu_bad), strict = FALSE)
check("warns instead with verify_report_strict = FALSE", identical(r$res, "ok") && any(grepl("no longer supported", r$warn)))

cat("income intensity figure\n")
rd2 <- make_run()
r <- run_fig(income_script, rd2)
check("completes", identical(r$res, "ok"))
if (identical(r$res, "ok")) {
  e <- r$env
  lim <- e$p_crop_all$scales$get_scales("y")$limits
  check("crop bars beyond the old fixed limit (300 EUR/ha) are inside the axis", max(e$df_crop_plot$Value_per_ha) > 220 &&
          lim[2] >= max(e$df_crop_plot$Value_per_ha))
  check("EU-27 sentence kept when only EU-27 livestock values are negative",
        grepl("Negative Werte (im EU-27 Szenario)", e$caption_lsu, fixed = TRUE))
}
r <- run_fig(income_script, make_run(lsu_profit_in = c(20, 18, 19), lsu_profit_out = c(100, 99, 98)))
check("EU-27 sentence dropped when no livestock value is negative",
      identical(r$res, "ok") && !grepl("Negative Werte", r$env$caption_lsu, fixed = TRUE))
r <- run_fig(income_script, make_run(lsu_profit_in = c(20, 18, 19), lsu_profit_out = c(100, 103, 98)))
check("stops when negative livestock values occur in the DE scenario instead",
      inherits(r$res, "error") && grepl("only in the EU-27 scenario", conditionMessage(r$res)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
