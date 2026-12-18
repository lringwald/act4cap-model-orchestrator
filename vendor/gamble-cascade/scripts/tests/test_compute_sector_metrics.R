# Regression test: pipelines/BMLEH_Los1_CAPRI/compute_sector_metrics.R reads one run only.
#
# The shared temp folder holds the current run's intermediates plus a stale run and a
# same-day file of another pipeline whose name sorts first (the old `[1]` lookup took
# it). The bundle must equal the current run's inputs, carry its run ID and evaluation
# year, and the script must stop on a missing scenario, a missing evaluation year, or
# a directory of another run.
#
# Synthetic data, test only. arrow and qs2 are replaced by stand-ins when not installed.
# Run from the repository root: Rscript scripts/tests/test_compute_sector_metrics.R

suppressPackageStartupMessages({ library(data.table); library(cli); library(dplyr) })
repo <- normalizePath(".")
script <- file.path(repo, "pipelines/BMLEH_Los1_CAPRI/compute_sector_metrics.R")

stub_pkg <- function(name, exports, body) {
  lib <- file.path(tempdir(), "stublib"); pkg <- file.path(tempdir(), name)
  dir.create(file.path(pkg, "R"), recursive = TRUE, showWarnings = FALSE); dir.create(lib, showWarnings = FALSE)
  writeLines(c(paste0("Package: ", name), "Version: 0.0.0", "Title: stub", "Description: stub.", "License: MIT",
               "Author: test", "Maintainer: test <t@t.t>"), file.path(pkg, "DESCRIPTION"))
  writeLines(paste0("export(", paste(exports, collapse = ", "), ")"), file.path(pkg, "NAMESPACE"))
  writeLines(body, file.path(pkg, "R", "stub.R"))
  invisible(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(pkg)),
                    stdout = FALSE, stderr = FALSE))
  .libPaths(unique(c(lib, .libPaths())))
}
if (!requireNamespace("qs2", quietly = TRUE))
  stub_pkg("qs2", c("qs_save", "qs_read"), c("qs_save <- function(object, file, ...) saveRDS(object, file)",
                                              "qs_read <- function(file, ...) readRDS(file)"))
# arrow stand-in (only when arrow is not installed): "parquet" files are written and
# read as CSV, which covers what the test and compute_sector_metrics.R use
if (!requireNamespace("arrow", quietly = TRUE))
  stub_pkg("arrow", c("open_dataset", "read_parquet", "write_parquet"),
           c("open_dataset <- function(path, ...) utils::read.csv(path, stringsAsFactors = FALSE)",
             "read_parquet <- function(path, ...) utils::read.csv(path, stringsAsFactors = FALSE)",
             "write_parquet <- function(x, sink, ...) { utils::write.csv(x, sink, row.names = FALSE); invisible(x) }"))
stopifnot(requireNamespace("qs2", quietly = TRUE), requireNamespace("arrow", quietly = TRUE))

load_defs <- function(path, env) {
  for (e in parse(path)) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function")))
      eval(e, env)
  }
}
pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}

scens <- c("NoShockdefaulta", "SO1_DEdefaulta", "SO1_EU27defaulta")
prefix <- "DS_BMLEH_Los1_CAPRI_run_5km_20261104"
run_name <- function(kind, sc, model, date) sprintf("%s_%s_%s_%s_run_%s.qs", kind, sc, model, model, date)

make_sandbox <- function(drop_scenario = NULL) {
  sb <- tempfile("sm_"); dir.create(sb)
  mdir <- file.path(sb, "data/BMLEH_Los1_CAPRI/policy_masks"); dir.create(mdir, recursive = TRUE)
  ids <- sprintf("K%03d", 1:50)                     # E1: 25 cells fully in N2K, E2: 25 cells outside
  saveRDS(data.table(INSPIRE_Europe_buffer_1kmID = ids, N2K_share = rep(c(1, 0), each = 25)), file.path(mdir, "N2K.rds"))
  saveRDS(data.table(INSPIRE_Europe_buffer_1kmID = character(), LFELOB5A = character(), LFA_coverage_km2 = numeric()),
          file.path(mdir, "LFA_1km_coverage.rds"))
  saveRDS(data.table(INSPIRE_Europe_buffer_1kmID = character(), nitrate_area_km2 = numeric()),
          file.path(mdir, "Nitratbelastete_Gebiete_DE_1km.rds"))
  aux <- file.path(sb, "data/aux_files"); dir.create(aux, recursive = TRUE)
  arrow::write_parquet(data.table(INSPIRE_Europe_buffer_1kmID = ids, EEA_5kmID = rep(c("E1", "E2"), each = 25), NUTS0 = "DE",
                                  NUTS3 = rep(c("DE111", "DE112"), each = 25)),
                       file.path(aux, "one_kmID_master_mapping_test.parquet"))
  tmp <- file.path(sb, "temp"); dir.create(tmp)
  out <- file.path(sb, "outputs", prefix); dir.create(out, recursive = TRUE)
  for (sc in setdiff(scens, drop_scenario)) {
    econ <- function(p) data.table(ns = c("E1_DE111", "E2_DE112"), year = c(2025L, 2025L), lu = "Cropland_x",
                                   Gross_Margin_EUR = 2 * p, Profit_EUR = p, Tenant_Margin_EUR = p / 2, total_subsidy_eur = p / 4)
    lsu <- function(p) cbind(econ(p)[, !"lu"], lsu_heads = c(1000, 500))
    saveRDS(econ(c(100e6, 50e6)), file.path(tmp, run_name("production_downscaled", sc, "BMLEH_Los1_CAPRI", "20261104")))
    saveRDS(lsu(c(10e6, 5e6)), file.path(tmp, run_name("lsu_production_downscaled", sc, "BMLEH_Los1_CAPRI", "20261104")))
    # stale run and same-day file of another pipeline (sorts before BMLEH)
    saveRDS(econ(c(777e6, 777e6)), file.path(tmp, run_name("production_downscaled", sc, "BMLEH_Los1_CAPRI", "20261020")))
    saveRDS(econ(c(999e6, 999e6)), file.path(tmp, run_name("production_downscaled", sc, "AGMIP", "20261104")))
    saveRDS(lsu(c(999e6, 999e6)), file.path(tmp, run_name("lsu_production_downscaled", sc, "AGMIP", "20261104")))
    fwrite(data.table(ns = rep(c("E1_DE111", "E2_DE112"), 2), year = rep(c(2025L, 2030L), each = 2),
                      lu = "Cropland_x", value = c(20, 10, 5, 5)),
           file.path(out, paste0(prefix, "_lu_", sc, ".csv")))
  }
  list(dir = sb, tmp = tmp, out = out)
}

run_metrics <- function(sb, cfg = list(report_eval_year = 2025, grid_mapping_file = "one_kmID_master_mapping_test.parquet"), prefix_arg = prefix, script_path = script) {
  env <- new.env(parent = globalenv())
  load_defs(file.path(repo, "scripts/core/aux_codes.R"), env)
  load_defs(file.path(repo, "scripts/core/grid_mapping.R"), env)
  load_defs(file.path(repo, "pipelines/BMLEH_Los1_CAPRI/report_objects.R"), env)
  vals <- list(model_name = "BMLEH_Los1_CAPRI", run_basename = "BMLEH_Los1_CAPRI_run", RUN_DATE = "20261104",
               output_prefix = prefix_arg, paths = list(temp = sb$tmp, output_dir = sb$out), current_model_cfg = cfg)
  for (n in names(vals)) assign(n, vals[[n]], envir = globalenv())
  old <- setwd(sb$dir); on.exit(setwd(old))
  Sys.setenv(GRIDWORK_DIR = file.path(sb$dir, "none"))
  log <- capture.output(res <- tryCatch({ sys.source(script_path, envir = env); "ok" }, error = function(e) e), type = "message")
  list(res = res, out = sb$out)
}

cat("one run only\n")
sb <- make_sandbox()
r <- run_metrics(sb)
check("script completes with stale and foreign files in the temp folder", identical(r$res, "ok"))
if (identical(r$res, "ok")) {
  b <- readRDS(file.path(sb$out, "sector_metrics_data.rds"))
  crop <- b$crop[scenario == "NoShockdefaulta"]
  check("crop profit equals the current run's inputs (in 100, out 50 Mio. EUR)",
        isTRUE(all.equal(c(crop$Profit_In_Mio, crop$Profit_Out_Mio), c(100, 50))))
  lsu <- b$lsu[scenario == "NoShockdefaulta"]
  check("LSU profit equals the current run's inputs (in 10, out 5 Mio. EUR)",
        isTRUE(all.equal(c(lsu$Profit_In_Mio, lsu$Profit_Out_Mio), c(10, 5))))
  lu <- b$lu[scenario == "NoShockdefaulta"]
  check("land use of the evaluation year only (2025: in 2000 ha, out 1000 ha)",
        isTRUE(all.equal(c(lu$Cropland_In_ha, lu$Cropland_Out_ha), c(2000, 1000))))
  check("bundle carries the run ID and evaluation year", identical(b$run_id, prefix) && identical(b$eval_year, 2025L))
  check("bundle lists its inputs, all from the current run",
        nrow(b$inputs) == 6 && all(grepl("BMLEH_Los1_CAPRI_BMLEH_Los1_CAPRI_run_20261104", b$inputs$path)))
}

cat("guards\n")
r2 <- run_metrics(make_sandbox(drop_scenario = "SO1_EU27defaulta"))
check("stops when a scenario has no input", inherits(r2$res, "error") && grepl("SO1_EU27defaulta", conditionMessage(r2$res)))
r3 <- run_metrics(make_sandbox(), cfg = list())
check("stops without an evaluation year", inherits(r3$res, "error") && grepl("report_eval_year", conditionMessage(r3$res)))
r4 <- run_metrics(make_sandbox(), prefix_arg = "DS_BMLEH_Los1_CAPRI_run_5km_20261103")
check("refuses a directory that belongs to another run", inherits(r4$res, "error") && grepl("is not the directory of run", conditionMessage(r4$res)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
