# Regression test: process_policy_aggregates.R must aggregate exactly one run.
#
# The shared temp folder is seeded with the current run's intermediates PLUS a stale
# run of the same pipeline and a file of another pipeline with the same prefix. Before
# the fix, all of them were globbed and summed (totals x3). The test checks that the
# national totals equal the current run's inputs, and that the guards stop on bad input.
#
# Run from the repository root: Rscript scripts/tests/test_policy_aggregates_no_double_counting.R

suppressPackageStartupMessages({ library(data.table); library(cli) })
repo <- normalizePath(".")
script <- file.path(repo, "pipelines/BMLEH_Los1_CAPRI/process_policy_aggregates.R")
stopifnot(file.exists(script))

# qs2 stand-in when the package is not installed (test environments only)
if (!requireNamespace("qs2", quietly = TRUE)) {
  lib <- file.path(tempdir(), "stublib"); pkg <- file.path(tempdir(), "qs2")
  dir.create(file.path(pkg, "R"), recursive = TRUE, showWarnings = FALSE); dir.create(lib, showWarnings = FALSE)
  writeLines(c("Package: qs2", "Version: 0.0.0", "Title: stub", "Description: stub.", "License: MIT",
               "Author: test", "Maintainer: test <t@t.t>"), file.path(pkg, "DESCRIPTION"))
  writeLines("export(qs_save, qs_read)", file.path(pkg, "NAMESPACE"))
  writeLines(c("qs_save <- function(object, file, ...) saveRDS(object, file)",
               "qs_read <- function(file, ...) readRDS(file)"), file.path(pkg, "R", "qs.R"))
  invisible(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(pkg)),
                    stdout = FALSE, stderr = FALSE))
  .libPaths(c(lib, .libPaths()))
}
stopifnot(requireNamespace("qs2", quietly = TRUE))

# Load only the function definitions from aux_codes.R (sourcing it whole needs the engine)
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
expect_error <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "error")

# ------------------------------------------------------------------ sandbox
make_sandbox <- function() {
  sb <- file.path(tempfile("polagg_")); dir.create(sb)
  mdir <- file.path(sb, "data/BMLEH_Los1_CAPRI/policy_masks"); dir.create(mdir, recursive = TRUE)
  ids <- sprintf("K%03d", 1:50)                                   # 2 x 25 one-km cells
  saveRDS(data.table(INSPIRE_Europe_buffer_1kmID = ids, N2K_share = rep(c(1, 0), each = 25)), file.path(mdir, "N2K.rds"))
  saveRDS(data.table(INSPIRE_Europe_buffer_1kmID = ids[1:5], LFELOB5A = "33", LFA_coverage_km2 = 1), file.path(mdir, "LFA_1km_coverage.rds"))
  saveRDS(data.table(INSPIRE_Europe_buffer_1kmID = ids[26:30], nitrate_area_km2 = 1), file.path(mdir, "Nitratbelastete_Gebiete_DE_1km.rds"))
  dir.create(file.path(sb, "temp")); dir.create(file.path(sb, "gw"))
  list(dir = sb, ids = ids)
}

econ <- function(scen, rev) data.table(ns = c("E1_DE111", "E2_DE112"), scenario = scen, year = 2030L,
                                       lu = "Cropland_x", Revenue_EUR = rev, Profit_EUR = c(-5, 10))
lsu <- function(scen) data.table(ns = c("E1_DE111", "E2_DE112"), scenario = scen, year = 2030L,
                                 Revenue_EUR = c(1, 2), Profit_EUR = c(0.5, 1))

run_script <- function(sb, run_date = "20261104", scenarios = c("BASE", "S1"), extra = NULL) {
  env <- new.env(parent = globalenv())
  load_defs(file.path(repo, "scripts/core/aux_codes.R"), env)
  load_defs(file.path(repo, "pipelines/BMLEH_Los1_CAPRI/report_objects.R"), env)
  run_basename <- "BMLEH_Los1_CAPRI_run"
  output_prefix <- paste0("DS_", run_basename, "_5km_", run_date)
  out <- file.path(sb$dir, "outputs", output_prefix); dir.create(out, recursive = TRUE, showWarnings = FALSE)
  assign_all <- list(
    model_name = "BMLEH_Los1_CAPRI", run_basename = run_basename, RUN_DATE = run_date,
    output_prefix = output_prefix, active_scenarios = scenarios, baseline_scen = "BASE", target_eval_year = 2030L,
    paths = list(temp = file.path(sb$dir, "temp"), output_dir = out), out_dir = out,
    mappings = list(mapping_grid = data.table(ns = rep(c("E1", "E2"), each = 25), INSPIRE_Europe_buffer_1kmID = sb$ids)))
  for (n in names(assign_all)) assign(n, assign_all[[n]], envir = globalenv())
  if (!is.null(extra)) extra()
  old <- setwd(sb$dir); on.exit(setwd(old))
  Sys.setenv(GRIDWORK_DIR = file.path(sb$dir, "gw"))
  quiet <- capture.output(res <- tryCatch({ sys.source(script, envir = env); "ok" }, error = function(e) e), type = "message")
  list(res = res, out = out, log = quiet)
}

# Seed: current run (20261104), stale run (20261020), other pipeline (LAMASUS_GLOBIOM)
seed <- function(sb) {
  tmp <- file.path(sb$dir, "temp")
  for (s in c("BASE", "S1")) {
    rev <- if (s == "BASE") c(100, 200) else c(110, 190)
    saveRDS(econ(s, rev), file.path(tmp, sprintf("production_downscaled_%s_BMLEH_Los1_CAPRI_BMLEH_Los1_CAPRI_run_20261104.qs", s)))
    saveRDS(econ(s, rev), file.path(tmp, sprintf("production_downscaled_%s_BMLEH_Los1_CAPRI_BMLEH_Los1_CAPRI_run_20261020.qs", s)))
    saveRDS(econ(s, rev), file.path(tmp, sprintf("production_downscaled_%s_LAMASUS_GLOBIOM_LAMASUS_run_20261104.qs", s)))
    saveRDS(lsu(s), file.path(tmp, sprintf("lsu_production_downscaled_%s_BMLEH_Los1_CAPRI_BMLEH_Los1_CAPRI_run_20261104.qs", s)))
    saveRDS(lsu(s), file.path(tmp, sprintf("lsu_production_downscaled_%s_BMLEH_Los1_CAPRI_BMLEH_Los1_CAPRI_run_20261020.qs", s)))
  }
}

cat("process_policy_aggregates.R: one run only\n")
sb <- make_sandbox(); seed(sb)
r <- run_script(sb)
check("script completes with stale and foreign files in the shared temp folder", identical(r$res, "ok"))
if (identical(r$res, "ok")) {
  res <- fread(file.path(r$out, "policy_aggregate_indicators.csv"))
  tot <- res[Policy_Mask == "Any_Policy" & Indicator == "Total_Revenue", .(v = sum(Absolute_Value)), by = scenario]
  # current run only: crop 300 + LSU 3 = 303 for both scenarios (not 3 x crop + 2 x LSU = 906)
  check("BASE revenue equals the current run's inputs (303)", isTRUE(all.equal(tot[scenario == "BASE", v], 303)))
  check("S1 revenue equals the current run's inputs (303)", isTRUE(all.equal(tot[scenario == "S1", v], 303)))
  prof <- res[Policy_Mask == "Any_Policy" & Indicator == "Total_Profit" & scenario == "BASE", sum(Absolute_Value)]
  check("negative contributions do not trip the control (profit 6.5)", isTRUE(all.equal(prof, 6.5)))
}

cat("resolver and guards\n")
sb2 <- make_sandbox(); seed(sb2)
r2 <- run_script(sb2, scenarios = c("BASE", "S1", "S2"))
check("stops when a scenario of the run has no input", inherits(r2$res, "error") && grepl("S2", conditionMessage(r2$res)))

sb3 <- make_sandbox(); seed(sb3)
unlink(list.files(file.path(sb3$dir, "temp"), pattern = "^production_downscaled_S1_BMLEH.*20261104", full.names = TRUE))
r3 <- run_script(sb3, extra = function() {
  out <- file.path(sb3$dir, "outputs", "DS_BMLEH_Los1_CAPRI_run_5km_20261104")
  fwrite(econ("S1", c(110, 190)), file.path(out, "production_downscaled_S1.csv"))
})
check("falls back to the run's own CSV for a missing .qs and still aggregates once", identical(r3$res, "ok") &&
        isTRUE(all.equal(fread(file.path(r3$out, "policy_aggregate_indicators.csv"))[Policy_Mask == "Any_Policy" & Indicator == "Total_Revenue" & scenario == "S1", sum(Absolute_Value)], 303)))
check("the CSV fallback is logged", any(grepl("read from the run output CSV", r3$log)))

sb4 <- make_sandbox(); seed(sb4)
r4 <- run_script(sb4, extra = function() rm("RUN_DATE", envir = globalenv()))
check("stops without an explicit run context", inherits(r4$res, "error") && grepl("RUN_DATE", conditionMessage(r4$res)))

env <- new.env(); load_defs(file.path(repo, "scripts/core/aux_codes.R"), env)
dup <- data.table(ns = c("a", "a", "b"), scenario = "S", v = 1)
check("assert_unique_keys stops on duplicated keys", expect_error(env$assert_unique_keys(dup, c("ns", "scenario"))))
check("assert_unique_keys passes unique keys", isTRUE(env$assert_unique_keys(dup[2:3], c("ns", "scenario"))))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
