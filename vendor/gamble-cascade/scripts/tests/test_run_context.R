# Tests for scripts/core/run_context.R: engine loading, run-date resolution, run manifest.
# Needs a cascade-core checkout (external/cascade-core or ../cascade-core) for the engine checks.
# Run from the repository root: Rscript scripts/tests/test_run_context.R

suppressPackageStartupMessages({ library(data.table); library(cli) })
repo <- normalizePath(".")
source(file.path(repo, "scripts/core/run_context.R"))

pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}
err <- function(expr) tryCatch({ force(expr); NULL }, error = function(e) conditionMessage(e))
cfg <- function(...) list(...)

cat("run date\n")
lock_dir <- tempfile("lock_"); dir.create(lock_dir); lf <- file.path(lock_dir, ".run_session_X_5km.rds")
check("declared OVERRIDE_DATE wins", identical(resolve_run_date(lf, cfg(run_date = "20260101"), declared = "20261105")$run_date, "20261105"))
check("config run_date next", identical(resolve_run_date(lf, cfg(run_date = "20260101"))$source, "config.R run_date"))
saveRDS(list(run_date = "20261101", updated_at = Sys.time() - 2 * 86400), lf)
r <- resolve_run_date(lf, cfg())
check("session lockfile within the resume window is resumed", identical(r$run_date, "20261101") && grepl("session lockfile", r$source))
saveRDS(list(run_date = "20261001", updated_at = Sys.time() - 30 * 86400), lf)
check("an old lockfile starts a new run (default 5 days)", identical(resolve_run_date(lf, cfg())$run_date, format(Sys.Date(), "%Y%m%d")))
check("run_resume_days = Inf resumes at any age", identical(resolve_run_date(lf, cfg(run_resume_days = Inf))$run_date, "20261001"))
check("run_date_policy = \"new\" ignores the lockfile", grepl("new run", resolve_run_date(lf, cfg(run_date_policy = "new", run_resume_days = Inf))$source))
check("an invalid run date stops", !is.null(err(resolve_run_date(lf, cfg(run_date = "2026-11-05")))))
out_dirs <- file.path(tempfile("od_"), c("DS_X_run_5km_20261104")); dir.create(out_dirs, recursive = TRUE)
check("a recent output directory is no longer used to guess the date",
      identical(resolve_run_date(file.path(lock_dir, "none.rds"), cfg())$run_date, format(Sys.Date(), "%Y%m%d")))

cat("engine\n")
eng <- c(file.path(repo, "external/cascade-core"), file.path(dirname(repo), "cascade-core"))
eng <- eng[file.exists(file.path(eng, "DESCRIPTION"))][1]
sandbox <- tempfile("sb_"); dir.create(sandbox)
old <- setwd(sandbox)
Sys.unsetenv("CASCADE_CORE_PATH")
check("stops when the submodule is missing and no CASCADE_CORE_PATH is set",
      grepl("not found", err(ensure_cascade_engine())) && !exists(".CASCADE_ENGINE", envir = .GlobalEnv))
setwd(old)
if (is.na(eng)) {
  cat("  SKIP engine load checks: no cascade-core checkout\n")
} else {
  Sys.setenv(CASCADE_CORE_PATH = eng)
  msg1 <- capture.output(w1 <- tryCatch(ensure_cascade_engine(), warning = function(w) { suppressWarnings(ensure_cascade_engine()) }), type = "message")
  e <- get(".CASCADE_ENGINE", envir = .GlobalEnv)
  check("loads from CASCADE_CORE_PATH and records path, source, version and commit",
        identical(e$source, "CASCADE_CORE_PATH") && nzchar(e$version) && !is.na(e$commit) && exists("solve_gross_transitions", mode = "function"))
  msg2 <- capture.output(ensure_cascade_engine(), type = "message")
  check("a second call does not reload", length(msg2) == 0)
  Sys.unsetenv("CASCADE_CORE_PATH")
}

cat("run manifest\n")
run_dir <- file.path(tempfile("run_"), "DS_TEST_run_5km_20261105"); dir.create(run_dir, recursive = TRUE)
assign("output_prefix", basename(run_dir), envir = .GlobalEnv)
assign("paths", list(output_dir = run_dir, temp = lock_dir), envir = .GlobalEnv)
assign("RUN_DATE", "20261105", envir = .GlobalEnv); assign("model_name", "TEST", envir = .GlobalEnv)
assign("current_model_cfg", list(a = 1), envir = .GlobalEnv)
Sys.setenv(GAMBLE_HOME = file.path(dirname(repo), "gamble-core"))
init_run_manifest("OVERRIDE_DATE (declared before the orchestrator)")
record_run_manifest("prior_betas", list(segment = "prior_2026"))
finalize_run_manifest("test")
f <- file.path(run_dir, "DS_TEST_run_5km_20261105_run_manifest.json")
check("manifest written to <output_prefix>_run_manifest.json", file.exists(f))
if (file.exists(f) && requireNamespace("jsonlite", quietly = TRUE)) {
  m <- jsonlite::fromJSON(f)
  check("records the run date and its source", identical(m$run$run_date, "20261105") && grepl("OVERRIDE_DATE", m$run$run_date_source))
  check("records the pipeline commit and the submodule pins",
        grepl("^[0-9a-f]{40}$", m$pipeline_code$commit) && grepl("^[0-9a-f]{40}$", m$submodule_pins$`external/cascade-core`))
  check("records the engine when loaded", is.na(eng) || identical(m$engine_cascade_core$source, "CASCADE_CORE_PATH"))
  check("records other fields, environment, package versions and end", identical(m$prior_betas$segment, "prior_2026") &&
          !is.null(m$environment$GAMBLE_HOME) && !is.null(m$packages$data.table) && identical(m$finished$stage, "test"))
}

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
