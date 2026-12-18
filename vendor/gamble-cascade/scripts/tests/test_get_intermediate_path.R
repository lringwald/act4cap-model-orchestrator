# Tests for get_intermediate_path() / current_run_intermediate_exists() in scripts/core/aux_codes.R
#
# The resolver must prefer the current run's own file, reuse an earlier run's file
# only when allowed (logged and recorded), never pick a later run's file, refuse
# ambiguous .qs/.rds pairs, and use the lookup without the pipeline name only on
# request.
#
# Run from the repository root: Rscript scripts/tests/test_get_intermediate_path.R

suppressPackageStartupMessages({ library(data.table); library(cli) })
repo <- normalizePath(".")

# Function definitions only (sourcing aux_codes.R whole needs the engine)
for (e in parse(file.path(repo, "scripts/core/aux_codes.R"))) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function")))
    eval(e, globalenv())
}

pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}
err <- function(expr) tryCatch({ force(expr); NULL }, error = function(e) conditionMessage(e))

setup <- function(cfg = list()) {
  base <- tempfile("gip_"); tmp <- file.path(base, "temp"); dir.create(tmp, recursive = TRUE)
  out <- file.path(base, "outputs", "DS_BMLEH_Los1_CAPRI_run_5km_20261104"); dir.create(out, recursive = TRUE)
  assign("model_name", "BMLEH_Los1_CAPRI", envir = globalenv())
  assign("run_basename", "BMLEH_Los1_CAPRI_run", envir = globalenv())
  assign("RUN_DATE", "20261104", envir = globalenv())
  assign("output_prefix", "DS_BMLEH_Los1_CAPRI_run_5km_20261104", envir = globalenv())
  assign("paths", list(temp = tmp, output_dir = out), envir = globalenv())
  assign("current_model_cfg", cfg, envir = globalenv())
  if (exists(".intermediate_resolutions", envir = globalenv())) rm(".intermediate_resolutions", envir = globalenv())
  list(tmp = tmp, out = out)
}
touch <- function(dir, name) { f <- file.path(dir, name); writeLines("x", f); invisible(f) }
nm <- function(prefix, date, ext = "qs", pipeline = "_BMLEH_Los1_CAPRI") sprintf("%s%s_BMLEH_Los1_CAPRI_run_%s.%s", prefix, pipeline, date, ext)

cat("current run first\n")
d <- setup()
touch(d$tmp, nm("start_map", "20261020")); cur <- touch(d$tmp, nm("start_map", "20261104")); touch(d$tmp, nm("start_map", "20261110"))
check("returns the current run's file, not the newest one", identical(get_intermediate_path("start_map"), cur))
check("current-run resolution recorded without a reuse flag", .intermediate_resolutions[prefix == "start_map", source] == "current_run")
check("current_run_intermediate_exists() is TRUE", current_run_intermediate_exists("start_map"))
check("current_run_intermediate_exists() is FALSE for a prefix this run did not write", !current_run_intermediate_exists("other_prefix"))

cat("reuse of earlier runs\n")
d <- setup()
touch(d$tmp, nm("targets", "20261020")); older <- touch(d$tmp, nm("targets", "20261101")); touch(d$tmp, nm("targets", "20261110"))
msg <- capture.output(p <- get_intermediate_path("targets"), type = "message")
check("reuses the newest earlier run, never a later one", identical(p, older))
check("reuse is announced", any(grepl("Reusing intermediate 'targets' from run date 20261101", msg)))
res_csv <- file.path(d$out, "DS_BMLEH_Los1_CAPRI_run_5km_20261104_intermediate_resolutions.csv")
check("reuse recorded in <run>_intermediate_resolutions.csv",
      file.exists(res_csv) && fread(res_csv)[prefix == "targets", source] == "earlier_run")
msg2 <- capture.output(get_intermediate_path("targets"), type = "message")
check("announced once per prefix and file", length(msg2) == 0)

d <- setup(); touch(d$tmp, nm("late", "20261110"))
e <- err(get_intermediate_path("late"))
check("stops when only later runs have the file", !is.null(e) && grepl("only later runs", e))

d <- setup(list(intermediate_reuse = FALSE)); touch(d$tmp, nm("strict", "20261101"))
e <- err(get_intermediate_path("strict"))
check("intermediate_reuse = FALSE stops instead of reusing", !is.null(e) && grepl("not written by this run", e))

cat("ambiguous formats\n")
d <- setup(); touch(d$tmp, nm("both", "20261104", "qs")); touch(d$tmp, nm("both", "20261104", "rds"))
e <- err(get_intermediate_path("both"))
check("stops when .qs and .rds exist for the run date", !is.null(e) && grepl("both .qs and .rds", e))
d <- setup(); touch(d$tmp, nm("both_old", "20261101", "qs")); touch(d$tmp, nm("both_old", "20261101", "rds"))
e <- err(get_intermediate_path("both_old"))
check("stops when .qs and .rds exist for the reused date (old code picked .rds)", !is.null(e) && grepl("both .qs and .rds", e))
d <- setup(); rds_cur <- touch(d$tmp, nm("rds_only", "20261104", "rds"))
check("accepts the run's own .rds file", identical(get_intermediate_path("rds_only"), rds_cur))

cat("lookup without the pipeline name\n")
d <- setup(); legacy <- touch(d$tmp, nm("legacy", "20261101", pipeline = ""))
e <- err(get_intermediate_path("legacy"))
check("not used by default", !is.null(e) && grepl("No intermediate file found", e))
d <- setup(list(intermediate_unnamed_fallback = TRUE)); legacy <- touch(d$tmp, nm("legacy", "20261101", pipeline = ""))
invisible(capture.output(p <- get_intermediate_path("legacy"), type = "message"))
check("used and labelled when intermediate_unnamed_fallback = TRUE",
      identical(p, legacy) && .intermediate_resolutions[prefix == "legacy", source] == "earlier_run_unnamed")

cat("naming consistency\n")
d <- setup()
check("intermediate_file_name() matches what the resolver looks for",
      identical(basename(intermediate_file_name("x")), nm("x", "20261104")))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
