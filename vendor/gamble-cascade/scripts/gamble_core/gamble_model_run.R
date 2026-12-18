#!/usr/bin/env Rscript
# =============================================================================
# gamble_model_run.R — run a PROJECT's GAMBLE model spec
# =============================================================================
# cascadinggamble owns the DATA and the SPEC; gamble-core owns the MODEL CODE.
# This is the single engine-facing entry point: it loads
# scripts/<PROJECT>/gamble_model/spec.R, applies that spec's environment, and delegates to
# scripts/run_prior_nested_cut.R. No project duplicates orchestration logic -- a project
# contributes a SPEC, not a pipeline.
#
#   Rscript scripts/gamble_model_run.R --project BIOCLIMA_CAPRI [--smoke] [--from-scratch]
#   Rscript scripts/BIOCLIMA_CAPRI/gamble_model/run.R --smoke        # equivalent
#
# Any flag not consumed here is forwarded verbatim to run_prior_nested_cut.R, and any NCUT_*/
# DRIVER_* variable ALREADY set in the calling environment WINS over the spec, so a one-off
# override needs no file edit:
#
#   NCUT_NITER=800 Rscript scripts/gamble_model_run.R --project AGMIP
# See scripts/gamble_model_README.md for the full convention.
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
has  <- function(f) f %in% args
getarg <- function(f, d = NULL) { i <- match(f, args); if (is.na(i)) d else args[i + 1] }

ROOT <- Sys.getenv("CASCADING_HOME", ".")
if (!file.exists(file.path(ROOT, "scripts", "run_prior_nested_cut.R")))
  stop("run from the cascadinggamble repo root (or set CASCADING_HOME): ",
       "scripts/run_prior_nested_cut.R not found under '", ROOT, "'")

PROJECT <- getarg("--project", Sys.getenv("GAMBLE_PROJECT", ""))
if (!nzchar(PROJECT)) {
  # .../scripts/<PROJECT>/gamble_model/spec.R -> the PROJECT is two levels up, not one
  avail <- basename(dirname(dirname(Sys.glob(file.path(ROOT, "scripts", "*", "gamble_model", "spec.R")))))
  stop("--project is required. Available: ", if (length(avail)) paste(avail, collapse=", ") else "(none defined yet)")
}
# Since the monorepo reorganisation the project folders are pipelines/<PROJECT>/ (scripts/<PROJECT>/ is the old layout)
spec_file <- Filter(file.exists, file.path(ROOT, c("pipelines", "scripts"), PROJECT, "gamble_model", "spec.R"))[1]
if (is.na(spec_file)) stop("no spec for project '", PROJECT, "' under pipelines/ or scripts/")

spec <- source(spec_file, local = new.env())$value
if (is.null(spec$branch)) stop(spec_file, ": spec must define $branch")
env <- if (is.null(spec$env)) character(0) else unlist(spec$env)

# PROJECT SPEC (pipelines/<PROJECT>/project_spec.yaml, 2026-11-26) declares the legend column, the estimation
# input space and the RE group. Those become the defaults here; a spec.R that sets one of them DIFFERENTLY is
# a contradiction and stops the run (no silent winner). TBD values are skipped with a note, never invented.
ps_file <- file.path(ROOT, "pipelines", PROJECT, "project_spec.yaml")
if (file.exists(ps_file)) {
  source(file.path(ROOT, "scripts/core/legend_table.R")); source(file.path(ROOT, "scripts/core/project_spec.R"))
  ps <- read_project_spec(PROJECT, root = ROOT)
  from_ps <- c(NCUT_CLASS_COLS = "legend.column", NCUT_PIXEL_RES = "estimation.pixel_res_km",
               NCUT_PIXEL_INTERSECT = "estimation.intersect", DRIVER_RE_GROUP_COL = "re_group",
               # mapping vintage + declared row exclusions (2026-11-27b); optional fields, skipped when absent
               DRIVER_GRID_MAPPING = "grid_mapping", DRIVER_EXCLUDE_INTERSECT_VALUES = "estimation.exclude_intersect",
               DRIVER_REQUIRE_TRUE = "estimation.require_true")
  optional <- c("DRIVER_GRID_MAPPING", "DRIVER_EXCLUDE_INTERSECT_VALUES", "DRIVER_REQUIRE_TRUE")
  for (ev in names(from_ps)) {
    v <- tryCatch(paste(as.character(spec_get(ps, from_ps[[ev]])), collapse = ","), error = function(e) NA_character_)
    if (is.na(v)) { if (!ev %in% optional) cat(sprintf("  project spec: %s is TBD -- %s left to the existing default\n", from_ps[[ev]], ev)); next }
    if (ev %in% names(env) && !identical(env[[ev]], v))
      stop(sprintf("%s sets %s=%s but %s declares %s=%s -- fix one of them", spec_file, ev, env[[ev]], ps_file, from_ps[[ev]], v))
    env[[ev]] <- v
  }
  cat(sprintf("project spec: %s\n", ps_file))
}

# Caller-set variables WIN. A spec records the project's intended configuration; it must never
# silently overwrite an override the operator typed on the command line.
preset <- names(env)[nzchar(Sys.getenv(names(env)))]
env    <- env[setdiff(names(env), preset)]

cat(sprintf("\n%s\nGAMBLE model | project %s | branch %s\n%s\n", strrep("=",70), PROJECT, spec$branch, strrep("=",70)))
if (!is.null(spec$notes)) cat(sprintf("%s\n", paste(strwrap(spec$notes, 68), collapse="\n")))
if (length(env)) { cat("\nspec environment:\n")
  for (n in sort(names(env))) cat(sprintf("  %-26s %s\n", n, env[[n]])) }
if (length(preset)) cat(sprintf("\noverridden by the caller (kept): %s\n", paste(preset, collapse=", ")))

if (length(env)) do.call(Sys.setenv, as.list(env))
fwd <- setdiff(args, c("--project", PROJECT))
cmd <- c(file.path(ROOT, "scripts", "run_prior_nested_cut.R"), "--branch", spec$branch, fwd)
cat(sprintf("\n-> Rscript %s\n\n", paste(cmd, collapse=" ")))
q <- system2("Rscript", cmd)
quit(save = "no", status = if (is.null(q) || is.na(q)) 1L else as.integer(q))
