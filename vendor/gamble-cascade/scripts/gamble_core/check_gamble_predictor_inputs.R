#!/usr/bin/env Rscript
# =============================================================================
# check_gamble_predictor_inputs.R -- are the predictor prior's inputs present (and data, not LFS pointers)?
# =============================================================================
#   Rscript scripts/gamble_core/check_gamble_predictor_inputs.R [pipeline, default LAMASUS_GLOBIOM]
#
# Run before a long job (deploy/wkube/entrypoint.sh): the prior step comes hours after the start, so a
# missing predictor file would otherwise fail late. Checks, from the pipeline's config.R (gamble_predictor):
# the predictor object, its C.1 evidence and the design (exist, are data, SHA-256 as configured where one
# is), the crosswalk files, the input space, the vendored code manifest, and the master-mapping vintage the
# design was built on (it must sit next to the run's mapping: data/aux_files). Exits 1 with every problem.
# =============================================================================
suppressMessages(library(data.table))
a <- commandArgs(TRUE)
pipeline <- if (length(a)) a[1] else "LAMASUS_GLOBIOM"
source(file.path("pipelines", pipeline, "config.R"))
if (!identical(current_model_cfg$prior_source, "gamble_predictor")) { cat("prior_source is not gamble_predictor: nothing to check\n"); quit(status = 0) }
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
p <- current_model_cfg$gamble_predictor
bad <- character(0)
lfs_magic <- charToRaw("version https://git-lfs")
is_pointer <- function(f) { x <- readBin(f, "raw", length(lfs_magic)); length(x) == length(lfs_magic) && all(x == lfs_magic) }
need <- function(f, what, sha = NULL) {
  if (!nzchar(f) || !file.exists(f) || file.size(f) == 0) { bad <<- c(bad, sprintf("%s missing: %s", what, f)); return(invisible(FALSE)) }
  if (is_pointer(f)) { bad <<- c(bad, sprintf("%s is a Git LFS pointer, not data: %s", what, f)); return(invisible(FALSE)) }
  if (!is.null(sha) && nzchar(sha) && !identical(gp_sha256_file(f), tolower(sha)))
    bad <<- c(bad, sprintf("%s has another SHA-256 than configured: %s", what, f))
  invisible(TRUE)
}
need(p$path, "predictor object", p$sha256)
need(p$c1_evidence, "C.1 evidence (beta_rotated)")
ok_des <- need(p$design, "design", p$design_sha256)
for (f in c("re_groups.csv", "class_map.csv", "provenance.json")) need(file.path(p$crosswalk_dir, f), "crosswalk file")
if (nzchar(p$input_space_dir %||% "")) {
  need(file.path(p$input_space_dir, "input_space.parquet"), "input space", p$input_space_sha256)
  need(file.path(p$input_space_dir, "provenance.json"), "input space provenance")
}
need(file.path(p$code_dir, "MANIFEST.csv"), "vendored predictor code manifest")
th_path <- tryCatch(gp_thematic_mapping_path(p), error = function(e) { bad <<- c(bad, paste("legend table:", conditionMessage(e))); "" })
if (nzchar(th_path)) need(th_path, "thematic mapping (legend table)")
# the crosswalks must have been built from exactly this predictor, design and thematic mapping
pf <- file.path(p$crosswalk_dir, "provenance.json")
if (file.exists(pf) && !is_pointer(pf)) {
  pv <- jsonlite::fromJSON(pf)$inputs
  for (k in c("predictor", "design", "thematic_mapping")) {
    f <- switch(k, predictor = p$path, design = p$design, thematic_mapping = th_path)
    if (file.exists(f) && !is_pointer(f) && !identical(pv[[k]]$sha256, gp_sha256_file(f)))
      bad <- c(bad, sprintf("crosswalks %s were built from another %s than %s", p$crosswalk_dir, k, f))
  }
}
if (isTRUE(ok_des)) {
  gmf <- readRDS(p$design)$input_provenance$grid_mapping$file
  need(file.path("data", "aux_files", gmf), "the design's master-mapping vintage")
}
cat(sprintf("gamble_predictor inputs (%s): predictor %s, allow_c1_hard %s\n", pipeline, p$path, isTRUE(p$allow_c1_hard)))
if (length(bad)) { cat("ERROR:\n  ", paste(bad, collapse = "\n   "), "\n", sep = ""); quit(status = 1) }
cat("all present\n")
