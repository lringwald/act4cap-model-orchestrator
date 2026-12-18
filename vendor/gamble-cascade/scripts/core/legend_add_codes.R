#!/usr/bin/env Rscript
# =============================================================================
# scripts/core/legend_add_codes.R — add land-use codes to the canonical LUM legend table
#
#   Rscript scripts/core/legend_add_codes.R <legend.csv> [<base.csv>]
#
# The canonical legend table is data/aux_files/LUM_thematic_mapping_<date>.csv (vintaged since 2026-12-02; one row per LUM code,
# one column per model legend). Values in it are never edited by hand (data-integrity rulebook P2): a
# new code is added here, by copying every legend label from a DONOR code with the same meaning, with
# explicit per-column overrides, a dated backup, and an assertion that no existing row or column changes.
#
# <base.csv> (optional): start from this table instead of <legend.csv> -- used once, 2026-11-26, to make
# the canonical table the curated 14-column superset (gamble-core aux_files/LUM_Code_to_macro_model_mapping.csv,
# whose shared columns are identical to the previous canonical file) before adding codes.
#
# ADDITIONS (declared; extend this table, never edit the CSV):
#   32 "Other land cover" -- new in the iBIOM LUM 100 m maps (2026-11-26 vintage; 0.26 km2 inside the
#      1 km domain). User decision 2026-11-26: classed like bare rocks / sand (donor 332, identical to 331
#      in every model legend); the descriptive BIOCLIMA_DS_reporting column takes the rocks label.
# =============================================================================
suppressMessages(library(data.table))
ADD <- data.table(LUM_Code = 32L, LUM_label = "Other land cover", donor = 332L)
# usage: legend_add_codes.R [<legend.csv>] [<base.csv>]   (default: the newest legend vintage)
# Writes the NEXT vintage (next_legend_vintage_path); an unchanged table writes nothing.
source("scripts/core/legend_table.R")
args <- commandArgs(TRUE)
inp <- if (length(args) >= 1) args[1] else legend_table_path(); base <- if (length(args) >= 2) args[2] else inp
old <- fread(inp, colClasses = list(character = "LUM_label")); B <- fread(base, colClasses = list(character = "LUM_label"))
blank <- names(B)[names(B) == "" | grepl("^V[0-9]+$", names(B)) & vapply(B, function(v) all(is.na(v) | v == ""), TRUE)]
if (length(blank)) B[, (blank) := NULL]                                   # unnamed, empty columns carry nothing
# the base must not CHANGE anything the current file already says (it may only ADD columns)
sh <- setdiff(intersect(names(old), names(B)), "LUM_Code")
m <- merge(old[, c("LUM_Code", sh), with = FALSE], B[, c("LUM_Code", sh), with = FALSE], by = "LUM_Code", suffixes = c(".old", ".new"))
stopifnot(nrow(m) == nrow(old), setequal(old$LUM_Code, B$LUM_Code))
chg <- sh[vapply(sh, function(cn) !identical(as.character(m[[paste0(cn, ".old")]]), as.character(m[[paste0(cn, ".new")]])), TRUE)]
if (length(chg)) stop("the base table would change existing values in: ", paste(chg, collapse = ", "))
new_cols <- setdiff(names(B), names(old))
for (i in seq_len(nrow(ADD))) {
  a <- ADD[i]; if (a$LUM_Code %in% B$LUM_Code) { cat(sprintf("code %d already present -- skipped\n", a$LUM_Code)); next }
  d <- B[LUM_Code == a$donor]; if (nrow(d) != 1L) stop("donor code ", a$donor, " not found exactly once")
  r <- copy(d); r[, LUM_Code := a$LUM_Code]; r[, LUM_label := a$LUM_label]
  if ("BIOCLIMA_DS_reporting" %in% names(r)) r[, BIOCLIMA_DS_reporting := d$BIOCLIMA_DS_reporting]   # rocks, from 332
  B <- rbind(B, r)
}
setorder(B, LUM_Code)
stopifnot(!anyDuplicated(B$LUM_Code))
if (identical(base, inp) && nrow(B) == nrow(old) && !length(new_cols)) { cat("nothing to do\n"); quit(save = "no") }
out <- if (isTRUE(all.equal(old, B, check.attributes = FALSE))) NA_character_ else next_legend_vintage_path(dirname(inp))
if (is.na(out)) cat("legend unchanged -- no new vintage written\n") else { fwrite(B, out); cat("new legend vintage:", out, "\n") }
if (!is.na(out)) cat(sprintf("wrote %s | %d codes (was %d) | %d columns (was %d)%s\n", out, nrow(B), nrow(old), ncol(B), ncol(old),
                             if (length(new_cols)) paste0(" | new columns: ", paste(new_cols, collapse = " ")) else ""))
