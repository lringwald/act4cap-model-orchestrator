#!/usr/bin/env Rscript
# =============================================================================
# scripts/core/legend_project_columns.R — project columns of the canonical LUM legend table
#
#   Rscript scripts/core/legend_project_columns.R <legend.csv> [<source.csv>]
#
# Design (user decision 2026-11-26): ONE table, data/aux_files/LUM_thematic_mapping_<date>.csv (vintaged since 2026-12-02); one row per
# LUM code; one column per PROJECT, named after its pipeline folder, giving the project's class as far as
# the LUM map resolves it. Companion attributes are <PROJECT>__<attribute>. Finer classes come from declared
# refinement steps or from parameter expansion at downscaling, never from this table.
#
# Columns are DERIVED here from existing columns plus declared overrides (data-integrity P2: no hand edits);
# a dated backup is written and every untouched column is asserted unchanged.
#
#   AGMIP          = AgMIP_abbr_2 (the start map's own class, pipelines/AGMIP/compile_agmip_start_map.R)
#   AGMIP__level1  = AgMIP_abbr_1
#     Taken from <source.csv> (data/aux_files/LUM_Code_to_macro_model_mapping.csv, the only copy that has
#     them). User decisions 2026-11-26: AgMIP is estimated at this COARSE level (BUI, CRP|ARA, CRP|PRM,
#     FOR|MAN, FOR|PRIM, GRS, OLD, ONV, NODATA) and expanded to each model's finer classes at downscaling;
#     LUM 20000 "Leftover cropland" -> ONV (residual, like leftover forest 10000 / leftover grassland 40000), was GRS;
#     LUM 32 "Other land cover" -> like 331/332 (OLD).
#   LAMASUS_GLOBIOM: LUM 20000 -> Cropland_other (value override below).
# =============================================================================
suppressMessages(library(data.table))
# usage: legend_project_columns.R [<legend.csv>] [<source.csv>]   (default: the newest legend vintage)
# Reads a vintage and writes the NEXT one (next_legend_vintage_path: today's date, + letter if taken); an
# unchanged table writes nothing. Older vintages are never overwritten.
source("scripts/core/legend_table.R")
args <- commandArgs(TRUE)
inp <- if (length(args) >= 1) args[1] else legend_table_path()
src <- if (length(args) >= 2) args[2] else "data/aux_files/LUM_Code_to_macro_model_mapping.csv"
L <- fread(inp, colClasses = list(character = "LUM_label"))
old <- copy(L)
# The AGMIP columns were DERIVED once (2026-11-26) from <source.csv>, the separate copy that held AgMIP_abbr_1/2;
# that copy is retired. Re-derive only if the columns are missing (a fresh build from the old copy).
derive_agmip <- !all(c("AGMIP", "AGMIP__level1") %in% names(L))
if (derive_agmip) { S <- fread(src)
  stopifnot(all(c("AgMIP_abbr_1", "AgMIP_abbr_2") %in% names(S)), setequal(setdiff(L$LUM_Code, 32L), S$LUM_Code)) }
OVR <- data.table(LUM_Code = c(20000L, 32L), AGMIP = c("ONV", NA), AGMIP__level1 = c("ONV", NA),
                  donor = c(NA, 332L), reason = c("user 2026-11-26: leftover cropland -> residual ONV, like 10000/40000", "user 2026-11-26: like bare rock / sand"))
src_cols <- c(AGMIP = "AgMIP_abbr_2", AGMIP__level1 = "AgMIP_abbr_1")
if (derive_agmip) for (nc in names(src_cols)) {
  v <- S[[src_cols[[nc]]]][match(L$LUM_Code, S$LUM_Code)]
  for (i in seq_len(nrow(OVR))) { o <- OVR[i]; r <- L$LUM_Code == o$LUM_Code
    v[r] <- if (!is.na(o[[nc]])) o[[nc]] else S[[src_cols[[nc]]]][match(o$donor, S$LUM_Code)] }
  L[, (nc) := v]
}
stopifnot(!anyNA(L$AGMIP), all(nzchar(L$AGMIP)))
untouched <- setdiff(names(old), if (derive_agmip) names(src_cols) else character(0))
for (cn in untouched) stopifnot(identical(old[[cn]], L[[cn]]))

# ---- RENAMES to the project-column convention (user decision 2026-11-26) ----------------------------
# Values are untouched; only names change. data/aux_files/legend_column_aliases.csv records old -> new so
# the readers in both repos (scripts/core/legend_table.R, gamble-core codes/legend_table.R) accept old names
# with a deprecation note. AgMIP_label (the former AgMIP estimation target with the HRL crop split) is
# superseded by AGMIP and kept as legacy__AgMIP_label until its last reader (BMLEH's target cascade keys on
# its cropland names) is moved.
RENAME <- data.table(old = c("GLOBIOM_subclass", "GLOBIOM_subclass_nest", "BIOCLIMA_DS_intermediate", "BIOCLIMA_DS_reporting",
                             "BMLEH_Los1_label", "AgMIP_label"),
                     new = c("LAMASUS_GLOBIOM", "LAMASUS_GLOBIOM__nest", "BIOCLIMA3_CAPRI", "BIOCLIMA3_CAPRI__reporting",
                             "BMLEH_Los1_CAPRI", "legacy__AgMIP_label"))
for (i in seq_len(nrow(RENAME))) if (RENAME$old[i] %in% names(L)) {
  stopifnot(!RENAME$new[i] %in% names(L)); setnames(L, RENAME$old[i], RENAME$new[i]) }
stopifnot(all(RENAME$new %in% names(L)))
# ---- VALUE OVERRIDES in project columns (declared decisions; each copies its companions from a donor code) ----
#   LAMASUS_GLOBIOM 20000 "Leftover cropland" -> Cropland_other ("not modelled": permanent and not-modelled arable),
#   user decision 2026-11-26; was Natural_grassland. Nest copied from code 3001 (already Cropland_other).
#   AGMIP 20000 -> ONV (residual natural, as leftover forest/grassland 10000/40000), user decision 2026-11-26;
#   replaces the earlier CRP|ARA. Level1 copied from code 40000 (already ONV).
#   BIOCLIMA3_CAPRI 26 "Unmanaged semi-natural and natural grassland" -> Grassland_1_unmanaged (its own class, as
#   in the former BIOCLIMA3_LU+BIOCLIMA3_mngmt estimation; CAPRI target G0YLD), user decision 2026-11-26; was
#   Natural_unmanaged. No donor: the class is new in this column; its reporting value already is Grassland_1_unmanaged.
#   LAMASUS_GLOBIOM natural land -> Natural_unmanaged (user decision 2026-12-03): GLOBIOM has ONE unmanaged natural
#   class. The Natural_grassland / Natural_shrubland split came from the former GLOBIOM_subclass column (Sept 2026,
#   built for nest structure from the BIOCLIMA reporting taxonomy) and was carried into the project column by the
#   2026-11-26 rename without being revisited. Codes 321, 40000 (were Natural_grassland) and 322, 323, 324, 10000
#   (were Natural_shrubland); the nest stays "Natural". No donor: no code carries Natural_unmanaged in this column yet.
#   LAMASUS_GLOBIOM urban -> one Urban class (user decision 2026-12-03): the intensity split (Urban_HI / _MI / _LI /
#   _TI / _other; LUM 27, 28, 29, 30, 31) is dropped; nest stays Urban.
#   BIOCLIMA3_CAPRI grassland intensity follows the class labels (user decision 2026-12-03): very high + high density
#   -> Grassland_4_high, moderate + low -> Grassland_3_medium, rough grazing / silvo-pastoral / managed semi-natural
#   -> Grassland_2_low. Changed: 16, 20 (were Grassland_3_medium) -> Grassland_4_high; 18 (was Grassland_4_high),
#   22 (was Grassland_2_low) -> Grassland_3_medium. Applied to the estimation column and its __reporting twin.
#   4012 / 4013 (heterogeneous grassland classes) were not part of the decision and keep 3_medium / 2_low.
#   LAMASUS_GLOBIOM 23 "Rough grazing" -> Pasture_LI (user decision 2026-12-03), was Pasture_HI; consistent with
#   BIOCLIMA's Grassland_2_low for the same code. Donor 24 (silvo-pastoral, Pasture_LI) supplies the nest (Pasture).
#   LAMASUS_GLOBIOM 26 "Unmanaged semi-natural and natural grassland" -> Natural_unmanaged (user decision 2026-12-03),
#   was Pasture_LI: unmanaged land is not GLOBIOM pasture. Donor 321 (Natural_unmanaged) supplies the nest (Natural).
.nat <- c(321L, 40000L, 322L, 323L, 324L, 10000L)
.urb <- c(27L, 28L, 29L, 30L, 31L)
VOVR <- data.table(LUM_Code = c(20000L, 20000L, 26L, .nat, .urb),
                   column = c("LAMASUS_GLOBIOM", "AGMIP", "BIOCLIMA3_CAPRI", rep("LAMASUS_GLOBIOM", length(.nat) + length(.urb))),
                   value = c("Cropland_other", "ONV", "Grassland_1_unmanaged", rep("Natural_unmanaged", length(.nat)), rep("Urban", length(.urb))),
                   donor = c(3001L, 40000L, NA, rep(NA, length(.nat) + length(.urb))),
                   companions = c("LAMASUS_GLOBIOM__nest", "AGMIP__level1", "", rep("", length(.nat) + length(.urb))))
.gr <- data.table(LUM_Code = c(16L, 20L, 18L, 22L), value = rep(c("Grassland_4_high", "Grassland_3_medium"), each = 2))
VOVR <- rbind(VOVR, rbindlist(lapply(c("BIOCLIMA3_CAPRI", "BIOCLIMA3_CAPRI__reporting"), function(cl)
  .gr[, .(LUM_Code, column = cl, value, donor = NA_integer_, companions = "")])))
VOVR <- rbind(VOVR, data.table(LUM_Code = c(23L, 26L), column = "LAMASUS_GLOBIOM", value = c("Pasture_LI", "Natural_unmanaged"),
                                donor = c(24L, 321L), companions = "LAMASUS_GLOBIOM__nest"))
for (i in seq_len(nrow(VOVR))) { o <- VOVR[i]; r <- L$LUM_Code == o$LUM_Code
  stopifnot(sum(r) == 1L)
  if (is.na(o$donor)) { stopifnot(!nzchar(o$companions)) } else {
    d <- L$LUM_Code == o$donor; stopifnot(sum(d) == 1L, L[[o$column]][d] == o$value) }
  L[r, (o$column) := o$value]
  if (nzchar(o$companions)) for (cc in strsplit(o$companions, ",")[[1]]) L[r, (cc) := L[[cc]][d]] }
alias_file <- file.path(dirname(inp), "legend_column_aliases.csv")
fwrite(RENAME[, .(old, new, since = "2026-11-26")], alias_file)
for (i in seq_len(nrow(RENAME))) { a <- old[[RENAME$old[i]]] %||% old[[RENAME$new[i]]]; b <- L[[RENAME$new[i]]]
  keep <- !(L$LUM_Code %in% VOVR$LUM_Code & RENAME$new[i] %in% c(VOVR$column, unlist(strsplit(VOVR$companions[nzchar(VOVR$companions)], ","))))
  stopifnot(identical(a[keep], b[keep])) }
out <- if (isTRUE(all.equal(old, L, check.attributes = FALSE))) NA_character_ else next_legend_vintage_path(dirname(inp))
if (is.na(out)) cat("legend unchanged -- no new vintage written\n") else { fwrite(L, out); cat("new legend vintage:", out, "\n") }
ch <- if (derive_agmip) merge(L[, .(LUM_Code, LUM_label, now = AGMIP)], S[, .(LUM_Code, was = AgMIP_abbr_2)], by = "LUM_Code", all.x = TRUE)[is.na(was) | was != now] else
  data.table(note = "AGMIP columns already in the table; not re-derived")
cat(sprintf("checked %s | columns AGMIP, AGMIP__level1 | AGMIP classes: %s\n", inp, paste(sort(unique(L$AGMIP)), collapse = " ")))
cat(sprintf("renamed: %s | aliases -> %s\n", paste(RENAME$old, RENAME$new, sep = " -> ", collapse = "; "), alias_file))
cat("rows where AGMIP differs from the source's AgMIP_abbr_2:\n"); print(ch, row.names = FALSE)
