# =============================================================================
# build_mapping_region_consistent_vintage.R -- new master-mapping vintage with NUTS-consistent regions
# =============================================================================
# Derives one_kmID_master_mapping_<out_date>.parquet from an existing vintage by rebuilding ONLY the
# region columns with the rules in mapping_region_harmonization.R: the NUTS side (NUTS0-3, CAPRI_NUTS,
# ISO3C; new CAPRI_covered) and the GLOBIOM side (GLOB_country, GLOB_LUID, GLOB_REGION59/37 from each
# fragment's own SimU; new GLOB_NUTS3). Every other column, including GLOB_SimUID, its attributes and
# TERRA_GLOBIOM, is copied unchanged (checked).
# The input vintage is never modified. Re-running the full build
# (create_1km_to_lower_resolution_mappings.R) applies the same function.
#
#   Rscript scripts/core/aux_codes/build_mapping_region_consistent_vintage.R \
#       --in 2026-08-12 --out 2026-11-26
#
# Writes next to the parquet (data/aux_files/):
#   one_kmID_master_mapping_<out>.parquet               the new vintage (written atomically)
#   one_kmID_master_mapping_<out>_recodes.csv           every recode: column, NUTS0, from, to, cells, km2
#   one_kmID_master_mapping_<out>_diff_vs_<in>.csv      cells / km2 changed per column and NUTS0
#   one_kmID_master_mapping_<out>_manifest.json         inputs with SHA-256, code commit, counts
#   one_kmID_master_mapping_<out>_globiom_simu_area.csv mapped area per SimU vs GLOBIOM's SimU raster
#   one_kmID_master_mapping_<out>_globiom_zone_area.csv the same per (GLOB_country, GLOB_LUID, GLOB_AEZ)
# km2 = GLOB_5arcminID_area_km2 per row (1 where NA or 0), summed per cell.
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(data.table); library(terra); library(jsonlite) })

args <- commandArgs(trailingOnly = TRUE)
getarg <- function(k) { i <- match(k, args); if (is.na(i) || i == length(args)) stop("missing ", k); args[i + 1] }
in_date <- getarg("--in"); out_date <- getarg("--out")
aux <- "data/aux_files"
f_in  <- file.path(aux, sprintf("one_kmID_master_mapping_%s.parquet", in_date))
f_out <- file.path(aux, sprintf("one_kmID_master_mapping_%s.parquet", out_date))
if (!file.exists(f_in)) stop("input vintage not found: ", f_in)
if (file.exists(f_out)) stop("output vintage exists, refusing to overwrite: ", f_out)
f_tmpl  <- file.path(aux, "INSPIRE_Europe_buffer_1km.tif")
f_nuts  <- file.path(aux, "NUTS_LAMASUS/shp_nuts.shp")
f_capri <- file.path(aux, "CAPRI_NUTS/NUTS2SUP_NONuts2_TRNuts1_V5_2023.shp")
f_reg   <- file.path(aux, "GLOB_country_REGION59_REGION37_mapping.rds")
f_simu  <- file.path(aux, "GLOBIOM_full_mapping.rds")
f_simr  <- file.path(aux, "GLOBIOM_SimUID_raster/w001001.adf")
source("scripts/core/aux_codes/mapping_region_harmonization.R")

sha256 <- function(f) {   # certutil on Windows, sha256sum elsewhere (e.g. the Accelerator job)
  out <- if (.Platform$OS.type == "windows") {
    o <- tryCatch(system2("certutil", c("-hashfile", shQuote(normalizePath(f)), "SHA256"), stdout = TRUE),
                  error = function(e) character())
    gsub(" ", "", o[grepl("^[0-9a-fA-F ]{64,}$", o)])
  } else {
    o <- tryCatch(system2("sha256sum", shQuote(normalizePath(f)), stdout = TRUE), error = function(e) character())
    sub(" .*$", "", o[grepl("^[0-9a-fA-F]{64} ", o)])
  }
  if (length(out) != 1 || !grepl("^[0-9a-fA-F]{64}$", out)) stop("could not compute SHA-256 of ", f)
  tolower(out)
}

# --- Read ---------------------------------------------------------------------------------------------
d <- as.data.table(read_parquet(f_in))
cols_in <- copy(names(d))   # copy(): names(d) is updated in place by := otherwise
types_in <- sapply(d, function(z) class(z)[1])
cat(sprintf("Read %s: %s rows, %d columns\n", f_in, format(nrow(d), big.mark = ","), ncol(d)))
region_cols <- c("NUTS0", "NUTS1", "NUTS2", "NUTS3", "CAPRI_NUTS", "GLOB_country", "GLOB_REGION59", "GLOB_REGION37", "ISO3C",
                 "GLOB_LUID")
stopifnot(all(region_cols %in% cols_in), all(names(GLOB_SIMU_COLS) %in% cols_in), "TERRA_GLOBIOM" %in% cols_in,
          !any(c("CAPRI_covered", "GLOB_NUTS3") %in% cols_in))
d[, .row := .I]
d[, .w := fifelse(is.na(GLOB_5arcminID_area_km2) | GLOB_5arcminID_area_km2 == 0, 1, GLOB_5arcminID_area_km2)]

# Region columns must be constant per cell (rows are 5-arcmin fragments of a cell).
for (v in c("NUTS3", "CAPRI_NUTS", "GLOB_country", "ISO3C", "x", "y")) {
  u <- unique(d[, c("INSPIRE_Europe_buffer_1kmID", v), with = FALSE])
  if (anyDuplicated(u$INSPIRE_Europe_buffer_1kmID)) stop(v, " varies within a cell")
}
cell <- d[, .(km2 = sum(.w)), by = INSPIRE_Europe_buffer_1kmID]
cell <- cell[unique(d, by = "INSPIRE_Europe_buffer_1kmID")[, .(INSPIRE_Europe_buffer_1kmID, x, y,
             NUTS3_old = as.character(NUTS3), CAPRI_NUTS = as.character(CAPRI_NUTS),
             GLOB_country = as.character(GLOB_country), ISO3C = as.character(ISO3C))],
             on = "INSPIRE_Europe_buffer_1kmID"]
cat(sprintf("%s cells, %s km2\n", format(nrow(cell), big.mark = ","), format(round(sum(cell$km2)), big.mark = ",")))

tmpl <- terra::rast(f_tmpl)
xy <- as.matrix(cell[, .(x, y)])
if (anyNA(terra::cellFromXY(tmpl, xy))) stop("cell centres outside the template grid")
cell[, NUTS3_raw := rasterize_nuts3_raw(f_nuts, tmpl, xy)]
cell[, CAPRI_raw := rasterize_capri_raw(f_capri, tmpl, xy)]

# --- Harmonize ----------------------------------------------------------------------------------------
res <- harmonize_region_columns(cell)
rc <- res$cell[cell[, .(INSPIRE_Europe_buffer_1kmID, km2, NUTS3_old)], on = "INSPIRE_Europe_buffer_1kmID"]
check_region_consistency(rc)

nuts_log <- rc[!(NUTS3 == NUTS3_old) | is.na(NUTS3) != is.na(NUTS3_old),
               .(cells = .N, km2 = round(sum(km2), 2)), by = .(NUTS0, from = NUTS3_old, to = NUTS3)]
nuts_log <- nuts_log[, .(column = "NUTS3", NUTS0, from, to, cells, km2)]

# --- Assemble: replace region columns, keep everything else -------------------------------------------
new <- rc[d[, .(INSPIRE_Europe_buffer_1kmID, .row)], on = "INSPIRE_Europe_buffer_1kmID"][order(.row)]
stopifnot(nrow(new) == nrow(d), identical(new$.row, d$.row))

# GLOBIOM side, per fragment (rows of d): GLOB_country / GLOB_LUID from the fragment's own SimU, GLOB_NUTS3.
simu <- read_simu_table(f_simu)
frag <- d[, c("INSPIRE_Europe_buffer_1kmID", "x", "y", "TERRA_GLOBIOM", names(GLOB_SIMU_COLS)), with = FALSE]
frag[, `:=`(km2 = d$.w, NUTS3 = new$NUTS3, GLOB_country = new$GLOB_country)]
gh <- harmonize_globiom_columns(frag, simu)
for (v in c("GLOB_country", "GLOB_LUID", "GLOB_NUTS3")) set(new, j = v, value = gh$frag[[v]])
for (v in c("GLOB_country", "GLOB_LUID", "GLOB_NUTS3")) set(frag, j = v, value = gh$frag[[v]])
check_globiom_consistency(frag, simu)
frag[, area_km2 := fifelse(is.na(d$GLOB_5arcminID_area_km2), 0, d$GLOB_5arcminID_area_km2)]
garea <- globiom_area_report(frag, simu, f_simr)
if (garea$summary$simu$n_over_0.1pct || garea$summary$zone$n_over_0.1pct || garea$summary$zone$not_in_globiom)
  stop("GLOBIOM areas are not exact: a SimU or zone exceeds its SimU-raster area, or a zone is not in GLOBIOM")
rm(frag); gc()

reg_map <- as.data.table(readRDS(f_reg))
miss <- setdiff(unique(new$GLOB_country), reg_map$GLOB_country)
if (length(miss)) stop("GLOB_country without REGION59/37 entry: ", paste(miss, collapse = ", "))
new[reg_map[, .(GLOB_country, R59 = as.character(GLOB_REGION59), R37 = as.character(GLOB_REGION37))], on = "GLOB_country",
    `:=`(GLOB_REGION59 = i.R59, GLOB_REGION37 = i.R37)]
# NA only where the region table itself has none (NotAccounted, as in the input vintage).
na_ok <- reg_map[is.na(GLOB_REGION59) | is.na(GLOB_REGION37), GLOB_country]
if (new[(is.na(GLOB_REGION59) | is.na(GLOB_REGION37)) & !GLOB_country %in% na_ok, .N]) stop("GLOB_REGION59/37 missing after the join")
# res$log's GLOB_country rows compare with the NUTS-implied country, which is no longer the final one.
recodes <- rbind(nuts_log, res$log[column != "GLOB_country"], setnames(copy(gh$log), "fragments", "cells"))[order(column, NUTS0, -cells)]
recodes[is.na(NUTS0), NUTS0 := "<outside NUTS>"]
old_region <- d[, c(region_cols, ".w"), with = FALSE]
for (v in region_cols) {
  val <- new[[v]]
  if (types_in[[v]] == "factor") val <- factor(val)
  set(d, j = v, value = val)
}
d[, CAPRI_covered := new$CAPRI_covered]
d[, GLOB_NUTS3 := factor(fifelse(is.na(new$GLOB_NUTS3), "GLOB_NA", new$GLOB_NUTS3))]   # "GLOB_NA" as in the full build
d[, c(".row", ".w") := NULL]
ord <- append(cols_in, "CAPRI_covered", after = match("CAPRI_NUTS", cols_in))
ord <- append(ord, "GLOB_NUTS3", after = match("GLOB_country", ord))
if (!setequal(ord, names(d)) || anyDuplicated(names(d)))
  stop("column set changed: extra ", paste(setdiff(names(d), ord), collapse = ","),
       "; missing ", paste(setdiff(ord, names(d)), collapse = ","),
       "; duplicated ", paste(names(d)[duplicated(names(d))], collapse = ","))
d <- d[, ord, with = FALSE]   # (setcolorder() failed here with an internal length error; a copy is safe)
gc()

# Other columns identical to the input (re-read them, so nothing above can have touched them).
others <- setdiff(cols_in, region_cols)
ref <- as.data.table(read_parquet(f_in, col_select = tidyselect::all_of(others)))
for (v in others) if (!identical(ref[[v]], d[[v]])) stop("column changed unexpectedly: ", v)
rm(ref); gc()
cat(sprintf("Unchanged columns verified identical to %s: %d\n", basename(f_in), length(others)))

# Diff per column and NUTS0 (new NUTS0; "<outside NUTS>" where NA).
n0 <- as.character(d$NUTS0); n0[is.na(n0)] <- "<outside NUTS>"
diff <- rbindlist(lapply(region_cols, function(v) {
  a <- as.character(old_region[[v]]); b <- as.character(d[[v]])
  ch <- !(a == b) | (is.na(a) != is.na(b)); ch[is.na(ch)] <- FALSE
  data.table(column = v, NUTS0 = n0[ch], km2 = old_region$.w[ch], id = d$INSPIRE_Europe_buffer_1kmID[ch])[
    , .(cells = uniqueN(id), km2 = round(sum(km2), 2)), by = .(column, NUTS0)]
}))[order(column, -km2)]
rm(old_region, new, rc); gc()

# --- Write (atomic) and verify by reading back (in column batches, to bound memory) --------------------
tmp <- paste0(f_out, ".tmp")
write_parquet(d, tmp)
for (b in split(names(d), ceiling(seq_along(names(d)) / 8))) {
  back <- as.data.table(read_parquet(tmp, col_select = b))
  for (v in b) {
    a1 <- back[[v]]; a2 <- d[[v]]
    if (is.factor(a1) || is.factor(a2)) { a1 <- as.character(a1); a2 <- as.character(a2) }
    if (!identical(a1, a2)) { unlink(tmp); stop("read-back differs from the table in memory: ", v) }
  }
}
rm(back); gc()
cat("Read-back verified:", ncol(d), "columns\n")
if (!file.rename(tmp, f_out)) stop("could not rename ", tmp)
base <- sub("\\.parquet$", "", f_out)
fwrite(recodes, paste0(base, "_recodes.csv"))
fwrite(diff, paste0(base, "_diff_vs_", in_date, ".csv"))
fwrite(garea$simu, paste0(base, "_globiom_simu_area.csv"))
fwrite(garea$zone, paste0(base, "_globiom_zone_area.csv"))

# Code provenance: the scripts' own SHA-256 always; the git commit only where a checkout exists.
scripts <- c("scripts/core/aux_codes/build_mapping_region_consistent_vintage.R",
             "scripts/core/aux_codes/mapping_region_harmonization.R")
commit <- if (dir.exists(".git")) suppressWarnings(tryCatch(system2("git", c("rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE),
                                                           error = function(e) NA_character_)) else NA_character_
if (!length(commit) || !grepl("^[0-9a-f]{40}$", commit[1])) commit <- NA_character_
manifest <- list(
  output = list(file = basename(f_out), sha256 = sha256(f_out), rows = nrow(d), columns = ncol(d),
                cells = nrow(cell), created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
  nuts3_fill = res$stats,
  globiom = c(gh$stats, list(area_vs_simu_raster = garea$summary)),
  inputs = lapply(list(vintage = f_in, template = f_tmpl, nuts = f_nuts, capri = f_capri, glob_regions = f_reg, simu_table = f_simu, simu_raster = f_simr),
                  function(f) list(file = f, sha256 = sha256(f))),
  code = list(commit = commit[1], git_index_present = file.exists(".git/index"),
              scripts = lapply(scripts, function(f) list(file = f, sha256 = sha256(f))),
              host = Sys.info()[["nodename"]], run_id = Sys.getenv("RUN_ID", NA_character_)),
  tables = list(NUTS0_TO_ISO3 = as.list(NUTS0_TO_ISO3), NUTS0_HOST = as.list(NUTS0_HOST),
                NUTS0_TO_CAPRI = as.list(NUTS0_TO_CAPRI), NUTS0_NO_CAPRI = NUTS0_NO_CAPRI,
                NUTS0_TO_GLOB = as.list(NUTS0_TO_GLOB),
                GLOB_NUTS3_MAX_M = GLOB_NUTS3_MAX_M),
  software = list(R = R.version.string, terra = as.character(packageVersion("terra")),
                  arrow = as.character(packageVersion("arrow")), data.table = as.character(packageVersion("data.table")),
                  FNN = as.character(packageVersion("FNN")), gdal = terra::gdal(), platform = R.version$platform))
write_json(manifest, paste0(base, "_manifest.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
cat("Wrote", f_out, "and its recode log, diff and manifest\n")
print(diff)
