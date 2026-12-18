# SPEI-48 at the period starts, on the INSPIRE 1 km buffer grid (driver for the CLC transition models).
#
#   Rscript scripts/core/process_spei48_period_starts.R <spei48.nc> [<out.parquet>]
#
# For a period t0-t1 the driver is the 48-month SPEI ending in December of t0 - 1: the four years
# before the period starts, so no information from inside the period. Dates are matched exactly;
# a missing date stops the script (no "closest month" fallback).
#   2000-2006 -> 1999-12, 2006-2012 -> 2005-12, 2012-2018 -> 2011-12, 2018-2024 -> 2017-12
# (the last two are holdout periods: extracted so that the covariate exists, never used for fitting).
#
# Replaces, for the transition models, the snapshots of scripts/core/process_spei.R (Dec 2000 / 2010 /
# 2018), which are not period starts: spei48_2010 would carry 2006-2010 into 2006-2012.
#
# Resampling: the source is a 1 degree lon/lat grid (intensive, smooth field). It is projected to the
# EPSG:3035 1 km template by bilinear interpolation (refining, not coarsening, so an area mean is not
# applicable; nearest neighbour would create artificial 1 degree steps). Bilinear needs four source
# neighbours, so at coasts and on islands a sea cell (NA) would leave the land cell empty (5.3% of
# template cells). Coastal rule: source NA cells adjacent to data get the mean of their valid 3 x 3
# neighbours (one ring, sea only; land source values are never changed) before interpolating. The cells
# whose value depends on such a filled cell are counted per date in the sidecar ("cells_coastal_fill");
# cells still without a value stay NA.
#
# Writing: the parquet is written and read back on local disk, then copied next to the destination and
# renamed. Google Drive can serve a stale copy right after a write, so the copy is verified by SHA-256
# with a bounded retry (30 x 2 s) before the rename.
#
# Writes <out.parquet> (INSPIRE_Europe_buffer_1kmID, spei48_<yyyy>_12 ...) and <out.parquet>.json with
# the source file's size, modification time and SHA-256, the time axis, per-date value summaries and the
# number of values at the product's +-5 bound.
# Provenance of the netCDF (provider product and version) is NOT recorded in the file; see data/SOURCES.md
# card "SPEI-48 (spei48.nc)", status provisional.

suppressMessages({
  library(terra)
  library(data.table)
  library(arrow)
  library(jsonlite)
  library(openssl)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("usage: Rscript process_spei48_period_starts.R <spei48.nc> [<out.parquet>]")
spei_path <- normalizePath(args[1], mustWork = TRUE)
out_path <- if (length(args) >= 2) args[2] else "data/02_intermediate/spei48_period_starts_1km.parquet"
template_path <- "data/aux_files/INSPIRE_Europe_buffer_1km.tif"
if (!file.exists(template_path)) stop("template raster not found: ", template_path, " (run from the repository root)")

PERIOD_DATES <- c("2000-2006" = "1999-12", "2006-2012" = "2005-12", "2012-2018" = "2011-12", "2018-2024" = "2017-12")
BOUND <- 5  # the product caps SPEI at +-5

# --- source ---------------------------------------------------------------------------------------
info <- file.info(spei_path)
src_sha <- paste(as.character(sha256(file(spei_path))), collapse = "")
r <- rast(spei_path)
if (!identical(varnames(r)[1], "spei")) stop("expected netCDF variable 'spei', found: ", varnames(r)[1])
tm <- time(r)
if (any(is.na(tm))) stop("time axis could not be decoded")
ym <- format(tm, "%Y-%m")
if (anyDuplicated(ym)) stop("duplicate months in the time axis")
if (!same.crs(r, "OGC:CRS84") && !same.crs(r, "EPSG:4326")) stop("unexpected source CRS: ", crs(r, describe = TRUE)$name)
idx <- match(PERIOD_DATES, ym)
if (anyNA(idx)) stop("dates missing in the source: ", paste(PERIOD_DATES[is.na(idx)], collapse = ", "))

# --- template -------------------------------------------------------------------------------------
tpl <- rast(template_path)
if (!same.crs(tpl, "EPSG:3035")) stop("template is not EPSG:3035")
if (any(res(tpl) != 1000)) stop("template resolution is not 1000 m")
ids <- values(tpl, mat = FALSE)
keep <- !is.na(ids)

# --- extract, crop, project -------------------------------------------------------------------------
sub <- r[[idx]]
names(sub) <- paste0("spei48_", sub("-", "_", PERIOD_DATES))
# densified boundary: in lon/lat the edges of the EPSG:3035 box are curved, so its corners alone cut
# off the far north (northern Norway, Lapland)
box <- project(densify(as.polygons(ext(tpl), crs = crs(tpl)), 10000), crs(sub))
sub <- crop(sub, ext(box) + 2)          # 2 degree margin so the interpolation has neighbours at the edges
proj_plain <- mask(project(sub, tpl, method = "bilinear"), tpl)
sub_filled <- focal(sub, w = 3, fun = "mean", na.policy = "only", na.rm = TRUE)
src_ok <- !is.na(values(sub))
if (!isTRUE(all.equal(values(sub_filled)[src_ok], values(sub)[src_ok]))) stop("coastal fill changed source land values")
proj <- mask(project(sub_filled, tpl, method = "bilinear"), tpl)
coastal <- global(is.na(proj_plain) & !is.na(proj), "sum")[, 1]

dt <- as.data.table(as.data.frame(proj, na.rm = FALSE))
dt[, INSPIRE_Europe_buffer_1kmID := as.integer(ids)]
dt <- dt[keep]
setcolorder(dt, "INSPIRE_Europe_buffer_1kmID")
if (anyDuplicated(dt$INSPIRE_Europe_buffer_1kmID)) stop("duplicate INSPIRE ids in the template")

# --- summaries ------------------------------------------------------------------------------------
summ <- lapply(seq_along(PERIOD_DATES), function(j) {
  p <- names(PERIOD_DATES)[j]
  col <- paste0("spei48_", sub("-", "_", PERIOD_DATES[[p]]))
  v <- dt[[col]]
  src <- values(sub[[col]], mat = FALSE)
  src <- src[is.finite(src)]
  list(period = p, column = col, source_month = PERIOD_DATES[[p]],
       cells = length(v), cells_na = sum(!is.finite(v)), cells_coastal_fill = coastal[j],
       min = min(v, na.rm = TRUE), median = median(v, na.rm = TRUE), max = max(v, na.rm = TRUE),
       cells_at_bound = sum(abs(v) >= BOUND - 1e-6, na.rm = TRUE),
       source_cells_in_window = length(src), source_cells_at_bound = sum(abs(src) >= BOUND - 1e-6))
})
for (s in summ) cat(sprintf("%s %s: %d cells, %d NA (%d via coastal fill), range %.2f .. %.2f, median %.2f, at +-5: %d\n",
                            s$period, s$column, s$cells, s$cells_na, as.integer(s$cells_coastal_fill), s$min, s$max, s$median, s$cells_at_bound))

# --- write (atomic) -------------------------------------------------------------------------------
dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
local_tmp <- tempfile(fileext = ".parquet")
write_parquet(dt, local_tmp, compression = "zstd")
chk <- as.data.table(read_parquet(local_tmp))
if (nrow(chk) != nrow(dt) || !identical(names(chk), names(dt)) ||
    !isTRUE(all.equal(chk, dt, check.attributes = FALSE))) stop("read-back check failed")
out_sha <- paste(as.character(sha256(file(local_tmp))), collapse = "")
tmp <- paste0(out_path, ".tmp")
if (!file.copy(local_tmp, tmp, overwrite = TRUE)) stop("copy to ", tmp, " failed")
ok <- FALSE
for (k in 1:30) {
  if (identical(paste(as.character(sha256(file(tmp))), collapse = ""), out_sha)) { ok <- TRUE; break }
  Sys.sleep(2)
}
if (!ok) stop("copied file does not match the verified local file after 60 s: ", tmp)
if (file.exists(out_path) && !file.remove(out_path)) stop("cannot replace ", out_path)
if (!file.rename(tmp, out_path)) stop("rename to ", out_path, " failed")
unlink(local_tmp)

git <- tryCatch(system2("git", c("rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA_character_)
dirty <- tryCatch(length(system2("git", c("status", "--porcelain", "--", "scripts/core/process_spei48_period_starts.R"),
                                 stdout = TRUE)) > 0, error = function(e) NA)
side <- list(
  output = normalizePath(out_path), rows = nrow(dt), key = "INSPIRE_Europe_buffer_1kmID",
  output_sha256 = out_sha,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  producer = list(script = "scripts/core/process_spei48_period_starts.R", git_commit = git, script_dirty = dirty,
                  R = R.version.string, terra = as.character(packageVersion("terra")), gdal = gdal()),
  source = list(path = spei_path, bytes = info$size, mtime = format(info$mtime, "%Y-%m-%dT%H:%M:%S"),
                sha256 = src_sha, variable = "spei", units = "standardized values",
                grid = "1 degree, global, lon/lat (OGC:CRS84)", time_first = ym[1], time_last = ym[length(ym)],
                n_months = length(ym), product_and_version = "UNVERIFIED: not in the file metadata; see data/SOURCES.md"),
  rule = "SPEI-48 ending December of t0 - 1 (exact month, no fallback)",
  period_dates = as.list(PERIOD_DATES),
  resampling = paste("bilinear, 1 degree lon/lat -> EPSG:3035 1 km template, masked to the template;",
                     "source sea cells next to data first get the mean of their valid 3x3 neighbours",
                     "(land source values unchanged); remaining NA not filled"),
  template = list(path = template_path, sha256 = paste(as.character(sha256(file(template_path))), collapse = "")),
  summaries = summ)
write_json(side, paste0(out_path, ".json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("wrote", out_path, "and its .json sidecar\n")
