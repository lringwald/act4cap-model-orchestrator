# SoilGrids 2.0 soil texture (clay, sand) on the INSPIRE 1 km buffer grid.
#
#   Rscript scripts/core/process_soilgrids_texture.R <raw_dir> [<out.parquet>]
#
# Source: ISRIC SoilGrids 2.0 (Poggio et al. 2021, SOIL 7, 217-240, doi:10.5194/soil-7-217-2021),
# 250 m, Interrupted Goode Homolosine, mean predictions and 5% / 95% quantiles,
# https://files.isric.org/soilgrids/latest/data/.
# Licence CC BY 4.0 per the server's data/README.md (a "SoilGrids Preview" README of 2020; see the
# source card in data/SOURCES.md).
#
# Why only clay and sand: the covariates each SoilGrids model used are listed in its VRT metadata. The
# texture models (clay, sand, silt; one ALR model) use climate (WorldClim), MODIS land-surface
# temperature and terrain only. Coarse fragments, bulk density, pH, CEC and organic carbon also use
# vegetation indices, ESA land cover or Global Forest Change, i.e. land use, and are not used as drivers
# of land-use change. Silt is the remainder (1000 - clay - sand g/kg) and is left out (closure).
#
# Stage 1, ingest (resumable): each layer <prop>_<depth>_<stat> (stat = mean, Q0.05, Q0.95; all six
# depths 0-5 ... 100-200 cm) is cropped from the server VRT to the
# Europe window in its native projection, without resampling, and stored in <raw_dir> with the VRT
# itself (it carries the covariate list) and the server README / checksum list. SHA-256 of every file.
# Stage 2, harmonise: area-weighted mean of the valid 250 m cells per 1 km EPSG:3035 template cell
# (GDAL warp "average"), then depth bands weighted by layer thickness: 0-30 cm = (5 a + 10 b + 15 c) / 30
# over 0-5, 5-15, 15-30 cm; 30-60, 60-100 and 100-200 cm as they are. Units: g/kg -> percent (/10).
# Uncertainty: w90 = Q0.95 - Q0.05, the width of the 90% prediction interval in percentage points,
# averaged like the means (a mean of per-cell interval widths, not the interval of the mean). The share
# of valid 250 m cells per 1 km cell (from the 0-5 cm clay mean) is written as sg_valid_share; nothing
# is filled.
#
# Output <out.parquet>: INSPIRE_Europe_buffer_1kmID; <prop>_<band>_pct and <prop>_w90_<band>_pct for
# prop in clay, sand and band in 0_30, 30_60, 60_100, 100_200; sg_valid_share; and <out.parquet>.json
# (inputs with checksums, covariates, checks).

suppressMessages({
  library(terra)
  library(data.table)
  library(arrow)
  library(jsonlite)
  library(openssl)
})
setGDALconfig("GDAL_HTTP_MULTIRANGE", "YES")
setGDALconfig("VSI_CACHE", "TRUE")
setGDALconfig("GDAL_CACHEMAX", "1024")
setGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("usage: Rscript process_soilgrids_texture.R <raw_dir> [<out.parquet>]")
raw_dir <- args[1]
out_path <- if (length(args) >= 2) args[2] else "data/02_intermediate/soilgrids_texture_1km.parquet"
template_path <- "data/aux_files/INSPIRE_Europe_buffer_1km.tif"
if (!file.exists(template_path)) stop("template raster not found: ", template_path, " (run from the repository root)")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

BASE <- "https://files.isric.org/soilgrids/latest/data"
PROPS <- c("clay", "sand")
DEPTHS <- c("0-5cm", "5-15cm", "15-30cm", "30-60cm", "60-100cm", "100-200cm")
STATS <- c("mean", "Q0.05", "Q0.95")
BANDS <- list("0_30" = c("0-5cm" = 5, "5-15cm" = 10, "15-30cm" = 15), "30_60" = c("30-60cm" = 1),
              "60_100" = c("60-100cm" = 1), "100_200" = c("100-200cm" = 1))
NODATA <- -32768
sha <- function(f) paste(as.character(sha256(file(f))), collapse = "")

tpl <- rast(template_path)
if (!same.crs(tpl, "EPSG:3035") || any(res(tpl) != 1000)) stop("template is not EPSG:3035 at 1000 m")

# --- server documentation -------------------------------------------------------------------------
docs <- list()
for (f in c("README.md", "checksum.sha256.txt")) {
  dst <- file.path(raw_dir, f)
  if (!file.exists(dst)) download.file(paste0(BASE, "/", f), dst, mode = "wb", quiet = TRUE)
  docs[[f]] <- list(file = dst, sha256 = sha(dst), url = paste0(BASE, "/", f))
}

# --- stage 1: ingest --------------------------------------------------------------------------------
layers <- list()
for (p in PROPS) for (d in DEPTHS) for (st in STATS) {
  id <- sprintf("%s_%s_%s", p, d, st)
  vrt_url <- sprintf("%s/%s/%s.vrt", BASE, p, id)
  vrt_dst <- file.path(raw_dir, paste0(id, ".vrt"))
  if (!file.exists(vrt_dst)) download.file(vrt_url, vrt_dst, mode = "wb", quiet = TRUE)
  vrt_txt <- paste(readLines(vrt_dst, warn = FALSE), collapse = "\n")
  cov <- sub(".*key=\"Covariates\">([^<]*)<.*", "\\1", vrt_txt)
  if (identical(cov, vrt_txt)) stop("no covariate list in ", vrt_dst)
  forbidden <- grep("^(veg_|luc_)", unique(unlist(strsplit(cov, "[,:]"))), value = TRUE)
  if (length(forbidden)) stop(id, " uses land-use or vegetation covariates: ", paste(forbidden, collapse = ", "))
  src <- rast(paste0("/vsicurl/", vrt_url))
  tif <- file.path(raw_dir, paste0(id, "_europe_igh.tif"))
  if (!file.exists(tif)) {
    box <- project(densify(as.polygons(ext(tpl), crs = crs(tpl)), 10000), crs(src))
    tmp <- paste0(tif, ".tmp.tif")
    t0 <- Sys.time()
    crop(src, ext(box), snap = "out", filename = tmp, overwrite = TRUE, datatype = "INT2S", NAflag = NODATA,
         gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "TILED=YES", "BIGTIFF=YES"))
    chk <- rast(tmp)
    # GeoTIFF spells out IGH's default parameters (false easting/northing 0), so a text comparison of the
    # CRS fails; compare what the CRS does instead: test points must map to the same coordinates.
    pts <- vect(cbind(c(-20, 0, 10, 30, 40), c(36, 45, 55, 65, 70)), crs = "EPSG:4326")
    same_proj <- max(abs(crds(project(pts, crs(chk))) - crds(project(pts, crs(src))))) < 1e-6
    if (!same_proj || any(res(chk) != res(src)) || any(origin(chk) != origin(src))) stop("crop changed the grid of ", id)
    file.rename(tmp, tif)
    cat(sprintf("%s: downloaded in %.0f s\n", id, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  x <- rast(tif)
  layers[[id]] <- list(id = id, url = vrt_url, vrt = vrt_dst, vrt_sha256 = sha(vrt_dst), crop = tif,
                       crop_sha256 = sha(tif), crop_dim = dim(x)[1:2], crop_extent = as.vector(ext(x)),
                       covariates = cov, model_version = sub(".*key=\"Code_version\">([^<]*)<.*", "\\1", vrt_txt))
}

# --- stage 2: harmonise to the 1 km grid --------------------------------------------------------------
avg1k <- function(id) {
  x <- rast(layers[[id]]$crop)
  mask(project(x, tpl, method = "average"), tpl)
}
ids <- values(tpl, mat = FALSE)
keep <- !is.na(ids)
val <- function(r) values(r, mat = FALSE)[keep]

out <- data.table(INSPIRE_Europe_buffer_1kmID = as.integer(ids[keep]))
band_mean <- function(p, band, st) {
  w <- BANDS[[band]]
  acc <- 0
  for (d in names(w)) acc <- acc + w[[d]] * val(avg1k(sprintf("%s_%s_%s", p, d, st)))
  acc / sum(w) / 10
}
for (p in PROPS) for (band in names(BANDS)) {
  set(out, j = sprintf("%s_%s_pct", p, band), value = band_mean(p, band, "mean"))
  set(out, j = sprintf("%s_w90_%s_pct", p, band), value = band_mean(p, band, "Q0.95") - band_mean(p, band, "Q0.05"))
}
valid <- !is.na(rast(layers[["clay_0-5cm_mean"]]$crop))
out[, sg_valid_share := val(mask(project(valid * 1, tpl, method = "average"), tpl))]
if (anyDuplicated(out$INSPIRE_Europe_buffer_1kmID)) stop("duplicate INSPIRE ids in the template")

# --- checks -------------------------------------------------------------------------------------------
vcols <- setdiff(names(out), c("INSPIRE_Europe_buffer_1kmID", "sg_valid_share"))
checks <- list(
  cells = nrow(out),
  na = lapply(out[, ..vcols], function(v) sum(!is.finite(v))),
  ranges = lapply(out[, ..vcols], function(v) as.list(quantile(v, c(0, .01, .5, .99, 1), na.rm = TRUE))),
  clay_plus_sand_0_30_max = max(out$clay_0_30_pct + out$sand_0_30_pct, na.rm = TRUE),
  clay_plus_sand_over_100 = sum(out$clay_0_30_pct + out$sand_0_30_pct > 100, na.rm = TRUE),
  w90_negative = lapply(out[, .SD, .SDcols = patterns("_w90_")], function(v) sum(v < 0, na.rm = TRUE)),
  valid_share_below_half = sum(out$sg_valid_share < 0.5, na.rm = TRUE),
  valid_share_na = sum(is.na(out$sg_valid_share)))
for (v in vcols) if (any(out[[v]] < 0 | out[[v]] > 100, na.rm = TRUE)) stop(v, " outside 0..100 %")
cat(sprintf("%s: %d NA, median %.1f %%\n", vcols, unlist(checks$na),
            sapply(vcols, function(v) median(out[[v]], na.rm = TRUE))), sep = "")
cat("cells with valid share < 0.5:", checks$valid_share_below_half, "; clay+sand > 100:", checks$clay_plus_sand_over_100, "\n")

# --- write (verified locally, copied, checked by SHA-256, renamed) ------------------------------------
dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
local_tmp <- tempfile(fileext = ".parquet")
write_parquet(out, local_tmp, compression = "zstd")
chk <- as.data.table(read_parquet(local_tmp))
if (!isTRUE(all.equal(chk, out, check.attributes = FALSE))) stop("read-back check failed")
out_sha <- sha(local_tmp)
tmp <- paste0(out_path, ".tmp")
if (!file.copy(local_tmp, tmp, overwrite = TRUE)) stop("copy to ", tmp, " failed")
ok <- FALSE
for (k in 1:30) { if (identical(sha(tmp), out_sha)) { ok <- TRUE; break }; Sys.sleep(2) }
if (!ok) stop("copied file does not match the verified local file after 60 s: ", tmp)
if (file.exists(out_path) && !file.remove(out_path)) stop("cannot replace ", out_path)
if (!file.rename(tmp, out_path)) stop("rename to ", out_path, " failed")
unlink(local_tmp)

git <- tryCatch(system2("git", c("rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA_character_)
write_json(list(
  output = normalizePath(out_path), output_sha256 = out_sha, rows = nrow(out), key = "INSPIRE_Europe_buffer_1kmID",
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  producer = list(script = "scripts/core/process_soilgrids_texture.R", git_commit = git, R = R.version.string,
                  terra = as.character(packageVersion("terra")), gdal = gdal()),
  source = list(product = "ISRIC SoilGrids 2.0, mean predictions", base_url = BASE, licence = "CC BY 4.0 (server data/README.md)",
                citation = "Poggio et al. 2021, SOIL 7, 217-240, doi:10.5194/soil-7-217-2021", docs = docs),
  layers = unname(layers),
  method = list(resampling = "GDAL warp 'average' of valid 250 m cells per 1 km EPSG:3035 template cell",
                depth = "0-30 cm = (5*[0-5] + 10*[5-15] + 15*[15-30]) / 30; 30-60, 60-100, 100-200 cm as they are",
                uncertainty = "w90 = Q0.95 - Q0.05 (90% prediction interval width), averaged like the means",
                units = "percent of the fine-earth fraction (g/kg / 10)",
                fill = "none; sg_valid_share = share of valid 250 m cells (0-5 cm clay)"),
  checks = checks), paste0(out_path, ".json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("wrote", out_path, "and its .json sidecar\n")
