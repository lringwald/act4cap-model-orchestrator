#!/usr/bin/env Rscript
# =========================================================================
# download_ssp_pop_sedac_1_8th.R
# Jones & O'Neill (2016/2020): Global One-Eighth Degree Population Base Year
# and Projection Grids Based on the SSPs, Revision 01 (v1.01), NASA SEDAC.
# DOI: 10.7927/m30p-j498 | CMR collection C3540929631-ESDIS
# Source card: data/SOURCES.md
#
# Run from the repository root:  Rscript scripts/core/download_ssp_pop_sedac_1_8th.R
#
# Stage 1 (ingest):  download the archives as received into
#                    data/01_raw/ssp_population_sedac_1_8th/, verify or write
#                    SHA256SUMS, make them read-only.
# Stage 2 (extract): crop urban/rural/total to the Europe box and write one
#                    COG per SSP x type x year to
#                    data/02_intermediate/ssp_population_sedac_1_8th/,
#                    plus a control-total inventory CSV.
#
# Values are number of persons per 0.125 deg cell (extensive), WGS84 lat/lon.
# Nothing is resampled or reprojected here: harmonization to EPSG:3035 is a
# separate step and must treat population as extensive (spatial rulebook P2).
# Earthdata Login credentials: see scripts/core/earthdata_download.R.
# =========================================================================

suppressPackageStartupMessages({
  library(terra)
  library(curl)
  library(digest)
})
source("scripts/core/earthdata_download.R")

# --- 1. Settings -----------------------------------------------------------
PRODUCT   <- "popdynamics-1-8th-pop-base-year-projection-ssp-2000-2100-rev01"
BASE_URL  <- "https://data.earthdata.nasa.gov/nasa-earth/human-dimensions/sedac-root/downloads"
raw_dir   <- "data/01_raw/ssp_population_sedac_1_8th"
out_dir   <- "data/02_intermediate/ssp_population_sedac_1_8th"

ssps      <- sprintf("ssp%d", 1:5)
years     <- seq(2010, 2100, by = 10)
pop_types <- c(total = "", urban = "urb", rural = "rur")  # file-name infix
# Base year 2000 is not distributed as GeoTIFF; NetCDF is used instead.
byr_files <- c(total = "2000total.nc", urban = "2000urban.nc", rural = "2000rurall.nc")

# Europe & UK box (same as the other SSP population scripts). Its edges lie on
# multiples of 0.125 deg, so the crop selects whole cells without resampling.
aoi_ext   <- ext(-12.0, 35.0, 34.0, 72.0)
NA_FLAG   <- 2147483647L  # source NoData (Int32 max), kept on output

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
options(timeout = 7200)

# --- 2. Ingest -------------------------------------------------------------
zip_name <- function(part) sprintf("%s-%s.zip", PRODUCT, part)
downloads <- c(
  setNames(sprintf("%s/data/popdynamics/%s/%s", BASE_URL, PRODUCT, zip_name("byr-netcdf")),
           zip_name("byr-netcdf")),
  setNames(sprintf("%s/data/popdynamics/%s/%s", BASE_URL, PRODUCT, zip_name(sprintf("proj-%s-geotiff", ssps))),
           zip_name(sprintf("proj-%s-geotiff", ssps))),
  setNames(sprintf("%s/docs-repo/%s-readme.txt", BASE_URL, PRODUCT),
           sprintf("%s-readme.txt", PRODUCT))
)

cat("\n--- Stage 1: ingest", PRODUCT, "---\n")
for (fn in names(downloads)) {
  if (is.null(earthdata_download(downloads[[fn]], file.path(raw_dir, fn)))) {
    stop("Download failed: ", fn, " (", downloads[[fn]], ")", call. = FALSE)
  }
}

sums_file <- file.path(raw_dir, "SHA256SUMS")
sha <- vapply(names(downloads), function(fn) digest(file = file.path(raw_dir, fn), algo = "sha256"), "")
if (file.exists(sums_file)) {
  rec <- read.table(sums_file, col.names = c("sha256", "file"), stringsAsFactors = FALSE)
  missing <- setdiff(names(sha), rec$file)
  if (length(missing)) stop("Files not in SHA256SUMS: ", paste(missing, collapse = ", "), call. = FALSE)
  bad <- names(sha)[sha != rec$sha256[match(names(sha), rec$file)]]
  if (length(bad)) {
    stop("Checksum mismatch against ", sums_file, " (provider changed the files, or ",
         "a download is corrupt): ", paste(bad, collapse = ", "), call. = FALSE)
  }
  cat("  Checksums verified against SHA256SUMS.\n")
} else {
  writeLines(sprintf("%s  %s", sha, names(sha)), sums_file)
  cat("  SHA256SUMS written (first ingest).\n")
}
Sys.chmod(file.path(raw_dir, c(names(downloads), "SHA256SUMS")), "0444")  # raw is immutable

# --- 3. Extract & crop -----------------------------------------------------
cat("\n--- Stage 2: crop to Europe ---\n")
tmp <- file.path(tempdir(), "sedac_1_8th")
dir.create(tmp, showWarnings = FALSE)
on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

reference <- NULL  # grid of the first GeoTIFF; every layer must match it
inventory <- list()

crop_write <- function(r, src_label, ssp, type, year) {
  if (is.null(reference)) stop("internal: reference grid not set", call. = FALSE)
  if (!compareGeom(r, reference, crs = TRUE, stopOnError = FALSE)) {
    stop("Grid of ", src_label, " differs from the product's reference grid.", call. = FALSE)
  }
  rc <- crop(r, aoi_ext, snap = "near")
  if (!isTRUE(all.equal(as.vector(ext(rc)), as.vector(aoi_ext)))) {
    stop("Crop of ", src_label, " does not match the AOI exactly: ", as.character(ext(rc)), call. = FALSE)
  }
  names(rc) <- sprintf("%s_%s_%d", toupper(ssp), type, year)
  eu_sum     <- global(rc, "sum", na.rm = TRUE)[[1]]
  global_sum <- global(r, "sum", na.rm = TRUE)[[1]]

  out  <- file.path(out_dir, sprintf("EU_%s_%s_%d.tif", toupper(ssp), type, year))
  part <- sub("[.]tif$", ".part.tif", out)
  writeRaster(rc, part, filetype = "COG", datatype = "INT4S", NAflag = NA_FLAG, overwrite = TRUE,
              gdal = c("COMPRESS=DEFLATE", "PREDICTOR=YES", "BLOCKSIZE=128",
                       "OVERVIEW_RESAMPLING=AVERAGE"))
  # Read-back check: CRS, grid and control total must survive the write.
  chk <- rast(part)
  back_sum <- global(chk, "sum", na.rm = TRUE)[[1]]
  if (!compareGeom(chk, rc, crs = TRUE, stopOnError = FALSE) ||
      abs(back_sum - eu_sum) > 1e-9 * max(1, eu_sum)) {
    unlink(part)
    stop("Read-back check failed for ", out, call. = FALSE)
  }
  file.rename(part, out)
  inventory[[length(inventory) + 1]] <<- data.frame(
    file = basename(out), source = src_label, scenario = toupper(ssp), pop_type = type, year = year,
    persons_eu = eu_sum, persons_global = global_sum, eu_share = eu_sum / global_sum
  )
}

# Projections 2010-2100 (GeoTIFF, EPSG:4326 embedded)
for (ssp in ssps) {
  zf <- file.path(raw_dir, zip_name(sprintf("proj-%s-geotiff", ssp)))
  members <- unzip(zf, list = TRUE)$Name
  for (type in names(pop_types)) {
    for (yr in years) {
      tif_name <- sprintf("%s%s%s%d.tif", ssp, pop_types[[type]], if (type == "total") "_" else "", yr)
      member <- grep(sprintf("/%s$", tif_name), members, value = TRUE)
      if (length(member) != 1) {
        stop(sprintf("Expected exactly one '%s' in %s, found %d.", tif_name, basename(zf), length(member)),
             call. = FALSE)
      }
      unzip(zf, files = member, exdir = tmp, junkpaths = TRUE)
      r <- rast(file.path(tmp, tif_name))
      if (is.null(reference)) {
        if (!same.crs(r, "EPSG:4326")) stop("Unexpected CRS in ", tif_name, call. = FALSE)
        reference <- rast(r)
      }
      crop_write(r, paste0(basename(zf), "::", member), ssp, type, yr)
      unlink(file.path(tmp, tif_name))
    }
  }
  cat(sprintf("  %s done.\n", toupper(ssp)))
}

# Base year 2000 (NetCDF). The NetCDF files carry no CRS and a wrong
# 'units=Degree' attribute (the readme states persons). The CRS is assigned
# from the product's own GeoTIFFs (EPSG:4326), after checking that the grids
# are identical; this is a relabel, not a reprojection.
zf <- file.path(raw_dir, zip_name("byr-netcdf"))
members <- unzip(zf, list = TRUE)$Name
for (type in names(byr_files)) {
  member <- grep(sprintf("/%s$", byr_files[[type]]), members, value = TRUE)
  if (length(member) != 1) stop("Expected exactly one ", byr_files[[type]], " in ", basename(zf), call. = FALSE)
  unzip(zf, files = member, exdir = tmp, junkpaths = TRUE)
  r <- rast(file.path(tmp, byr_files[[type]]))
  if (!compareGeom(r, reference, crs = FALSE, stopOnError = FALSE)) {
    stop("Base-year grid differs from the projection grid: ", byr_files[[type]], call. = FALSE)
  }
  crs(r) <- "EPSG:4326"
  units(r) <- ""  # drop the erroneous 'Degree'; units are documented in the source card
  message(sprintf("  CRS assigned to %s: EPSG:4326 (from the product's GeoTIFFs; NetCDF has none).",
                  byr_files[[type]]))
  crop_write(r, paste0(basename(zf), "::", member), "BYR", type, 2000L)
}

inv <- do.call(rbind, inventory)
inv_file <- file.path(out_dir, "inventory_control_totals.csv")
write.csv(inv, inv_file, row.names = FALSE)

# Consistency: urban + rural must equal total in every SSP x year.
tot <- inv[inv$pop_type == "total", c("scenario", "year", "persons_eu")]
ur  <- aggregate(persons_eu ~ scenario + year, inv[inv$pop_type != "total", ], sum)
cmp <- merge(tot, ur, by = c("scenario", "year"), suffixes = c("_total", "_urb_rur"))
cmp$rel_gap <- (cmp$persons_eu_urb_rur - cmp$persons_eu_total) / cmp$persons_eu_total
cat(sprintf("\nWrote %d rasters to %s\n", nrow(inv), out_dir))
cat(sprintf("Inventory: %s\n", inv_file))
cat(sprintf("Max |urban + rural - total| / total (Europe box): %.2e\n", max(abs(cmp$rel_gap))))
print(cmp[cmp$year %in% c(2000, 2050, 2100), c("scenario", "year", "persons_eu_total", "rel_gap")],
      row.names = FALSE)
