#!/usr/bin/env Rscript
# =========================================================================
# download_ssp_pop_sedac.R
# Downloads Gao et al. 1km SSP Population Grids from NASA SEDAC
# Dataset DOI: 10.7927/q7z9-9r69
# =========================================================================

suppressPackageStartupMessages({
  library(curl)
  library(terra)
})
# Earthdata Login: credentials come from ~/.netrc or EARTHDATA_USER /
# EARTHDATA_PASS (see scripts/core/earthdata_download.R). Never put them here.
source("scripts/core/earthdata_download.R")

# --- 1. Settings ---
dest_dir <- "data/01_raw/ssp_population_sedac"
if (!dir.exists(dest_dir)) dir.create(dest_dir, recursive = TRUE)

# Increase timeout for large files
options(timeout = 7200)

# Bounding Box for Europe & UK
aoi_ext <- ext(-12.0, 35.0, 34.0, 72.0)

# Target SSPs to download
ssps <- c("ssp1", "ssp2", "ssp3", "ssp4", "ssp5")

# --- 2. Define Download Function ---
# SEDAC's own site was retired; the archive now lives on data.earthdata.nasa.gov
# (CMR collection C3540932167-ESDIS). Projection archives are named
# "...-rev01-proj-<ssp>-geotiff.zip" in CMR.
# KNOWN PROVIDER ISSUE (checked 2026-11-26): every granule of this collection
# links to "...-byr-geotiff.zip", and the "-proj-<ssp>-geotiff.zip" URLs
# return HTTP 404. Until NASA fixes the archive, the downloads below fail
# (reported per SSP). Report to SEDAC user services rather than using mirrors.
download_sedac <- function(ssp, dest_folder) {
  product  <- "popdynamics-1-km-downscaled-pop-base-year-projection-ssp-2000-2100-rev01"
  base_url <- file.path("https://data.earthdata.nasa.gov/nasa-earth/human-dimensions/sedac-root/downloads/data/popdynamics", product)
  filename <- sprintf("%s-proj-%s-geotiff.zip", product, ssp)
  path <- earthdata_download(file.path(base_url, filename), file.path(dest_folder, filename))
  if (is.null(path)) cat(sprintf("  Failed to download %s.\n", filename))
  path
}

# --- 3. Execute Downloads and Crop ---
cat("\n--- Downloading SSP Population (1km) from SEDAC ---\n")

for (ssp in ssps) {
  cat(sprintf("\nProcessing %s...\n", toupper(ssp)))
  
  zip_file <- download_sedac(ssp, dest_dir)
  
  if (!is.null(zip_file) && file.exists(zip_file)) {
    cat(sprintf("  Extracting %s...\n", basename(zip_file)))
    
    contents <- unzip(zip_file, list = TRUE)
    tif_files <- contents$Name[grepl("\\.tif$", contents$Name, ignore.case = TRUE)]
    
    if (length(tif_files) > 0) {
      # Unzip
      unzip(zip_file, files = tif_files, exdir = dest_dir)
      
      # Crop
      for (f in tif_files) {
        extracted_path <- file.path(dest_dir, f)
        
        # Flatten directory structure if zip contains folders
        out_name <- paste0("EU_", basename(f)) 
        out_path <- file.path(dest_dir, out_name)
        
        if (!file.exists(out_path)) {
          cat(sprintf("    Cropping %s to Europe Extent...\n", basename(f)))
          try({
            r <- rast(extracted_path)
            r_crop <- crop(r, aoi_ext)
            writeRaster(r_crop, out_path, overwrite = TRUE, gdal=c("COMPRESS=LZW"))
          })
        }
        
        # Remove uncompressed original
        if (file.exists(extracted_path)) file.remove(extracted_path)
      }
    }
  }
}

cat("\nDone processing SEDAC SSP Population grids.\n")
