# ===============================================================
# test_results_to_raster_cog.R
# ===============================================================
# results_to_raster() writes Cloud-Optimized GeoTIFFs with a JSON
# sidecar (spatial rulebook, Principle 8). Run from the repository root:
#   Rscript scripts/tests/test_results_to_raster_cog.R
# ===============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(terra)
  library(cli)
  library(testthat)
})

source("scripts/core/results_to_raster.R")

d <- file.path(tempdir(), "r2r_test"); dir.create(d, showWarnings = FALSE)
unlink(list.files(d, full.names = TRUE))
tmpl <- rast(nrows = 40, ncols = 40, crs = "EPSG:3035", extent = ext(4e6, 4.2e6, 3e6, 3.2e6))
values(tmpl) <- seq_len(ncell(tmpl)); tmpl[1:40] <- NA       # first row outside the valid area
res <- data.table(ns = rep(c("41", "42", "900"), 2), times = rep(c(2020L, 2030L), each = 3),
                  lu = c("Cropland_other", "Forests", "Forests", "Cropland_other", "Forests", "Forests"),
                  value = c(10, 25, 5, 9, 26, 5))
quiet <- function(expr) invisible(capture.output(suppressMessages(expr)))
read_sidecar <- function(path) jsonlite::fromJSON(paste0(path, ".json"), simplifyVector = FALSE)

test_that("rasters are COGs with NoData, named bands and preserved values", {
  f <- file.path(d, "lu.tif")
  quiet(r <- results_to_raster(copy(res), tmpl, class_col = "lu", output_path = f, value_type = "area", units = "km2"))
  info <- terra::describe(f)
  expect_true(any(grepl("LAYOUT=COG", info)))
  expect_true(any(grepl("NoData Value=-9999", info)))
  expect_identical(names(r), c("2020_Cropland_other", "2020_Forests", "2030_Cropland_other", "2030_Forests"))
  expect_equal(global(r[["2030_Forests"]], "sum", na.rm = TRUE)[1, 1], 31)
  expect_true(is.na(values(r[["2020_Forests"]])[1]))
})

test_that("the sidecar is complete, matches the file, and leaves unknown fields null", {
  f <- file.path(d, "lu_sc.tif"); ct <- file.path(d, "classes.csv")
  fwrite(data.table(class = c("Cropland_other", "Forests", "Urban")), ct)
  quiet(results_to_raster(copy(res), tmpl, class_col = "lu", output_path = f, value_type = "area", units = "km2",
                          metadata = list(product = "DS_test_lu", scenario = "S1", class_table = ct)))
  sc <- read_sidecar(f)
  expect_true(all(c("schema_version", "identity", "content", "spatial", "legend", "lineage",
                    "uncertainty", "validation", "software", "terms") %in% names(sc)))
  expect_identical(sc$identity$checksum$value, digest::digest(file = f, algo = "sha256"))
  expect_identical(sc$content$bands[[1]][c("name", "class", "period", "units")],
                   list(name = "2020_Cropland_other", class = "Cropland_other", period = "2020", units = "km2"))
  expect_identical(unlist(sc$content$period), c("2020", "2030"))
  expect_identical(sc$spatial$crs_code, "EPSG:3035")
  expect_identical(sc$spatial$overview_resampling, "AVERAGE")
  expect_identical(sc$legend$class_table, "classes.csv")
  expect_null(sc$terms$licence); expect_null(sc$identity$version); expect_null(sc$lineage$run_id)
  expect_identical(sc$uncertainty$mode, "declared_point_estimate")
  expect_true(all(c("gdal", "proj", "geos") %in% names(sc$software)))
})

test_that("a class missing from the class table stops before writing", {
  ct <- file.path(d, "classes_short.csv"); fwrite(data.table(class = "Forests"), ct)
  f <- file.path(d, "bad.tif")
  expect_error(quiet(results_to_raster(copy(res), tmpl, class_col = "lu", output_path = f,
                                       metadata = list(class_table = ct))), "missing from the class table")
  expect_false(file.exists(f))
})

test_that("categories use NEAREST overviews; defaults do not guess units", {
  f <- file.path(d, "cat.tif")
  quiet(results_to_raster(copy(res[times == 2020][, times := NULL]), tmpl, class_col = "lu",
                          output_path = f, value_type = "category"))
  sc <- read_sidecar(f)
  expect_identical(sc$spatial$overview_resampling, "NEAREST")
  expect_null(sc$content$bands[[1]]$units)
  expect_null(sc$content$bands[[1]]$period)
  f2 <- file.path(d, "defaults.tif")
  quiet(results_to_raster(copy(res), tmpl, class_col = "lu", output_path = f2))
  expect_identical(read_sidecar(f2)$content$bands[[1]]$value_type, "other")
})
