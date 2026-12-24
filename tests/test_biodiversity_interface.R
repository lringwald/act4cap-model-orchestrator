# Tests for the helpers of R/biodiversity_interface.R. SYNTHETIC inputs with hand-computed answers.
# Run from the repository root:  Rscript tests/test_biodiversity_interface.R
suppressPackageStartupMessages({ library(data.table); library(cli) })
source('R/version_labels.R'); source('R/spatial_raster_export.R'); source('R/biodiversity_interface.R')

n_ok <- 0L
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); n_ok <<- n_ok + 1L; cat("  ok -", msg, "\n") }
err <- function(expr) tryCatch({ expr; NA_character_ }, error = function(e) conditionMessage(e))

# 1. Output years keep the start state. The 2026-12 runs have transitions in 2030-2050 (their 2020 rows are all 0)
#    and land use in 2020-2050; the package puts the start state at 2020. Before 2026-12-22 the outputs kept only
#    the transition years, so 2020 was lost and the 2030 changes were set to 0.
check(identical(bio_output_years(c(2030L, 2040L, 2050L), c(2020L, 2030L, 2040L, 2050L)), c(2020L, 2030L, 2040L, 2050L)),
      "start year 2020 kept with the transition years")
check(grepl("no period before", err(bio_output_years(c(2020L, 2030L), c(2020L, 2030L)))),
      "stops when the run has no period before the first transitions (start state would be a year the run does not have)")
check(grepl("period before 2030 in the run is 2025", err(bio_output_years(c(2030L, 2040L), c(2025L, 2030L, 2040L)))),
      "stops when the period before the first transitions is not 10 years earlier")

# 2. Uncovered shares over all regions per period
cv <- data.table(REGION = c("A", "B", "A", "B"), times = c(2020, 2020, 2030, 2030), area_km2 = c(100, 300, 100, 300),
                 bii_area_km2 = c(90, 300, 100, 300), outside_ecoregions_km2 = c(0, 6, 0, 2), eco_no_cf_km2 = c(2, 0, 0, 0))
u <- bio_uncovered_shares(cv)
check(isTRUE(all.equal(u[times == 2020, bii_uncovered_share], 10 / 400)), "BII uncovered share 2020 = 10/400")
check(isTRUE(all.equal(u[times == 2020, csar_uncovered_share], 8 / 400)), "cSAR uncovered share 2020 = 8/400")
check(isTRUE(all.equal(u[times == 2030, csar_uncovered_share], 2 / 400)), "cSAR uncovered share 2030 = 2/400")

# 2b. Outside-model land (*_other) is taken out and reported; a class change into or out of it stops
lt <- data.table(ns = c(1L, 1L, 2L, 2L, 3L, 3L), Ns_reg = c("A", "A", "C", "C", "B", "B"), year = c(2030L, 2040L, 2030L, 2040L, 2030L, 2040L),
                 from_class = c("GRS", "GRS", "GRS_other", "GRS_other", "ONV_other", "ONV_other"),
                 to_class = c("ONV", "GRS", "GRS_other", "GRS_other", "ONV_other", "ONV_other"), value = c(10, 10, 5, 5, 7, 7))
o <- bio_outside_model(lt)
check(nrow(o$model) == 2L && !any(grepl("_other$", c(o$model$from_class, o$model$to_class))), "outside-model rows taken out")
check(identical(o$classes, c("GRS_other", "ONV_other")), "outside-model classes listed")
check(isTRUE(all.equal(o$outside[year == 2020L][order(Ns_reg), outside_model_km2], c(7, 5))), "outside-model area at the start year 2020 per region (B, C)")
check(isTRUE(all.equal(o$outside[year == 2040L, sum(outside_model_km2)], 12)), "outside-model area in 2040")
check(nrow(bio_outside_model(lt[!grepl("_other", from_class)])$outside) == 0L, "no outside-model land: empty table")
lt2 <- copy(lt); lt2[3, to_class := "CRP|ARA|WHT"]
check(grepl("must stay unchanged", err(bio_outside_model(lt2))), "class change out of *_other land stops")
lt3 <- copy(lt); lt3[1, to_class := "GRS_other"]
check(grepl("must stay unchanged", err(bio_outside_model(lt3))), "class change into *_other land stops")
# a region is either in the model or outside it: *_other land next to model land in one region stops (MAGNET GBR 2026-12-23)
lt4 <- rbind(lt, data.table(ns = 4L, Ns_reg = "C", year = c(2030L, 2040L), from_class = "CRP|ARA", to_class = "CRP|ARA", value = 3))
e4 <- err(bio_outside_model(lt4))
check(grepl("hold both outside-model", e4) && grepl("C CRP\\|ARA \\(3 km2\\)", e4), "region with *_other and model land stops, naming region, class and area")

# 3. Package fingerprint changes when code, data or the vendor record change
tmp <- file.path(tempdir(), "ACT4CAPbiodiversity"); unlink(tmp, recursive = TRUE)
dir.create(file.path(tmp, "R"), recursive = TRUE); dir.create(file.path(tmp, "data"))
writeLines("Package: x", file.path(tmp, "DESCRIPTION")); writeLines("", file.path(tmp, "NAMESPACE"))
writeLines("upstream_commit: abc", file.path(tmp, ".vendor_commit"))
writeLines("f <- function() 1", file.path(tmp, "R", "a.R")); x <- 1; save(x, file = file.path(tmp, "data", "x.rda"))
fp0 <- bio_pkg_fingerprint(tmp)$fingerprint
check(identical(bio_pkg_fingerprint(tmp)$fingerprint, fp0), "fingerprint is stable")
writeLines("f <- function() 2", file.path(tmp, "R", "a.R"))
fp1 <- bio_pkg_fingerprint(tmp)$fingerprint
check(!identical(fp1, fp0), "fingerprint changes with the code")
x <- 2; save(x, file = file.path(tmp, "data", "x.rda"))
check(!identical(bio_pkg_fingerprint(tmp)$fingerprint, fp1), "fingerprint changes with a dataset")
unlink(file.path(tmp, ".vendor_commit"))
check(grepl("missing in the vendored package", err(bio_pkg_fingerprint(tmp))), "missing .vendor_commit stops")

# 4. The vendored package itself has a vendor record
check(file.exists("vendor/ACT4CAPbiodiversity/.vendor_commit"), "vendor/ACT4CAPbiodiversity/.vendor_commit exists")
check(any(grepl("^upstream_commit: [0-9a-f]{40}", readLines("vendor/ACT4CAPbiodiversity/.vendor_commit"))),
      ".vendor_commit names a full upstream commit")
# 5. Cell ids of the downscaling units: '<cell>_<ISO3>' (runs with the GAMBLE prior) -> cell id per region
err_msg <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
u <- data.table(Ns_reg = c("AUT", "AUT", "BLX", "BLX", "BLX"), year = 2030L, lu = "GRS",
                ns = c("100538_AUT", "100539_AUT", "89790_BEL", "89790_LUX", "89791_BEL"), value = c(1, 2, 0.4, 0.6, 3),
                downscaling_area_flag = 0L)
r <- bio_cell_ids(u, "x.parquet")
check(is.integer(r$ns) && identical(sort(r$ns), c(89790L, 89791L, 100538L, 100539L)), "suffixes are dropped to integer cell ids")
check(isTRUE(all.equal(r[Ns_reg == "BLX" & ns == 89790L, value], 1)), "parts of one cell in one region are added up (BLX: BEL + LUX)")
check(isTRUE(all.equal(sum(r$value), sum(u$value))), "the total area is kept")
num <- data.table(Ns_reg = "AUT", year = 2030L, lu = "GRS", ns = 100538L, value = 1)
check(identical(bio_cell_ids(num, "x.parquet"), num), "numeric cell ids pass unchanged")
check(grepl("neither", err_msg(bio_cell_ids(data.table(Ns_reg = "AUT", ns = "100538-AUT", value = 1), "x.parquet"))), "ids in another form stop")
check(grepl("more than one region", err_msg(bio_cell_ids(data.table(Ns_reg = c("AUT", "DEU"), ns = c("1_AUT", "2_AUT"), value = 1), "x.parquet"))),
      "a country suffix in two regions stops")

cat(sprintf("All %d checks passed (synthetic fixtures).\n", n_ok))
