# Regression test: get_biodiversity() counts the area it cannot assess instead of dropping it without notice,
# and stops on periods that are not 10 years apart. SYNTHETIC fixture (a tiny master mapping written to a temp
# file; the package's own datasets for SimUs 1 and 3). Run from the package root:
#   Rscript tests/test_get_biodiversity_coverage.R
# Old code: no coverage table; cell 3 (no SimU) silently left out of BII; 5-year periods ran without error.
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(stringr); library(data.table); library(arrow) })
pkgload::load_all(".", quiet = TRUE)

# Cells 1 and 2 map to SimUs 1 and 3 of the package data; cell 3 maps to no SimU (outside the SimU datasets).
mg <- data.table(GLOB_SimUID = c("1", "3", "GLOB_NA"), EEA_10kmID = c(1L, 2L, 3L), GLOB_5arcminID_area_km2 = c(100, 100, 100))
map_file <- tempfile(fileext = ".parquet"); write_parquet(mg, map_file)

mk <- function(years) {
  d <- expand.grid(ns = 1:3, year = years, stringsAsFactors = FALSE)
  rbind(transform(d, from_class = "CRP|ARA", to_class = "CRP|ARA", value = 60),
        transform(d, from_class = "ONV",     to_class = "ONV",     value = 40)) %>%
    mutate(Ns_reg = "DEU")
}
run <- function(years) {
  lu <- suppressWarnings(suppressMessages(get_abdlnd(mk(years), LUmapping = "AGMIP")))
  suppressWarnings(suppressMessages(capture.output(r <- get_biodiversity(lu, scen = "base", get_bii = TRUE, get_csar = TRUE,
                                                                     LUmapping = "AGMIP", resolution = "EEA_10kmID",
                                                                     path_mapping = map_file))))
  r
}

n_ok <- 0L
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); n_ok <<- n_ok + 1L; cat("  ok -", msg, "\n") }

r <- run(c(2030, 2040))
cv <- as.data.table(r$coverage)
print(cv)
check(!is.null(r$coverage) && nrow(cv) == 3, "coverage table returned for each period (start state 2020, 2030, 2040)")
check(all(abs(cv$area_km2 - 300) < 1e-9), "area in = 300 km2 per period")
check(all(abs(cv$no_forest_share_km2 - 100) < 1e-9), "cell 3 (100 km2) counted as without forest share")
check(all(abs(cv$bii_area_km2 - 200) < 1e-6), "BII covers the other 200 km2")
check(all(abs(cv$csar_area_km2 + cv$eco_no_cf_km2 + cv$outside_ecoregions_km2 - cv$area_km2) < 1e-6),
      "cSAR ledger closes: assessed + ecoregions without factors + outside ecoregions = area in")
check(all(cv$outside_ecoregions_km2 >= 100 - 1e-6), "cell 3 counted as outside the ecoregion map")
check(!3L %in% r$bii_simu$ns, "cell 3 has no BII value (none assigned, none invented)")

e <- tryCatch({ run(c(2030, 2035)); NULL }, error = function(e) conditionMessage(e))
check(!is.null(e) && grepl("10 years apart", e), "5-year periods stop (age classes are 10 years)")
cat(sprintf("All %d checks passed (synthetic fixture).\n", n_ok))
