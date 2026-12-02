# ===============================================================
# test_agmip_land_legend.R
# Regression tests for the AgMIP land legend (project decision 2026-12-02).
# All data below are SYNTHETIC fixtures with hand-computed answers.
#
# Run from the gamble-cascade root:
#   Rscript pipelines/AGMIP/test_agmip_land_legend.R
# ===============================================================
suppressPackageStartupMessages({ library(data.table); library(cli) })

here <- if (file.exists("pipelines/AGMIP/agmip_land_legend.R")) "pipelines/AGMIP" else "."
source(file.path(here, "agmip_land_legend.R"))
source(file.path(here, "compute_agmip_multi_cropping_index.R"))

n_ok <- 0L
check <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE)
  n_ok <<- n_ok + 1L
  cat("  ok -", msg, "\n")
}
expect_error <- function(expr, pattern, msg) {
  err <- tryCatch({ force(expr); NULL }, error = function(e) conditionMessage(e))
  check(!is.null(err) && grepl(pattern, err), msg)
}
# Run in an empty folder so no real aux file (e.g. a start-map baseline) is picked up
tmp_wd <- tempfile("agmip_legend_test_"); dir.create(tmp_wd)
old_wd <- setwd(tmp_wd)
on.exit(setwd(old_wd), add = TRUE)

cat("\n[1] NLD aggregate\n")
land <- data.table(model = "capri", region = "deu", Ns_reg = "Germany", scenario = "s", year = 2030L,
                   item = c("nld", "bui", "old", "onv"), area_km2 = c(110, 100, 10, 50))
r <- drop_nld_aggregate(land)
check(!"nld" %in% r$dt_land$item, "NLD is dropped when NLD == BUI + OLD")
check(isTRUE(all.equal(r$dropped$nld_dropped_km2, 110)), "dropped NLD area is reported")
land_bad <- copy(land)[item == "nld", area_km2 := 200]
expect_error(drop_nld_aggregate(land_bad), "double count", "NLD != BUI + OLD stops the run")

cat("\n[2] BUI / OLD: model value if reported, start map otherwise\n")
grid <- CJ(model = c("capri", "magnet"), scenario = "s", year = c(2030L, 2040L))
grid[, `:=`(region = "deu", Ns_reg = "Germany")]
dl <- rbind(
  grid[, .(model, region, Ns_reg, scenario, year, item = "grs", area_km2 = 300)],
  grid[model == "capri", .(model, region, Ns_reg, scenario, year, item = "bui", area_km2 = c(100, 120))],
  grid[model == "capri", .(model, region, Ns_reg, scenario, year, item = "old", area_km2 = 10)]
)
base <- data.table(Ns_reg = "Germany", bui_base_km2 = 90, old_base_km2 = 7)
r <- add_static_start_map_classes(dl, base)
check(isTRUE(all.equal(r$dt_land[model == "capri" & item == "bui"][order(year)]$area_km2, c(100, 120))),
      "CAPRI keeps its own (changing) BUI")
check(nrow(r$dt_land[model == "capri" & item == "bui"]) == 2, "no start-map BUI added for CAPRI (no double count)")
check(isTRUE(all.equal(r$dt_land[model == "magnet" & item == "bui"][order(year)]$area_km2, c(90, 90))),
      "MAGNET gets start-map BUI, constant in every year")
check(isTRUE(all.equal(r$dt_land[model == "magnet" & item == "old"]$area_km2, c(7, 7))),
      "MAGNET gets start-map OLD in every year")
check(identical(sort(r$sources[model == "magnet"]$source), c("start_map_static", "start_map_static")) &&
        all(r$sources[model == "capri"]$source == "model"), "sources table records model vs start map")
expect_error(add_static_start_map_classes(dl, data.table(Ns_reg = "France", bui_base_km2 = 1, old_base_km2 = 1)),
             "lacks", "missing start-map baseline region stops the run")
expect_error(add_static_start_map_classes(dl, NULL), "no column", "missing start-map baseline table stops the run")
dl_gap <- dl[!(model == "capri" & item == "bui" & year == 2040L)]
expect_error(add_static_start_map_classes(dl_gap, base), "not for 1", "a class reported only in some years stops the run")

cat("\n[3] CAPRI crops: CRP|PRM split into FRU / ECP / OTH\n")
# land: agr 100, grs 30 -> crp 70; area crp|prm 20 = ecp 5 + vfn|fru 8 + other 7; crp|ara = 50
mk <- function(model, variable, item, value, years = c(2030L, 2040L))
  CJ(year = years, item = item, sorted = FALSE)[, .(model, region = "deu", country = "Germany", ns_reg = "Germany",
                                                    scenario = "s", year, variable, item,
                                                    value = rep(value, each = 1L, length.out = .N))]
dt_c <- rbind(
  mk("capri", "land", "crp|ara", 50),
  mk("capri", "area", c("wht", "cgr|mai", "vfn|fru", "ecp", "crp|prm"), c(30, 15, 8, 5, 20))
)
lu_c <- data.table(model = "capri", variable = "area",
                   agmip_item = c("wht", "cgr|mai", "vfn|fru", "ecp", "crp|prm"),
                   lum_class = c("Cropland", "Cropland", "Cropland", "Cropland_other", "Cropland_other"),
                   is_aggregate = FALSE)
res <- calculate_agmip_cropping_intensity(dt_c, "capri", lu_c)
t30 <- res$crop_physical_targets[year == 2030L]
v <- setNames(t30$area_km2, t30$lu_class)
check(isTRUE(all.equal(v[["CRP|ARA|WHT"]], 300)) && isTRUE(all.equal(v[["CRP|ARA|CGR|MAI"]], 150)), "arable crops (km2)")
check(isTRUE(all.equal(v[["CRP|ARA|OTH"]], 50)), "CRP|ARA|OTH = arable - crops")
check(isTRUE(all.equal(v[["CRP|PRM|FRU"]], 80)), "CRP|PRM|FRU from vfn|fru")
check(isTRUE(all.equal(v[["CRP|ARA|ECP"]], 50)), "CRP|ARA|ECP from area:ecp, not divided by cropping intensity")
check(isTRUE(all.equal(v[["CRP|PRM|OTH"]], 70)), "CRP|PRM|OTH = crp|prm - ecp - fru")
check(!"CRP|PRM" %in% names(v), "no aggregate CRP|PRM row next to its parts")
check(isTRUE(all.equal(sum(v), 700)), "all CAPRI crop classes sum to crp = agr - grs (70 kha = 700 km2)")
dt_c_bad <- copy(dt_c)[item == "crp|prm", value := 10]
expect_error(calculate_agmip_cropping_intensity(dt_c_bad, "capri", lu_c), "smaller than ECP",
             "crp|prm smaller than ECP + FRU stops the run")

cat("\n[4] GLOBIOM: ECP from land, outside crp\n")
dt_g <- rbind(mk("globiom", "land", c("crp", "ecp"), c(60, 4)), mk("globiom", "area", "wht", 40))
lu_g <- data.table(model = "globiom", variable = "area", agmip_item = "wht", lum_class = "Cropland", is_aggregate = FALSE)
res <- calculate_agmip_cropping_intensity(dt_g, "globiom", lu_g)
t30 <- res$crop_physical_targets[year == 2030L]
v <- setNames(t30$area_km2, t30$lu_class)
check(isTRUE(all.equal(v[["CRP|ARA|WHT"]], 400)) && isTRUE(all.equal(v[["CRP|ARA|OTH"]], 200)),
      "GLOBIOM arable crops + OTH = land:crp")
check(isTRUE(all.equal(v[["CRP|ARA|ECP"]], 40)), "GLOBIOM CRP|ARA|ECP = land:ecp")
check(isTRUE(all.equal(sum(v), 640)), "GLOBIOM cropland total = crp + ecp")

cat("\n[5] No silent crop-list fallback\n")
expect_error(calculate_agmip_cropping_intensity(dt_g, "globiom", lu_g[0]), "refusing to guess",
             "empty legend stops instead of using a hard-coded crop list")

cat(sprintf("\nAll %d checks passed (synthetic fixtures).\n", n_ok))
