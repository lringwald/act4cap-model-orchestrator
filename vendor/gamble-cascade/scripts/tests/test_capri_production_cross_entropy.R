# ==============================================================================
# test_capri_production_cross_entropy.R
# Test suite for BMLEH_Los1 CAPRI cross-entropy production downscaling
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(testthat)
  library(cli)   # loaded here, so its build-version warning does not land inside a test
})

cat("\n--- Running Tests: BMLEH_Los1 CAPRI Cross-Entropy Production Downscaling ---\n")

# 1. Test Config has yield_downscale_method set
test_that("1. BMLEH_Los1 config has yield_downscale_method enabled and resolves a grid mapping", {
  source("pipelines/BMLEH_Los1_CAPRI/config.R")
  expect_true(exists("current_model_cfg"))
  expect_equal(current_model_cfg$yield_downscale_method, "cross_entropy")
  expect_true(is.character(current_model_cfg$grid_mapping_file))   # "" = newest vintage by name
})

# 2. Test Yield Index Grid Loader (real data: the master mapping the pipeline resolves, Germany).
# Skips, rather than passes on the loader's 1.0 fallback, when the mapping or the yield source is missing.
test_that("2. load_or_create_yield_index_grid produces valid spatial index table", {
  source("pipelines/BMLEH_Los1_CAPRI/process_CAPRI_production_downscaling.R")   # sources capri_grid_caches.R
  expect_true(exists("load_or_create_yield_index_grid"))
  if (!exists("resolve_grid_mapping_file", mode = "function")) source("scripts/core/grid_mapping.R")

  mapping_file <- tryCatch(resolve_grid_mapping_file(), error = function(e) NA_character_)
  if (is.na(mapping_file)) skip("Master mapping not available locally.")
  yield_file <- if (!is.null(current_model_cfg$yield_index_source)) current_model_cfg$yield_index_source else
    "data/02_intermediate/EQ_yield_index_1km_mapped.rds"
  if (!file.exists(yield_file)) skip("Yield index source not available locally.")

  # Cache in a temporary directory, so the test neither reads nor leaves a pipeline cache.
  old_paths <- if (exists("paths", envir = globalenv())) get("paths", envir = globalenv()) else NULL
  tmp_dir <- file.path(tempdir(), "test_capri_grid_caches")
  unlink(tmp_dir, recursive = TRUE)
  assign("paths", list(intermediate_dir = tmp_dir), envir = globalenv())
  on.exit({
    if (is.null(old_paths)) rm("paths", envir = globalenv()) else assign("paths", old_paths, envir = globalenv())
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  y_grid <- expect_no_warning(load_or_create_yield_index_grid(pixel_res = 5, pixel_intersect_col = "NUTS3", country_filter = "DE"))
  expect_true(is.data.table(y_grid))
  expect_named(y_grid, c("ns", "yield_index"))
  expect_false(anyDuplicated(y_grid$ns) > 0)
  expect_gt(nrow(y_grid), 1000)
  expect_true(all(grepl("_DE", y_grid$ns)))          # Germany only (old caches held e.g. ..._NL422)
  expect_false(anyNA(y_grid$yield_index))
  expect_false(any(is.nan(y_grid$yield_index)))
  expect_gte(min(y_grid$yield_index), 0.1)
  expect_lte(max(y_grid$yield_index), 3.0)

  # Cached under a name keyed by the mapping vintage; the second call reads it back unchanged.
  cache_file <- capri_grid_cache_file("yield_index_grid", 5, "NUTS3", "DE", mapping_file)
  expect_true(file.exists(cache_file))
  expect_match(basename(cache_file), sub("\\.(parquet|rds)$", "", basename(mapping_file)), fixed = TRUE)
  expect_equal(load_or_create_yield_index_grid(5, "NUTS3", "DE"), y_grid, check.attributes = FALSE)

  cat(sprintf("   Yield grid (%s): %d pixels, mean index = %.3f, min = %.3f, max = %.3f\n", basename(mapping_file),
              nrow(y_grid), mean(y_grid$yield_index), min(y_grid$yield_index), max(y_grid$yield_index)))
})

# 3. Test Cross-Entropy Calibration Balance and Bounds
test_that("3. Cross-entropy production downscaling matches regional targets exactly", {
  source("scripts/core/align_production_cross_entropy.R")
  
  # Create synthetic test dataset mimicking CAPRI crop downscaling in Germany
  set.seed(42)
  n <- 50
  test_dt <- data.table(
    ns = paste0("cell_", 1:n),
    CAPRI_NUTS = rep(c("DE110000", "DE210000"), each = n / 2),
    CAPRI_activity = "SWHE",
    scenario = "NoShockdefaulta",
    year = 2025L,
    area_km2 = runif(n, 0.1, 5.0),
    YILD = rep(c(6500, 7200), each = n / 2), # kg/ha
    yield_index = runif(n, 0.7, 1.3)
  )
  
  test_dt[, Y_R := YILD / 10] # 650 and 720 t/km2
  test_dt[, yield_prior := Y_R * yield_index]
  test_dt[, target_prod_t := sum(area_km2 * Y_R), by = .(CAPRI_NUTS, CAPRI_activity, scenario, year)]
  
  target_DE11 <- test_dt[CAPRI_NUTS == "DE110000"]$target_prod_t[1]
  target_DE21 <- test_dt[CAPRI_NUTS == "DE210000"]$target_prod_t[1]
  
  diag <- align_production_cross_entropy_dt(
    dt = test_dt,
    area_col = "area_km2",
    yield_exo_col = "yield_prior",
    target_prod_col = "target_prod_t",
    group_cols = c("CAPRI_NUTS", "CAPRI_activity", "scenario", "year"),
    out_yield_col = "yield_t_km2",
    out_prod_col = "prod_t",
    w = 0.7,
    c_min = 0.2,
    c_max = 3.5
  )
  
  achieved_DE11 <- sum(test_dt[CAPRI_NUTS == "DE110000"]$prod_t)
  achieved_DE21 <- sum(test_dt[CAPRI_NUTS == "DE210000"]$prod_t)
  
  expect_lt(abs(achieved_DE11 - target_DE11) / target_DE11, 1e-7)
  expect_lt(abs(achieved_DE21 - target_DE21) / target_DE21, 1e-7)
  
  # Bounds check: all yields between 0.2*Y_R and 3.5*Y_R
  expect_true(all(test_dt$yield_t_km2 >= 0.2 * test_dt$Y_R))
  expect_true(all(test_dt$yield_t_km2 <= 3.5 * test_dt$Y_R))
  
  # Check variation: yields are NOT flat
  expect_gt(sd(test_dt[CAPRI_NUTS == "DE110000"]$yield_t_km2), 1.0)
  
  cat(sprintf("   Target DE11 = %.2f t | Achieved = %.2f t (rel diff: %.2e)\n",
              target_DE11, achieved_DE11, abs(achieved_DE11 - target_DE11) / target_DE11))
  cat(sprintf("   Target DE21 = %.2f t | Achieved = %.2f t (rel diff: %.2e)\n",
              target_DE21, achieved_DE21, abs(achieved_DE21 - target_DE21) / target_DE21))
  
  # Test cost and revenue scaling by scale_factor
  test_dt[, scale_factor := yield_t_km2 / Y_R]
  test_dt[, Revenue_eur_km2 := 1000 * scale_factor]
  test_dt[, Cost_eur_km2 := 800 * scale_factor]
  test_dt[, Total_COST_EUR := Cost_eur_km2 * area_km2]
  test_dt[, Revenue_EUR := Revenue_eur_km2 * area_km2]
  test_dt[, Profit_EUR := Revenue_EUR - Total_COST_EUR]
  
  # High yield pixel should have proportionally higher cost and revenue
  hi_pix <- test_dt[which.max(scale_factor)]
  lo_pix <- test_dt[which.min(scale_factor)]
  expect_gt(hi_pix$Cost_eur_km2, lo_pix$Cost_eur_km2)
  expect_gt(hi_pix$Revenue_eur_km2, lo_pix$Revenue_eur_km2)
  expect_gt(hi_pix$Profit_EUR / hi_pix$area_km2, lo_pix$Profit_EUR / lo_pix$area_km2)
})

cat("\nAll tests passed successfully!\n")

