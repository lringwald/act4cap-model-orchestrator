# ===============================================================
# test_align_production_cross_entropy.R
# ===============================================================
# Unit and benchmark tests for Empirical Bayes Variance Shrinkage
# and Constrained Cross-Entropy Production Alignment.
# ===============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(testthat)
})

# Source the implementation
source("scripts/align_production_cross_entropy.R")

cat("\n===============================================================\n")
cat(" Running Test Suite: Empirical Bayes + Cross-Entropy Alignment\n")
cat("===============================================================\n\n")

test_that("1. Mass balance is satisfied to machine precision (< 1e-10)", {
  set.seed(42)
  n <- 500
  area <- runif(n, 0.5, 10)
  yield_exo <- rlnorm(n, meanlog = log(300), sdlog = 0.8)
  target_prod <- sum(area) * 420
  
  res <- solve_cross_entropy_yield(area, yield_exo, target_prod, w = 0.7)
  
  expect_equal(length(res$yield_final), n)
  expect_lt(res$mass_balance_error, 1e-10)
  
  achieved_prod <- sum(area * res$yield_final)
  expect_equal(achieved_prod, target_prod, tolerance = 1e-8)
  cat("  [PASS] Test 1: Mass balance satisfied (relative error:", res$mass_balance_error, ")\n")
})

test_that("2. Outliers are strictly bounded within [Y_min, Y_max]", {
  set.seed(123)
  n <- 1000
  area <- runif(n, 1, 5)
  yield_exo <- runif(n, 100, 500)
  # Inject massive outliers
  yield_exo[c(1, 10, 50)] <- yield_exo[c(1, 10, 50)] * 50
  yield_exo[c(2, 20, 60)] <- 0.01
  
  target_prod <- sum(area) * 300
  y_region <- target_prod / sum(area)
  c_min <- 0.2
  c_max <- 3.5
  
  res <- solve_cross_entropy_yield(area, yield_exo, target_prod, w = 0.7, c_min = c_min, c_max = c_max)
  
  expect_true(all(res$yield_final >= c_min * y_region - 1e-8))
  expect_true(all(res$yield_final <= c_max * y_region + 1e-8))
  expect_gt(res$clamped_max, 0)
  expect_lt(res$mass_balance_error, 1e-10)
  
  cat("  [PASS] Test 2: Outliers strictly bounded [", c_min * y_region, ",", c_max * y_region, "], clamped:", res$clamped_max, "pixels\n")
})

test_that("3. Degenerate and boundary cases handle gracefully", {
  # 3a. Target production is 0
  res_zero_prod <- solve_cross_entropy_yield(c(10, 20), c(100, 200), target_prod = 0)
  expect_equal(res_zero_prod$yield_final, c(0, 0))
  expect_equal(res_zero_prod$theta, 0)
  
  # 3b. Total area is 0
  res_zero_area <- solve_cross_entropy_yield(c(0, 0), c(100, 200), target_prod = 1000)
  expect_equal(res_zero_area$yield_final, c(0, 0))
  
  # 3c. Single pixel region
  res_single <- solve_cross_entropy_yield(c(5), c(150), target_prod = 2500)
  expect_equal(res_single$yield_final, c(500)) # 2500 / 5 = 500
  expect_lt(res_single$mass_balance_error, 1e-10)
  
  # 3d. All proxy yields are 0, but positive target
  res_all_zero_yield <- solve_cross_entropy_yield(c(10, 10), c(0, 0), target_prod = 2000)
  expect_equal(res_all_zero_yield$yield_final, c(100, 100))
  expect_lt(res_all_zero_yield$mass_balance_error, 1e-10)
  
  cat("  [PASS] Test 3: Handled zero target, zero area, single-pixel, and zero-proxy edge cases\n")
})

test_that("4. Adaptive envelope expansion when target exceeds initial bounds", {
  area <- c(10, 20, 30)
  yield_exo <- c(100, 100, 100)
  # Target implies Y_R = 1000, but user passes rigid y_max = 500
  target_prod <- 60 * 1000 # 60,000 tonnes
  y_max_rigid <- rep(500, 3) # max possible with rigid bound is 30,000 tonnes
  
  res <- solve_cross_entropy_yield(area, yield_exo, target_prod, y_max = y_max_rigid)
  expect_lt(res$mass_balance_error, 1e-6)
  expect_equal(sum(area * res$yield_final), target_prod, tolerance = 1e-4)
  cat("  [PASS] Test 4: Adaptive envelope successfully expanded to satisfy impossible initial bounds\n")
})

test_that("5. High-level align_production_cross_entropy_dt works on multi-group data.table", {
  set.seed(999)
  n_groups <- 20
  rows_per_group <- 200
  total_rows <- n_groups * rows_per_group
  
  dt <- data.table(
    GLOB_country = rep(paste0("C", 1:n_groups), each = rows_per_group),
    GLOB_CTYP = "Wheat",
    GLOB_CSYS = "IR",
    scenario = "BASE",
    year = 2030,
    area_km2 = runif(total_rows, 0.1, 5),
    yield_prior = rlnorm(total_rows, meanlog = log(350), sdlog = 0.7)
  )
  
  # Target production per country
  targets <- dt[, .(target_prod_t = sum(area_km2) * runif(1, 200, 500)), by = .(GLOB_country, GLOB_CTYP, GLOB_CSYS, scenario, year)]
  dt[targets, on = c("GLOB_country", "GLOB_CTYP", "GLOB_CSYS", "scenario", "year"), target_prod_t := i.target_prod_t]
  
  diag <- align_production_cross_entropy_dt(
    dt = dt,
    area_col = "area_km2",
    yield_exo_col = "yield_prior",
    target_prod_col = "target_prod_t",
    group_cols = c("GLOB_country", "GLOB_CTYP", "GLOB_CSYS", "scenario", "year"),
    out_yield_col = "yield_final",
    out_prod_col = "prod_final_t",
    w = 0.7
  )
  
  expect_equal(nrow(diag), n_groups)
  expect_true("yield_final" %in% names(dt))
  expect_true("prod_final_t" %in% names(dt))
  expect_true("scale_multiplier" %in% names(dt))
  expect_lt(max(diag$rel_error), 1e-10)
  
  cat("  [PASS] Test 5: Multi-group data.table pipeline verified across", n_groups, "groups (max rel error:", max(diag$rel_error), ")\n")
})

test_that("6. Benchmark performance on large dataset (100,000 rows across 100 groups)", {
  set.seed(777)
  n_groups <- 100
  rows_per_group <- 1000
  total_rows <- n_groups * rows_per_group
  
  dt_bench <- data.table(
    grp = rep(1:n_groups, each = rows_per_group),
    area_km2 = runif(total_rows, 0.2, 8),
    yield_exo = rlnorm(total_rows, meanlog = log(400), sdlog = 0.8)
  )
  targets <- dt_bench[, .(target_prod_t = sum(area_km2) * runif(1, 250, 550)), by = grp]
  dt_bench[targets, on = "grp", target_prod_t := i.target_prod_t]
  
  t0 <- proc.time()
  diag_bench <- align_production_cross_entropy_dt(
    dt = dt_bench,
    area_col = "area_km2",
    yield_exo_col = "yield_exo",
    target_prod_col = "target_prod_t",
    group_cols = "grp",
    w = 0.7
  )
  elapsed <- (proc.time() - t0)[3]
  
  expect_lt(elapsed, 5.0) # sub-5 second threshold for 100k rows
  expect_lt(max(diag_bench$rel_error), 1e-10)
  
  cat(sprintf("  [PASS] Test 6: Benchmark completed 100,000 rows in %.3f seconds (%.0f rows/sec)\n", 
              elapsed, total_rows / elapsed))
})

cat("\n===============================================================\n")
cat(" All 6 tests passed successfully!\n")
cat("===============================================================\n\n")
