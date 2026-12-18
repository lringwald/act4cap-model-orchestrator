# ==============================================================================
# test_grid_mapping_resolver.R
# resolve_grid_mapping_file() (scripts/core/grid_mapping.R): the newest master mapping vintage by name,
# unless config.R names one (user decision 2026-12-01). Synthetic fixture directory; run from the repo root:
#   Rscript scripts/tests/test_grid_mapping_resolver.R
# ==============================================================================

suppressPackageStartupMessages(library(testthat))
source("scripts/core/grid_mapping.R")

fx <- file.path(tempdir(), "test_grid_mapping_resolver")
unlink(fx, recursive = TRUE); dir.create(fx)
touch <- function(n) { writeLines("x", file.path(fx, n)); invisible(file.path(fx, n)) }
# vintages, letter suffixes, an .rds copy, sidecars and a stray name that must never be chosen
for (n in c("one_kmID_master_mapping_2026-05-28.parquet", "one_kmID_master_mapping_2026-05-28.rds",
            "one_kmID_master_mapping_2026-08-12.parquet", "one_kmID_master_mapping_2026-11-27b.parquet",
            "one_kmID_master_mapping_2026-11-27c.parquet", "one_kmID_master_mapping_2026-11-27c_manifest.json",
            "one_kmID_master_mapping_2026-11-27c_recodes.csv", "one_kmID_master_mapping_2026-11-27d_build.log",
            "one_kmID_master_mapping_test.parquet", "one_kmID_master_mapping_2026-12-31_diff_vs_2026-11-27c.csv"))
  touch(n)
# modification time must not matter: make an old vintage the most recently modified file
Sys.setFileTime(file.path(fx, "one_kmID_master_mapping_2026-05-28.parquet"), Sys.time() + 3600)

test_that("newest vintage by name when nothing is named", {
  expect_equal(basename(latest_grid_mapping_file(fx)), "one_kmID_master_mapping_2026-11-27c.parquet")
  expect_equal(basename(suppressMessages(resolve_grid_mapping_file(spec = "", aux_dir = fx))),
               "one_kmID_master_mapping_2026-11-27c.parquet")
  expect_message(resolve_grid_mapping_file(spec = "", aux_dir = fx), "newest by name")
})

test_that("letter suffixes sort after the plain date", {
  d <- file.path(tempdir(), "test_grid_mapping_resolver_b"); unlink(d, recursive = TRUE); dir.create(d)
  for (n in c("one_kmID_master_mapping_2026-11-27.parquet", "one_kmID_master_mapping_2026-11-27b.parquet"))
    writeLines("x", file.path(d, n))
  expect_equal(basename(latest_grid_mapping_file(d)), "one_kmID_master_mapping_2026-11-27b.parquet")
  unlink(d, recursive = TRUE)
})

test_that("a file named in the config wins, and a missing one stops", {
  expect_equal(basename(suppressMessages(resolve_grid_mapping_file(spec = "one_kmID_master_mapping_2026-08-12.parquet", aux_dir = fx))),
               "one_kmID_master_mapping_2026-08-12.parquet")
  expect_message(resolve_grid_mapping_file(spec = "one_kmID_master_mapping_2026-08-12.parquet", aux_dir = fx), "named in config")
  expect_error(resolve_grid_mapping_file(spec = "one_kmID_master_mapping_2099-01-01.parquet", aux_dir = fx), "not found")
})

test_that("the config is read when no spec is passed", {
  current_model_cfg <<- list(grid_mapping_file = "one_kmID_master_mapping_2026-11-27b.parquet")
  on.exit(rm("current_model_cfg", envir = globalenv()))
  expect_equal(basename(suppressMessages(resolve_grid_mapping_file(aux_dir = fx))), "one_kmID_master_mapping_2026-11-27b.parquet")
  current_model_cfg$grid_mapping_file <<- ""
  expect_equal(basename(suppressMessages(resolve_grid_mapping_file(aux_dir = fx))), "one_kmID_master_mapping_2026-11-27c.parquet")
})

test_that("no vintage in the directory stops", {
  d <- file.path(tempdir(), "test_grid_mapping_resolver_empty"); unlink(d, recursive = TRUE); dir.create(d)
  writeLines("x", file.path(d, "one_kmID_master_mapping_2026-11-27c_manifest.json"))
  expect_true(is.na(latest_grid_mapping_file(d)))
  expect_error(resolve_grid_mapping_file(spec = "", aux_dir = d), "no master mapping")
  unlink(d, recursive = TRUE)
})

unlink(fx, recursive = TRUE)
cat("\nAll grid-mapping resolver tests passed.\n")
