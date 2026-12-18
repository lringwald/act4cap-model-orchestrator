# Smoke test for pipelines/BMLEH_Los1_CAPRI/plot_disentangled_income_effects.R
#
# On synthetic policy aggregates (test data only), checks that the figure script
# - reads only the current run's directory (no outputs/ or "latest run" fallback);
# - takes captions, panel labels, bar labels and axis limits from the run's values
#   (nothing tuned to one run is left in the figure);
# - writes its figures into the run directory.
# ggpattern is replaced by a stand-in that draws plain bars when not installed.
#
# Run from the repository root: Rscript scripts/tests/test_plot_disentangled_income_effects.R

suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
repo <- normalizePath(".")
script <- file.path(repo, "pipelines/BMLEH_Los1_CAPRI/plot_disentangled_income_effects.R")

if (!requireNamespace("ggpattern", quietly = TRUE)) {
  lib <- file.path(tempdir(), "stublib"); pkg <- file.path(tempdir(), "ggpattern")
  dir.create(file.path(pkg, "R"), recursive = TRUE, showWarnings = FALSE); dir.create(lib, showWarnings = FALSE)
  writeLines(c("Package: ggpattern", "Version: 0.0.0", "Title: stub", "Description: stub.", "License: MIT",
               "Author: test", "Maintainer: test <t@t.t>", "Imports: ggplot2"), file.path(pkg, "DESCRIPTION"))
  writeLines("export(geom_col_pattern, scale_pattern_manual, scale_pattern_angle_manual)", file.path(pkg, "NAMESPACE"))
  writeLines(c(
    "geom_col_pattern <- function(..., pattern_fill = NULL, pattern_color = NULL, pattern_density = NULL,",
    "                             pattern_spacing = NULL, pattern_key_scale_factor = NULL) ggplot2::geom_col(...)",
    "scale_pattern_manual <- function(...) NULL",
    "scale_pattern_angle_manual <- function(...) NULL"), file.path(pkg, "R", "stub.R"))
  invisible(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(pkg)),
                    stdout = FALSE, stderr = FALSE))
  .libPaths(c(lib, .libPaths()))
}
stopifnot(requireNamespace("ggpattern", quietly = TRUE))

pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}

# Synthetic aggregates; Outside profit per ha rises in scenario b, so one effect is negative
scens <- c("NoShockdefaulta", "SO1_DEdefaulta", "SO1_EU27defaulta")
area <- data.table(scenario = rep(scens, each = 2), Zone = rep(c("Inside", "Outside"), 3),
                   A = c(11.2e6, 4.8e6, 10.56e6, 4.48e6, 10.58e6, 4.49e6),
                   Y = c(500, 450, 380, 390, 400, 470))
df <- rbind(
  area[, .(scenario, Policy_Mask = "Any_Policy", Zone, Indicator = "Ag_Area_ha", Absolute_Value = A)],
  area[, .(scenario, Policy_Mask = "Any_Policy", Zone, Indicator = "Total_Profit_per_ha", Absolute_Value = Y)],
  area[, .(scenario, Policy_Mask = "Any_Policy", Zone, Indicator = "Total_Profit", Absolute_Value = A * Y)]
)

prefix <- "DS_BMLEH_Los1_CAPRI_run_5km_20261104"
run_dir <- file.path(tempfile("pd_"), prefix); dir.create(run_dir, recursive = TRUE)
fwrite(df, file.path(run_dir, "policy_aggregate_indicators.csv"))

run_fig <- function(prefix_arg) {
  env <- new.env(parent = globalenv())
  env$output_prefix <- prefix_arg
  env$paths <- list(output_dir = run_dir)
  old <- setwd(repo); on.exit(setwd(old))
  out <- capture.output(res <- tryCatch({ suppressMessages(suppressWarnings(sys.source(script, envir = env))); "ok" },
                                        error = function(e) e))
  list(res = res, env = env)
}

cat("run context\n")
r0 <- run_fig("DS_BMLEH_Los1_CAPRI_run_5km_20261103")
check("refuses a directory that belongs to another run", inherits(r0$res, "error"))

cat("figure content from the run\n")
r <- run_fig(prefix)
check("script completes", identical(r$res, "ok"))
if (identical(r$res, "ok")) {
  e <- r$env
  al <- e$area_loss
  tot_a <- al[scenario == "SO1_DEdefaulta" & Zone == "Total"]
  # 11.2+4.8 = 16.0 Mio ha baseline; scenario a 15.04 -> -960 Tsd. ha (-6,0 %)
  check("total area change computed (-960 Tsd. ha, -6,0 %)",
        isTRUE(all.equal(tot_a$dArea_kha, 960)) && isTRUE(all.equal(tot_a$rel_dArea, 6)))
  check("caption carries the computed area lines",
        grepl("Szenario a: Gesamt: -960 Tsd. ha (-6,0 %)", e$caption_agg, fixed = TRUE) &&
          grepl("Szenario a: Gesamt: -960 Tsd. ha (-6,0 %)", e$caption_ha, fixed = TRUE))
  check("panel labels carry the computed total change",
        any(grepl("(Gesamtfläche: -6,0 %)", levels(e$dt_decomp$Scenario_DE), fixed = TRUE)))
  neg <- e$dt_long_agg[Value_Mio < 0]
  check("negative values are labelled with a minus sign, not '+-'",
        nrow(neg) > 0 && all(startsWith(neg$Label_Text, "-")) && !any(grepl("+-", e$dt_long_agg$Label_Text, fixed = TRUE)))
  lim <- e$p_agg$scales$get_scales("y")$limits
  check("axis limits contain all bars", lim[1] <= min(e$dt_long_agg$Value_Mio) && lim[2] >= max(e$dt_long_agg$Value_Mio))
  check("figures written into the run directory",
        file.exists(file.path(run_dir, "figures_final_report", "Zerlegung_Einkommenseffekt_nach_Szenario_Aggregat.png")) &&
          file.exists(file.path(run_dir, "figures_final_report", "Zerlegung_Einkommenseffekt_nach_Szenario_Pro_Hektar.png")))
}

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
