# Tests for pipelines/BMLEH_Los1_CAPRI/verify_report_numbers.R and report_objects.R
#
# - the audit needs the run context and refuses a directory of another run;
# - expected values are computed from the run's outputs (no literal "true values"
#   that always pass), and a missing model source is NOT_VERIFIED, not PASS;
# - non-passing checks stop the run unless verify_report_strict = FALSE;
# - compute_income_decomposition() reproduces the formulas of
#   plot_disentangled_income_effects.R.
#
# Run from the repository root: Rscript scripts/tests/test_verify_report_numbers.R

suppressPackageStartupMessages(library(data.table))
repo <- normalizePath(".")
script <- file.path(repo, "pipelines/BMLEH_Los1_CAPRI/verify_report_numbers.R")
objects <- file.path(repo, "pipelines/BMLEH_Los1_CAPRI/report_objects.R")

pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}

# Synthetic policy aggregates (synthetic data, test only)
set.seed(1)
scens <- c("NoShockdefaulta", "SO1_DEdefaulta", "SO1_EU27defaulta")
grid <- CJ(scenario = scens, Policy_Mask = c("Any_Policy", "LFA", "Nitrat", "N2K"), Zone = c("Inside", "Outside"),
           Indicator = c("Total_Profit", "Ag_Area_ha", "Total_Subsidies"))
grid[, Absolute_Value := fifelse(Indicator == "Ag_Area_ha", runif(.N, 4e6, 1.2e7), runif(.N, 1e9, 4e9))]
per_ha <- merge(grid[Indicator == "Total_Profit", .(scenario, Policy_Mask, Zone, P = Absolute_Value)],
                grid[Indicator == "Ag_Area_ha", .(scenario, Policy_Mask, Zone, A = Absolute_Value)])
per_ha <- per_ha[, .(scenario, Policy_Mask, Zone, Indicator = "Total_Profit_per_ha", Absolute_Value = P / A)]
df <- rbind(grid, per_ha)

make_run <- function(prefix = "DS_BMLEH_Los1_CAPRI_run_5km_20261104", with_text = TRUE) {
  base <- tempfile("vr_"); run_dir <- file.path(base, prefix); dir.create(run_dir, recursive = TRUE)
  fwrite(df, file.path(run_dir, "policy_aggregate_indicators.csv"))
  txt <- file.path(base, "report.md")
  if (with_text) {
    # every target string of the script, so all checks find their text
    src <- paste(readLines(script, encoding = "UTF-8"), collapse = "\n")
    m <- regmatches(src, gregexpr('add_check\\("[^"]*", "[^"]*", "([^"]*)"', src))[[1]]
    con <- file(txt, open = "wb")
    writeLines(sub('.*", "', "", sub('"$', "", m)), con, useBytes = TRUE)
    close(con)
  }
  list(run_dir = run_dir, prefix = prefix, text = txt)
}

run_audit <- function(r, prefix = r$prefix, strict = TRUE) {
  env <- new.env(parent = globalenv())
  env$output_prefix <- prefix
  env$paths <- list(output_dir = r$run_dir)
  env$current_model_cfg <- list(report_text_file = r$text, verify_report_strict = strict)
  old <- setwd(repo); on.exit(setwd(old))
  out <- capture.output(res <- tryCatch({ sys.source(script, envir = env); "ok" }, error = function(e) e))
  list(res = res, env = env, out = out)
}

cat("run context\n")
r <- make_run()
e <- new.env(); old <- setwd(repo)
res <- tryCatch({ sys.source(script, envir = e); "ok" }, error = function(err) err); setwd(old)
check("stops without run context", inherits(res, "error") && grepl("output_prefix", conditionMessage(res)))
a <- run_audit(r, prefix = "DS_BMLEH_Los1_CAPRI_run_5km_20261103")
check("refuses a directory that belongs to another run", inherits(a$res, "error") && grepl("is not the directory of run", conditionMessage(a$res)))

cat("computed checks and strict mode\n")
a <- run_audit(r, strict = TRUE)
check("strict mode stops when checks do not pass", inherits(a$res, "error") && grepl("not passing", conditionMessage(a$res)))
audit <- fread(file.path(r$run_dir, "report_number_audit.csv"))
check("audit file records the run ID", all(audit$run_id == r$prefix))
s64 <- audit[Section == "6.4"]
check("6.4 checks are computed from the outputs, not literal (synthetic data -> MISMATCH)",
      nrow(s64) == 6 && all(s64$Status == "MISMATCH"))
s62 <- audit[grepl("Land Loss", Description)]
check("6.2 land-loss checks are computed from Ag_Area_ha (synthetic data -> MISMATCH)",
      nrow(s62) == 6 && all(s62$Status == "MISMATCH"))
check("6.3 checks are NOT_VERIFIED without the sector-metrics bundle",
      nrow(audit[Section == "6.3"]) == 4 && all(audit[Section == "6.3", Status] == "NOT_VERIFIED"))
a2 <- run_audit(r, strict = FALSE)
check("verify_report_strict = FALSE reports without stopping", identical(a2$res, "ok"))

cat("missing model values\n")
r2 <- make_run(); fwrite(df[!(Indicator == "Total_Subsidies" & scenario == "SO1_DEdefaulta" & Zone == "Inside" & Policy_Mask == "Any_Policy")],
                         file.path(r2$run_dir, "policy_aggregate_indicators.csv"))
a3 <- run_audit(r2, strict = FALSE)
check("stops when a required model value is missing", inherits(a3$res, "error") && grepl("Expected one value", conditionMessage(a3$res)))

cat("decomposition matches the figure script's formulas\n")
oe <- new.env(); sys.source(objects, envir = oe)
dec <- oe$compute_income_decomposition(df, "NoShockdefaulta", c("SO1_DEdefaulta", "SO1_EU27defaulta"))
w <- dcast(df[Policy_Mask == "Any_Policy"], scenario + Zone ~ Indicator, value.var = "Absolute_Value")
b <- w[scenario == "NoShockdefaulta"]
ref <- rbindlist(lapply(c("SO1_DEdefaulta", "SO1_EU27defaulta"), function(sc) {
  m <- merge(w[scenario == sc], b, by = "Zone", suffixes = c("_scen", "_base"))
  m[, .(scenario = sc, Zone,
        Effect_Area_ha = (Ag_Area_ha_base - Ag_Area_ha_scen) * Total_Profit_per_ha_base / Ag_Area_ha_base,
        Effect_Policy_ha = Total_Profit_per_ha_base - Total_Profit_per_ha_scen,
        Total_Loss_ha = (Total_Profit_base - Total_Profit_scen) / Ag_Area_ha_base,
        dArea_kha = (Ag_Area_ha_base - Ag_Area_ha_scen) / 1e3)]
}))
cmp <- merge(dec, ref, by = c("scenario", "Zone"), suffixes = c("", "_ref"))
check("Effect_Area_ha, Effect_Policy_ha, Total_Loss_ha, dArea_kha identical",
      nrow(cmp) == 4 && isTRUE(all.equal(cmp$Effect_Area_ha, cmp$Effect_Area_ha_ref)) &&
        isTRUE(all.equal(cmp$Effect_Policy_ha, cmp$Effect_Policy_ha_ref)) &&
        isTRUE(all.equal(cmp$Total_Loss_ha, cmp$Total_Loss_ha_ref)) && isTRUE(all.equal(cmp$dArea_kha, cmp$dArea_kha_ref)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
