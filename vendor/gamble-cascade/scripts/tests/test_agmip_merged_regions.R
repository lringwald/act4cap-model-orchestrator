suppressMessages(library(data.table))
# =============================================================================
# test_agmip_merged_regions.R -- merged regions BLX and GCM on SYNTHETIC rows (no input file needed)
# =============================================================================
# Decision 2026-12-22: MAGNET and IMAGE report Greece + Cyprus + Malta only as one region gcm and run on GCM (their
# grid cells merged, config.R region_recode); GLOBIOM and CAPRI keep GRC, CYP, MLT. Before, the gcm rows had no
# ISO3C and were dropped, so MAGNET had no targets there. Runs the region block of compile_agmip_csv_data.R and
# config.R per model and checks:
#   magnet : region_recode has GRC/CYP/MLT -> GCM and BEL/LUX -> BLX; default countries hold GCM, not GRC/CYP/MLT;
#            gcm land rows become Ns_reg GCM with their values; no grc/cyp/mlt rows.
#   globiom: no recode; grc/cyp/mlt kept; gcm rows equal to grc + cyp + mlt dropped.
#   capri  : BLX recode only; a gcm row with no country counterpart is dropped with a warning, not a stop.
#   Rscript scripts/tests/test_agmip_merged_regions.R    (repo root)
# =============================================================================
src <- readLines("pipelines/AGMIP/compile_agmip_csv_data.R")
a <- grep("^# Ns_reg = ISO3C from agmip_region_mapping.csv", src); b <- grep("^# Filter to EU-scope regions only", src)
stopifnot(length(a) == 1, length(b) == 1)
block <- src[a:(b - 1)]
region_map <- data.table(agmip_code = c("grc", "cyp", "mlt", "gcm", "bel", "lux", "blx", "aut"),
                         country = c("Greece", "Cyprus", "Malta", "", "Belgium", "Luxembourg", "Belgium", "Austria"),
                         Ns_reg = c("GRC", "CYP", "MLT", NA, "BEL", "LUX", "BEL", "AUT"),
                         is_eu_scope = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE))
row <- function(m, r, v, i, u, val) data.table(model = m, scenario = "base", region = r, variable = v, item = i, unit = u, year = 2020L, value = val)
ok <- TRUE; n <- 0L
chk <- function(nm, c, det = "") { n <<- n + 1L; ok <<- ok && isTRUE(c); cat(sprintf("  [%s] %-70s %s\n", if (isTRUE(c)) "PASS" else "FAIL", nm, det)) }
run_block <- function(m, d) {
  Sys.setenv(AGMIP_MODEL = m, AGMIP_OUTPUT_DIR = file.path(tempdir(), "agmip_test_out"), AGMIP_ALLOW_TEMP_OUTPUT = "1")
  source("pipelines/AGMIP/config.R"); agmip_model_name <<- m; current_model_cfg <<- current_model_cfg
  dt <- merge(d, region_map, by.x = "region", by.y = "agmip_code", all.x = TRUE)
  w <- character()
  withCallingHandlers(suppressMessages(eval(parse(text = block))), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
  list(dt = dt, warnings = w, cfg = current_model_cfg)
}

cat("== magnet (reports gcm and blx only)\n")
d <- rbind(row("magnet", "gcm", "land", "crp", "1000 ha", 3000), row("magnet", "gcm", "land", "for", "1000 ha", 2600),
           row("magnet", "gcm", "yild", "wht", "t/ha", 3.1), row("magnet", "blx", "land", "crp", "1000 ha", 900),
           row("magnet", "aut", "land", "crp", "1000 ha", 1300))
r <- run_block("magnet", d)
chk("region_recode GRC/CYP/MLT -> GCM", identical(unname(r$cfg$region_recode[c("GRC", "CYP", "MLT")]), rep("GCM", 3)))
chk("region_recode BEL/LUX -> BLX kept", identical(unname(r$cfg$region_recode[c("BEL", "LUX")]), rep("BLX", 2)))
chk("default countries: GCM in, GRC/CYP/MLT out", "GCM" %in% r$cfg$default_countries && !any(c("GRC", "CYP", "MLT") %in% r$cfg$default_countries))
chk("gcm land rows on Ns_reg GCM with their values", isTRUE(all.equal(r$dt[Ns_reg == "GCM" & variable == "land", sort(value)], c(2600, 3000))))
chk("gcm ratio row kept on GCM", isTRUE(all.equal(r$dt[Ns_reg == "GCM" & variable == "yild", value], 3.1)))
chk("GCM rows are EU scope", all(r$dt[Ns_reg == "GCM", is_eu_scope]))
chk("BLX still built", r$dt[Ns_reg == "BLX", .N] == 1L)
chk("AUT unchanged", isTRUE(all.equal(r$dt[Ns_reg == "AUT", value], 1300)))

cat("== globiom (reports grc, cyp, mlt and a duplicating gcm)\n")
d <- rbind(row("globiom", "grc", "land", "crp", "1000 ha", 2900), row("globiom", "cyp", "land", "crp", "1000 ha", 90),
           row("globiom", "mlt", "land", "crp", "1000 ha", 10), row("globiom", "gcm", "area", "wht", "1000 ha", 50),
           row("globiom", "grc", "area", "wht", "1000 ha", 50))
r <- run_block("globiom", d)
chk("no recode for GLOBIOM", is.null(r$cfg$region_recode))
chk("default countries: GRC/CYP/MLT in, GCM out", all(c("GRC", "CYP", "MLT") %in% r$cfg$default_countries) && !"GCM" %in% r$cfg$default_countries)
chk("grc/cyp/mlt land kept as countries", isTRUE(all.equal(r$dt[variable == "land", setNames(value, Ns_reg)][c("GRC", "CYP", "MLT")], c(GRC = 2900, CYP = 90, MLT = 10))))
chk("gcm row equal to the countries dropped, no warning", !any(r$dt$region == "gcm") && !length(r$warnings))
chk("no GCM region", !any(r$dt$Ns_reg == "GCM", na.rm = TRUE))

cat("== capri (BLX recode only; a gcm row without country rows)\n")
d <- rbind(row("capri", "grc", "land", "crp", "1000 ha", 2900), row("capri", "gcm", "ech4", "dcow", "kt", 12),
           row("capri", "bel", "land", "crp", "1000 ha", 800), row("capri", "lux", "land", "crp", "1000 ha", 60))
r <- run_block("capri", d)
chk("CAPRI recode is BLX only", identical(sort(unique(unname(r$cfg$region_recode))), "BLX"))
chk("unmatched gcm row dropped with a warning naming it", !any(r$dt$region == "gcm") && any(grepl("gcm row\\(s\\) with no grc/cyp/mlt row.*ech4", r$warnings)))
chk("GRC kept", isTRUE(all.equal(r$dt[Ns_reg == "GRC", value], 2900)))
chk("BLX = bel + lux", isTRUE(all.equal(r$dt[Ns_reg == "BLX", value], 860)))

cat("== globiom with an unmatched blx row still stops (BLX rule unchanged)\n")
d <- rbind(row("globiom", "blx", "emis", "tot", "MtCO2e", 5), row("globiom", "bel", "land", "crp", "1000 ha", 800))
r <- tryCatch(run_block("globiom", d), error = function(e) conditionMessage(e))
chk("unmatched blx row stops", is.character(r) && grepl("blx row\\(s\\) with no bel/lux row", r))

cat(sprintf("\n%s: %d checks\n", if (ok) "ALL PASSED" else "FAILED", n))
if (!ok) quit(status = 1)
