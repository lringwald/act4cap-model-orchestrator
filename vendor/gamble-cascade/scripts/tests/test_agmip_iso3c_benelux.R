suppressMessages(library(data.table))
# =============================================================================
# test_agmip_iso3c_benelux.R -- AgMIP regions keyed by ISO3C; Belgium + Luxembourg per model
# =============================================================================
# Decision 2026-12-11: CAPRI/MAGNET/IMAGE (report Benelux only as blx) run on one region BLX, the Belgian
# and Luxembourg grid cells merged (config.R region_recode); GLOBIOM keeps BEL and LUX.
# Runs the region block of pipelines/AGMIP/compile_agmip_csv_data.R on a real AgMIP merge for every model
# in it and checks, per model:
#   BLX models : no bel/lux rows left; BLX = blx where reported, else bel + lux; source rows per key kept.
#   others     : BEL and LUX kept with their values; no BLX; blx rows only dropped when equal to bel + lux.
#   all        : other countries unchanged; every region is ISO3C; every default country exists in the
#                (recoded) master grid; every reported EU-scope region is a default country.
# Skipped when the AgMIP CSV is not reachable.
#   Rscript scripts/tests/test_agmip_iso3c_benelux.R    (repo root; AGMIP_CSV / AGMIP_GRID override paths)
# =============================================================================
.csv <- Sys.getenv("AGMIP_CSV", "T:/ACT4CAP-model-pipeline/00_inputs/macro_models/merged/20261210_act4cap_agmip_merge.csv")
.grid <- Sys.getenv("AGMIP_GRID", "data/aux_files/one_kmID_master_mapping_2026-11-27c.parquet")
if (!file.exists(.csv)) { cat("SKIP: AgMIP CSV not found (set AGMIP_CSV)\n"); quit(status = 0) }
src <- readLines("pipelines/AGMIP/compile_agmip_csv_data.R")
a <- grep("^# Ns_reg = ISO3C from agmip_region_mapping.csv", src); b <- grep("^# Filter to EU-scope regions only", src)
stopifnot(length(a) == 1, length(b) == 1)
block <- src[a:(b - 1)]
d0 <- fread(.csv)
setnames(d0, tolower(names(d0)))
d0[, `:=`(model = tolower(model), region = tolower(region), variable = tolower(variable), item = tolower(item), scenario = tolower(scenario))]
d0 <- unique(d0)
region_map <- fread("data/aux_files/agmip_region_mapping.csv"); region_map[, agmip_code := tolower(agmip_code)]
grid_iso <- as.character(unique(arrow::read_parquet(.grid, col_select = "ISO3C")$ISO3C))
ok <- TRUE; chk <- function(nm, c, det = "") { ok <<- ok && isTRUE(c); cat(sprintf("  [%s] %-66s %s\n", if (isTRUE(c)) "PASS" else "FAIL", nm, det)) }
kk <- c("variable", "item", "scenario", "year", "unit")
for (m in unique(d0$model)) {
  # config.R requires an output root; this test writes nothing, so a throw-away temp folder is allowed explicitly
  Sys.setenv(AGMIP_MODEL = m, AGMIP_OUTPUT_DIR = file.path(tempdir(), "agmip_test_out"), AGMIP_ALLOW_TEMP_OUTPUT = "1")
  source("pipelines/AGMIP/config.R"); agmip_model_name <- m
  on_blx <- !is.null(current_model_cfg$region_recode)
  dt <- merge(d0[model == m], region_map[, .(agmip_code, country, Ns_reg, is_eu_scope)], by.x = "region", by.y = "agmip_code", all.x = TRUE)
  before <- copy(dt)
  res <- tryCatch({ eval(parse(text = block)); NULL }, error = function(e) conditionMessage(e))
  cat(sprintf("\n== %s (%s)\n", m, if (on_blx) "BLX" else "BEL + LUX"))
  if (!is.null(res)) { chk("region block runs", FALSE, res); next }
  dt <- dt[is_eu_scope == TRUE & !is.na(Ns_reg) & Ns_reg != ""]
  chk("every region is a 3-letter ISO3C code", all(grepl("^[A-Z]{3}$", dt$Ns_reg)), paste(sort(unique(dt$Ns_reg)), collapse = " "))
  if (on_blx) {
    chk("no bel/lux rows left; BLX present iff the model reports Benelux", !any(dt$region %in% c("bel", "lux")) &&
          (any(dt$Ns_reg == "BLX") == any(before$region %in% c("bel", "lux", "blx"))))
    s <- before[region %in% c("bel", "lux", "blx"), .N, by = c(kk, "region")]
    s <- s[, .(n_exp = if (any(region == "blx")) N[region == "blx"] else max(N)), by = kk]
    mm <- merge(s, dt[Ns_reg == "BLX", .(n_got = .N), by = kk], by = kk, all = TRUE)
    chk("BLX keeps the source's rows per key (nothing doubled or lost)", nrow(mm) == 0 || all(mm$n_exp == mm$n_got), sprintf("%d keys", nrow(mm)))
    L <- before[variable == "land" & region %in% c("bel", "lux", "blx")]
    if (nrow(L)) {
      e <- if (any(L$region == "blx")) L[region == "blx", sum(value)] else L[region %in% c("bel", "lux"), sum(value)]
      g <- dt[variable == "land" & Ns_reg == "BLX", sum(value)]
      chk("BLX land = blx where reported, else bel + lux", abs(g - e) <= 1e-9 * max(1, abs(e)), sprintf("%.6g vs %.6g", g, e))
    }
  } else {
    chk("no BLX region", !any(dt$Ns_reg == "BLX"))
    for (r in c("bel", "lux")) {
      R <- toupper(r); e <- before[region == r]
      if (nrow(e)) chk(sprintf("%s kept: same rows and values as the source", R),
                       nrow(dt[Ns_reg == R]) == nrow(e) && isTRUE(all.equal(sum(e$value), dt[Ns_reg == R, sum(value)])),
                       sprintf("%d rows", nrow(e)))
    }
    chk("no blx row left", !any(dt$region == "blx"))
  }
  oth <- before[!region %in% c("bel", "lux", "blx") & is_eu_scope == TRUE]
  chk("other countries unchanged (rows and value sum)",
      nrow(oth) == dt[!Ns_reg %in% c("BLX", "BEL", "LUX"), .N] && isTRUE(all.equal(sum(oth$value), dt[!Ns_reg %in% c("BLX", "BEL", "LUX"), sum(value)])))
  rr <- current_model_cfg$region_recode
  gi <- unique(if (is.null(rr)) grid_iso else ifelse(grid_iso %in% names(rr), unname(rr[grid_iso]), grid_iso))
  miss <- setdiff(current_model_cfg$default_countries, gi)
  chk("every default country exists in the (recoded) grid ISO3C", !length(miss), paste(miss, collapse = ","))
  notdef <- setdiff(unique(dt$Ns_reg), c(current_model_cfg$default_countries, "NOR"))
  chk("every reported EU-scope region is a default country (NOR excluded)", !length(notdef), paste(notdef, collapse = ","))
}
cat(if (ok) "\nALL PASS\n" else "\nFAILURES\n")
if (!ok) quit(status = 1)
