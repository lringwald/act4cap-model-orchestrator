# ===============================================================
# compile_agmip_csv_data.R: AgMIP CSV Multi-Model Data Compilation
# ===============================================================
# This script replaces the GDX-reading Step 1 for models delivered via
# the AgMIP template CSV. It reads the CSV, filters to the selected
# model, maps AgMIP 3-letter region codes to country, maps AgMIP
# item codes to LAMASUS LUM thematic classes, and produces the same
# intermediates expected by the downstream pipeline.
#
# Required globals (set by master_downscaling.R):
#   current_model_cfg, paths, area_conv_factor, save_intermediate,
#   region_filter, year_filter, scen_filter
# ===============================================================
library(data.table)

# ---------------------------------------------------------------
# 0. Setup & Inheritance
# ---------------------------------------------------------------
if (!exists("area_conv_factor")) area_conv_factor <- 10  # 1000 ha = 10 km2
if (!exists("tol_rel")) tol_rel <- 1e-6

agmip_model_name <- current_model_cfg$agmip_model_name
csv_path <- file.path(paths$input_dir, current_model_cfg$input_files$main)

if (is.null(agmip_model_name) || is.null(csv_path)) {
  stop("compile_agmip_csv_data.R requires `agmip_model_name` and `input_files$main` in current_model_cfg.")
}

if (!exists("save_intermediate")) {
  aux_cands <- c("scripts/core/aux_codes.R", "scripts/aux_codes.R")
  source(aux_cands[file.exists(aux_cands)][1])
}

message(">>> [AgMIP] Reading CSV: ", basename(csv_path))

if (exists("register_source_file")) {
  register_source_file("Macro Model", paste("AgMIP CSV:", basename(csv_path)), csv_path)
}

# ---------------------------------------------------------------
# 1. Load & Filter CSV
# ---------------------------------------------------------------
cache_dir <- "data/intermediate"
if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
csv_tag <- tools::file_path_sans_ext(basename(csv_path))
# The cache is keyed by the contents of the CSV and of this script, not by the file name alone: a CSV replaced under
# the same name, or a change to the reading code below, must not be served from an older cache.
cache_key <- substr(unname(tools::md5sum(csv_path)), 1, 12)
code_key <- substr(unname(tools::md5sum(if (file.exists("pipelines/AGMIP/compile_agmip_csv_data.R")) "pipelines/AGMIP/compile_agmip_csv_data.R" else stop("compile_agmip_csv_data.R must run from the gamble-cascade root."))), 1, 8)
cache_file <- file.path(cache_dir, sprintf("agmip_dt_%s_%s_%s_%s.rds", tolower(paste(agmip_model_name, collapse = "_")), csv_tag, cache_key, code_key))

if (file.exists(cache_file)) {
  message(">>> [AgMIP] Loading cached model data from: ", basename(cache_file))
  dt <- readRDS(cache_file)
} else {
  message(">>> [AgMIP] Reading CSV with multi-threading: ", basename(csv_path))
  old_th <- data.table::getDTthreads()
  data.table::setDTthreads(min(8, parallel::detectCores()))
  dt_raw <- fread(csv_path)
  data.table::setDTthreads(old_th)
  
  # Normalize column names and string cases
  setnames(dt_raw, tolower(names(dt_raw)))
  dt_raw[, model := tolower(model)]
  
  # Filter to selected model first to save memory and time
  if (!("all" %in% tolower(agmip_model_name))) {
    dt_raw <- dt_raw[model %in% tolower(agmip_model_name)]
  }
  
  dt_raw[, `:=`(
    region = tolower(region),
    variable = tolower(variable),
    item = tolower(item),
    scenario = tolower(scenario)
  )]
  
  # Deduplicate if duplicate rows exist
  dt_raw <- unique(dt_raw)
  dt <- dt_raw
  rm(dt_raw)
  gc(verbose = FALSE)
  
  # Cache locally for instant loading on subsequent steps
  tryCatch(saveRDS(dt, cache_file), error = function(e) NULL)
}

message(">>> [AgMIP] Filtered to model '", agmip_model_name, "': ",
        nrow(dt), " rows, ", uniqueN(dt$scenario), " scenarios, ",
        uniqueN(dt$region), " regions.")

# ---------------------------------------------------------------
# 2. Region Mapping
# ---------------------------------------------------------------
region_map <- fread("data/aux_files/agmip_region_mapping.csv")
region_map[, agmip_code := tolower(agmip_code)]

dt <- merge(dt, region_map[, .(agmip_code, country, Ns_reg, is_eu_scope)],
            by.x = "region", by.y = "agmip_code", all.x = TRUE)

# Ns_reg = ISO3C from agmip_region_mapping.csv (user decision 2026-11-30; it was overwritten with the
# GLOB_country NAME here, which no longer matched the ISO3C-keyed start map and GAMBLE fits).
#
# MERGED REGIONS. Some models report a group of countries only as one aggregate region; those models run on the
# merged region (config.R region_recode: the countries' grid cells merged), every other model keeps the countries.
#   BLX = Belgium + Luxembourg (user decision 2026-12-11): CAPRI/IMAGE/MAGNET report only blx; GLOBIOM reports bel + lux.
#   GCM = Greece + Cyprus + Malta (user decision 2026-12-22): MAGNET and IMAGE report only gcm; before, the gcm rows had no
#         ISO3C in agmip_region_mapping.csv and were dropped, so the three countries got no targets and became
#         exogenous *_other land (MAGNET 2026-12: 141,000 km2 of start map). GLOBIOM and CAPRI report grc, cyp, mlt.
#   On a merged region, per model x variable x item x scenario x year x unit: the aggregate row where it exists,
#   otherwise the countries summed -- for ADDITIVE quantities only (stocks and per-time flows: no "/" or "%" in the
#   unit, or a "/yr" / "/year" unit such as m3/yr); a ratio (t/ha, USD/t, m3/ha, %) without an aggregate row is taken
#   from the first country present in `parts` (bel ~92% of BLX; grc ~93% of GCM).
#   Without the recode, an aggregate row duplicates country rows, so it is dropped and the country rows are used.
#   BLX (checked on the 20260916 merge, GLOBIOM): forest areas and wood flows (m3/yr) equal bel + lux to 1e-6; fyld
#   (m3/ha) is a ratio; emis/eco2 (MtCO2e) differ -- additive blx rows that differ are dropped with a warning naming
#   them, and a blx row with NO bel/lux counterpart stops the run. GCM: gcm rows were dropped without notice before
#   this change; they are now counted, and rows with no grc/cyp/mlt counterpart (CAPRI enteric CH4 in the 20260916
#   merge, not used by the downscaling) are named in a warning instead of stopping the run.
.merged_regions <- list(
  BLX = list(code = "blx", parts = c("bel", "lux"), country = "Belgium-Luxembourg", stop_unmatched = TRUE),
  GCM = list(code = "gcm", parts = c("grc", "cyp", "mlt"), country = "Greece-Cyprus-Malta", stop_unmatched = FALSE))
.is_additive_unit <- function(u) !grepl("/|%", u) | grepl("/(yr|year)$", tolower(trimws(u)))
.recoded_to <- unique(unname(current_model_cfg$region_recode))
for (.mr_name in names(.merged_regions)) {
  .mr <- .merged_regions[[.mr_name]]; .codes <- c(.mr$parts, .mr$code)
  if (!(.mr_name %in% .recoded_to) && any(dt$region == .mr$code)) {
    .key <- setdiff(names(dt), c("region", "country", "Ns_reg", "is_eu_scope", "value"))
    .bx  <- dt[region == .mr$code, c(.key, "value"), with = FALSE]
    .bl  <- dt[region %in% .mr$parts, .(sum_bl = sum(value, na.rm = TRUE)), by = .key]
    .cmp <- merge(.bx, .bl, by = .key, all.x = TRUE)
    if (anyNA(.cmp$sum_bl)) {
      .bad <- .cmp[is.na(sum_bl)]
      .msg <- sprintf(paste0("[AgMIP] %s reports %d %s row(s) with no %s row for the same key (variables: %s). ",
                             "This model keeps %s separate (no %s in region_recode, config.R), so they cannot be placed."),
                      toupper(agmip_model_name), nrow(.bad), .mr$code, paste(.mr$parts, collapse = "/"),
                      paste(sort(unique(.bad$variable)), collapse = ", "), paste(toupper(.mr$parts), collapse = ", "), .mr_name)
      if (.mr$stop_unmatched) stop(.msg, call. = FALSE)
      warning(paste0(.msg, " Dropped."), call. = FALSE)
    }
    .cmp[, differs := !is.na(sum_bl) & .is_additive_unit(unit) & abs(value - sum_bl) > 1e-6 * pmax(1, abs(value))]
    if (any(.cmp$differs)) {
      warning(sprintf(paste0("[AgMIP] %s: %d additive %s row(s) differ from %s (variables: %s); ",
                             "dropped, the country rows are used."),
                      toupper(agmip_model_name), sum(.cmp$differs), .mr$code, paste(.mr$parts, collapse = " + "),
                      paste(sort(unique(.cmp[differs == TRUE, variable])), collapse = ", ")), call. = FALSE)
    }
    message(sprintf(paste0(">>> [AgMIP] %s kept separate: %d %s row(s) dropped (%d additive equal to the countries, ",
                           "%d ratio, %d differing, %d without country rows -- see warnings)."),
                    paste(toupper(.mr$parts), collapse = "/"), nrow(.cmp), .mr$code,
                    .cmp[!is.na(sum_bl) & .is_additive_unit(unit) & !differs, .N], .cmp[!is.na(sum_bl) & !.is_additive_unit(unit), .N],
                    sum(.cmp$differs), .cmp[is.na(sum_bl), .N]))
    dt <- dt[region != .mr$code]
    rm(.key, .bx, .bl, .cmp)
  }
  if ((.mr_name %in% .recoded_to) && any(dt$region %in% .codes)) {
    .bl  <- dt[region %in% .codes]
    .key <- setdiff(names(.bl), c("region", "country", "Ns_reg", "is_eu_scope", "value"))
    .has <- unique(.bl[region == .mr$code, .key, with = FALSE])
    .sub <- .bl[region %in% .mr$parts][!.has, on = .key]                # keys with no aggregate row
    # Some raw files repeat a key with DIFFERENT values (GLOBIOM 'area': two area concepts under one code, in
    # every region). Keep that structure: pair the k-th repeat of one country with the k-th of the others, as every
    # other country keeps its repeats as separate rows.
    .sub[, .dup := seq_len(.N), by = c(.key, "region")]
    .sub[, .additive := .is_additive_unit(unit)]
    .add <- .sub[.additive == TRUE, .(value = sum(value, na.rm = TRUE), n_parts = uniqueN(region)), by = c(.key, ".dup")]
    .rat <- .sub[.additive == FALSE][order(match(region, .mr$parts))][, .SD[region == region[1]], by = .key][
      , c(.key, ".dup", "value"), with = FALSE]                         # first country of `parts` present
    .add[, .dup := NULL]; .rat[, .dup := NULL]
    if (nrow(.add) && any(.add$n_parts < length(.mr$parts)))
      message(">>> [AgMIP] ", .mr_name, ": ", uniqueN(.add[n_parts < length(.mr$parts), paste(model, variable)]),
              " model x variable(s) report only some of ", paste(.mr$parts, collapse = "/"),
              " (e.g. CLUMondo: bel only) -- ", .mr_name, " holds those parts alone.")
    .add[, n_parts := NULL]
    .new <- rbindlist(list(.bl[region == .mr$code, c(.key, "value"), with = FALSE], .add, .rat), use.names = TRUE)
    .new[, `:=`(region = .mr$code, country = .mr$country, Ns_reg = .mr_name, is_eu_scope = TRUE)]
    dt <- rbindlist(list(dt[!region %in% .codes], .new), use.names = TRUE, fill = TRUE)
    message(sprintf(">>> [AgMIP] %s: %d %s rows kept, %d built from %s, %d ratio rows from the first country present.",
                    .mr_name, .bl[region == .mr$code, .N], .mr$code, nrow(.add), paste(.mr$parts, collapse = " + "), nrow(.rat)))
    rm(.bl, .key, .has, .sub, .add, .rat, .new)
  }
}
rm(.mr_name, .mr, .codes, .recoded_to)

# Filter to EU-scope regions only
n_before <- nrow(dt)
dt <- dt[is_eu_scope == TRUE & !is.na(Ns_reg) & Ns_reg != ""]
message(">>> [AgMIP] Filtered to EU scope: ",
        n_before, " -> ", nrow(dt), " rows (",
        uniqueN(dt$Ns_reg), " regions).")

# Apply region filter if set
if (exists("region_filter") && !is.null(region_filter)) {
  dt <- dt[Ns_reg %in% region_filter]
  message(">>> [AgMIP] Applied region_filter: ", nrow(dt), " rows remaining.")
}

# Apply scenario filter if set
if (exists("scen_filter") && !is.null(scen_filter)) {
  # Always include the base scenario
  base_scen <- current_model_cfg$base_scen
  filter_scens <- unique(c(base_scen, scen_filter))
  dt <- dt[scenario %in% filter_scens]
  message(">>> [AgMIP] Applied scen_filter: ", nrow(dt), " rows remaining (",
          paste(unique(dt$scenario), collapse = ", "), ").")
}

# Downscale from the base year on (user decision 2026-12-12): years before it are the model's calibration
# dynamics (e.g. GLOBIOM 2000-2020), already contained in its base-year values
pre_base <- sort(unique(as.integer(dt$year[as.integer(dt$year) < current_model_cfg$base_year])))
if (length(pre_base)) {
  dt <- dt[as.integer(year) >= current_model_cfg$base_year]
  message(sprintf(">>> [AgMIP] Years before the base year %d dropped (calibration period, not downscaled): %s.",
                  current_model_cfg$base_year, paste(pre_base, collapse = ", ")))
}
if (!current_model_cfg$base_year %in% as.integer(dt$year)) {
  stop(sprintf("[AgMIP] The input has no data for the base year %d.", current_model_cfg$base_year), call. = FALSE)
}

# Apply year filter if set
if (exists("year_filter") && !is.null(year_filter)) {
  base_year <- current_model_cfg$base_year
  yf_missing <- setdiff(as.integer(year_filter), as.integer(unique(dt$year)))
  if (length(yf_missing)) {
    stop(sprintf("[AgMIP] year_filter asks for years the input does not have: %s (input years: %s)",
                 paste(yf_missing, collapse = ", "), paste(sort(unique(as.integer(dt$year))), collapse = ", ")), call. = FALSE)
  }
  dt <- dt[year %in% unique(c(base_year, year_filter))]
  message(">>> [AgMIP] Applied year_filter: ", nrow(dt), " rows remaining.")
}

# Clean up merge columns
dt[, is_eu_scope := NULL]

# ---------------------------------------------------------------
# 3. Load LU Class Mapping
# ---------------------------------------------------------------
lu_map <- fread("data/aux_files/agmip_lu_class_mapping.csv")
lu_map[, `:=`(
  model_lower = tolower(model),
  agmip_item = tolower(agmip_item)
)]

if (!("all" %in% tolower(agmip_model_name))) {
  lu_map <- lu_map[model_lower %in% tolower(agmip_model_name)]
}
message(">>> [AgMIP] Loaded ", nrow(lu_map), " LU class mappings for '",
        paste(agmip_model_name, collapse = ", "), "'.")

# ---------------------------------------------------------------
# 4. Extract Land-Use Targets (variable == "land")
# ---------------------------------------------------------------
message(">>> [AgMIP] Extracting land-use targets...")
dt[, model_lower := model]

# Synthesize CAPRI Cropland if missing from 'land' (since CAPRI reports agr and grs, crp = agr - grs)
# and split into crp|ara and crp|prm using area$crp|prm
if ("capri" %in% unique(dt$model)) {
  capri_agr <- dt[model == "capri" & variable == "land" & item == "agr"]
  capri_grs <- dt[model == "capri" & variable == "land" & item == "grs"]
  if (nrow(capri_agr) > 0 && nrow(capri_grs) > 0) {
    capri_crp <- merge(capri_agr, capri_grs, by = c("model", "scenario", "region", "country", "Ns_reg", "year"), suffixes = c("_agr", "_grs"))
    capri_crp[, value := pmax(value_agr - value_grs, 0)]
    capri_crp[, item := "crp"]
    capri_crp[, variable := "land"]
    capri_crp[, unit := "1000 ha"]
    capri_crp[, model_lower := "capri"]
    
    # Check if crp|prm exists in area to disaggregate into Level 2
    capri_prm <- dt[model == "capri" & variable == "area" & item == "crp|prm"]
    if (nrow(capri_prm) > 0) {
      c_m <- merge(capri_crp, capri_prm[, .(scenario, region, country, Ns_reg, year, val_prm = value)],
                   by = c("scenario", "region", "country", "Ns_reg", "year"), all.x = TRUE)
      c_m[is.na(val_prm), val_prm := 0]
      c_m[, val_prm := pmin(val_prm, value)]
      c_m[, val_ara := pmax(value - val_prm, 0)]
      
      c_ara <- copy(c_m)[, `:=`(item = "crp|ara", value = val_ara, val_prm = NULL, val_ara = NULL)]
      c_prm <- copy(c_m)[, `:=`(item = "crp|prm", value = val_prm, val_prm = NULL, val_ara = NULL)]
      dt <- rbindlist(list(dt, c_ara[, names(dt), with = FALSE], c_prm[, names(dt), with = FALSE]), use.names = TRUE, fill = TRUE)
      message(">>> [AgMIP] Disaggregated CAPRI cropland into crp|ara and crp|prm across ", uniqueN(c_m$Ns_reg), " EU countries.")
    } else {
      dt <- rbindlist(list(dt, capri_crp[, .(model, scenario, region, variable, item, unit, year, value, country, Ns_reg, model_lower)]), use.names = TRUE, fill = TRUE)
      message(">>> [AgMIP] Synthesized CAPRI cropland (crp = agr - grs) across ", uniqueN(capri_crp$Ns_reg), " EU countries.")
    }
  }
}

# Disaggregate CLUMONDO cropland into crp|ara and crp|prm
if ("clumondo" %in% unique(dt$model)) {
  cl_crp <- dt[model == "clumondo" & variable == "land" & item == "crp"]
  cl_prm <- dt[model == "clumondo" & variable == "land" & item == "crp|prm"]
  if (nrow(cl_crp) > 0 && nrow(cl_prm) > 0) {
    cl_m <- merge(cl_crp, cl_prm[, .(scenario, region, country, Ns_reg, year, val_prm = value)],
                  by = c("scenario", "region", "country", "Ns_reg", "year"), all.x = TRUE)
    cl_m[is.na(val_prm), val_prm := 0]
    cl_m[, val_prm := pmin(val_prm, value)]
    cl_m[, val_ara := pmax(value - val_prm, 0)]
    
    cl_ara <- copy(cl_m)[, `:=`(item = "crp|ara", value = val_ara, val_prm = NULL, val_ara = NULL)]
    cl_prm_new <- copy(cl_m)[, `:=`(item = "crp|prm", value = val_prm, val_prm = NULL, val_ara = NULL)]
    
    dt <- dt[!(model == "clumondo" & variable == "land" & item %in% c("crp", "crp|prm"))]
    dt <- rbindlist(list(dt, cl_ara[, names(dt), with = FALSE], cl_prm_new[, names(dt), with = FALSE]), use.names = TRUE, fill = TRUE)
    message(">>> [AgMIP] Disaggregated CLUMONDO cropland into crp|ara and crp|prm across ", uniqueN(cl_m$Ns_reg), " EU countries.")
  }
}

# Energy crops (ecp) are tracked as their own class CRP|ARA|ECP (project decision 2026-12-02).
# GLOBIOM reports land:ecp outside land:crp (TOT = AGR + FOR + NLD + ONV + ECP, verified on
# 20261130_GLOBIOM_generic_output_383.csv); calculate_agmip_cropping_intensity() builds the ECP target.

# Standardize MAGNET pasture (lsp -> grs) under 'land' to align with common taxonomy
if ("magnet" %in% dt$model) {
  dt[model == "magnet" & variable == "land" & item == "lsp", item := "grs"]
}

# Merge IMAGE energy crops (ecp) into arable cropland (crp|ara) under 'land'
if ("image" %in% dt$model) {
  dt[model == "image" & variable == "land" & item == "ecp", item := "crp|ara"]
}

# Negative land and crop areas are set to 0 before harmonization (user decision 2026-12-11). They are
# input errors of the macro model (e.g. GLOBIOM 20261130: ONV in GRC 2000-2020 and MEN 2040-2050, GRS in
# CYP and MLT): the inputs are not corrected otherwise. Every value is logged and saved as a run
# intermediate so the failures can be reported back to the modelling teams.
neg_area <- dt[variable %in% c("land", "area") & value < 0]
if (nrow(neg_area) > 0) {
  neg_sum <- neg_area[, .(rows = .N, n_scen = uniqueN(scenario), years = paste(sort(unique(year)), collapse = " "),
                          min_km2 = min(value) * area_conv_factor, total_km2 = sum(value) * area_conv_factor),
                      by = .(model, variable, Ns_reg, item)]
  warning(sprintf(">>> [AgMIP] Set %d negative land/area value(s) to 0 (total %.3f km2): %s",
                  nrow(neg_area), -sum(neg_area$value) * area_conv_factor,
                  paste(sprintf("%s %s %s:%s (%s; min %.1f km2)", neg_sum$model, neg_sum$Ns_reg, neg_sum$variable,
                                neg_sum$item, neg_sum$years, neg_sum$min_km2), collapse = "; ")), call. = FALSE)
  if (exists("save_intermediate")) save_intermediate(neg_area, "negative_area_values_set_to_zero")
  dt[variable %in% c("land", "area") & value < 0, value := 0]
}

# Land legend rules (BUI/OLD/ONV/NLD): see agmip_land_legend.R
legend_cands <- c("pipelines/AGMIP/agmip_land_legend.R", "agmip_land_legend.R")
legend_script <- legend_cands[file.exists(legend_cands)][1]
if (is.na(legend_script)) stop("agmip_land_legend.R not found.", call. = FALSE)
source(legend_script)

# NLD is an aggregate (NLD == BUI + OLD); assert the identity where all three are reported, then drop it
nld_res <- drop_nld_aggregate(dt[variable == "land", .(model, region, Ns_reg, scenario, year = as.integer(year),
                                                       item, area_km2 = value * area_conv_factor)])
if (nrow(nld_res$dropped) > 0) {
  for (i in seq_len(nrow(nld_res$dropped))) {
    message(sprintf(">>> [AgMIP] %s: NLD is not a target; %.1f km2 (summed over scenarios and years, %d regions) left to the BUI/OLD/ONV rules.",
                    toupper(nld_res$dropped$model[i]), nld_res$dropped$nld_dropped_km2[i], nld_res$dropped$n_regions[i]))
  }
}

dt_land <- dt[variable == "land"]

# Merge with LU mapping to identify aggregates
dt_land <- merge(dt_land, lu_map[variable == "land", .(model_lower, agmip_item, lum_class, is_aggregate)],
                 by.x = c("model_lower", "item"), by.y = c("model_lower", "agmip_item"), all.x = TRUE)

# Remove known aggregates
dt_land <- dt_land[is_aggregate == FALSE | is.na(is_aggregate)]

# Convert 1000 ha -> km2
dt_land[, area_km2 := value * area_conv_factor]

# ---------------------------------------------------------------
# 4.2 Class sources (agmip_class_sources.csv, user decision 2026-12-11): the models give cropland,
#     grassland and forest; BUI, OLD and primary forest come from the start map; ONV is the start-map
#     total minus all other classes (fit_targets_to_start_map below).
# ---------------------------------------------------------------
dt_land <- dt_land[!item %in% c("nld", "ecp")]
dt_land[, year := as.integer(year)]
class_sources <- read_class_sources()

# The model's own natural land, kept only as a cross-check for the ONV ledger
model_natural <- dt[variable == "land" & ((model_lower == "globiom" & item %in% c("onv", "nld")) |
                                          (model_lower == "capri" & item %in% c("onv", "bui", "old"))),
                    .(natural_km2 = sum(value, na.rm = TRUE) * area_conv_factor),
                    by = .(model, Ns_reg, scenario, year = as.integer(year))]

# Model-reported BUI / OLD / ONV are not targets: BUI and OLD come from the start map, ONV is the remainder
not_used <- dt_land[item %in% c("bui", "old", "onv"), .(area_km2 = sum(area_km2, na.rm = TRUE), n_regions = uniqueN(Ns_reg)), by = .(model, item)]
for (i in seq_len(nrow(not_used))) {
  message(sprintf(">>> [AgMIP] %s land:%s not used (%s): %.1f km2 summed over scenarios and years, %d regions.",
                  toupper(not_used$model[i]), not_used$item[i],
                  if (not_used$item[i] == "onv") "ONV is the start-map remainder" else "held at the start map",
                  not_used$area_km2[i], not_used$n_regions[i]))
}
dt_land <- dt_land[!item %in% c("bui", "old", "onv")]

# Start-map BUI/OLD per region, written by compile_agmip_start_map.R in this run (raw 1 km LUM map
# closest to this model's base year). The start map therefore runs before this script (config.R step1_scripts).
nb <- read_intermediate("start_map_static_classes")
setDT(nb)
# Align region keys with the targets (same rule as the harmonization step: case-insensitive)
reg_case <- unique(dt_land[, .(Ns_reg_tgt = Ns_reg, key = toupper(Ns_reg))])
nb[, key := toupper(Ns_reg)]
nb <- merge(nb, reg_case, by = "key", all.x = TRUE)
nb[!is.na(Ns_reg_tgt), Ns_reg := Ns_reg_tgt]
nb[, c("key", "Ns_reg_tgt") := NULL]
# A model region without start-map cells cannot be downscaled: drop it from all targets (logged, with its area)
off_map <- setdiff(unique(toupper(dt$Ns_reg)), toupper(nb$Ns_reg))
if (length(off_map)) {
  off_area <- dt_land[toupper(Ns_reg) %in% off_map, .(km2 = sum(area_km2, na.rm = TRUE) / uniqueN(paste(scenario, year))), by = Ns_reg]
  message(sprintf(">>> [AgMIP] Region(s) outside the start map, not downscaled: %s (model land per scenario-year: %s km2).",
                  paste(off_map, collapse = ", "), paste(sprintf("%s %.0f", off_area$Ns_reg, off_area$km2), collapse = "; ")))
  dt <- dt[!toupper(Ns_reg) %in% off_map]
  dt_land <- dt_land[!toupper(Ns_reg) %in% off_map]
}
message(sprintf(">>> [AgMIP] Start-map BUI/OLD from map year %s (%s).", nb$start_map_year[1], nb$start_map_file[1]))
static_grid <- unique(dt[variable %in% c("land", "area"), .(model, region, Ns_reg, scenario, year = as.integer(year))])
static_res <- add_static_start_map_classes(dt_land, nb, classes = c("bui", "old"), grid = static_grid)
dt_land <- static_res$dt_land
for (i in seq_len(nrow(static_res$sources))) {
  s_i <- static_res$sources[i]
  message(sprintf(">>> [AgMIP] %s %s: source = %s (%.1f km2 in first year).",
                  toupper(s_i$model), toupper(s_i$item), s_i$source, s_i$area_km2_first_year))
}
if (exists("save_intermediate")) save_intermediate(static_res$sources, "land_class_sources")

# ---------------------------------------------------------------
# 4.3 Disaggregate Arable Cropland into Individual Crop Targets
# ---------------------------------------------------------------
ci_script_cands <- c(
  "pipelines/AGMIP/compute_agmip_multi_cropping_index.R",
  "scripts/AGMIP/compute_agmip_multi_cropping_index.R",
  "compute_agmip_multi_cropping_index.R"
)
ci_script <- ci_script_cands[file.exists(ci_script_cands)][1]
if (!is.na(ci_script)) source(ci_script)
ci_res <- calculate_agmip_cropping_intensity(dt, agmip_model_name, lu_map, area_conv_factor = area_conv_factor,
                                             start_map_prm = nb[, .(Ns_reg, prm_base_km2)])
crop_targets_country <- ci_res$crop_physical_targets

# ---------------------------------------------------------------
# 4.4 Forest: FOR|PRIM held at the start map (never harmonized); FOR|MAN from the model
#     (agmip_class_sources.csv: land:for - start-map FOR|PRIM, or land:for where the model's forest
#     has no primary forest, MAGNET)
# ---------------------------------------------------------------
# Deduplicate variable ('land' takes precedence over 'area') before computing forest totals
for_raw <- dt[variable %in% c("land", "area") & item %in% c("for", "for|man", "for|prim")]
for_raw[, var_prio := fifelse(variable == "land", 1L, 2L)]
for_dedup <- for_raw[order(var_prio), .(area_km2 = sum(value * area_conv_factor, na.rm = TRUE)),
                     by = .(model, region, Ns_reg, scenario, year = as.integer(year), item, var_prio)]
for_dedup <- for_dedup[order(var_prio), .SD[1], by = .(model, region, Ns_reg, scenario, year, item)]
# Total forest: explicit 'for' if reported, else the exact sum of 'for|man' + 'for|prim' (never max())
tot_for_dt <- for_dedup[, .(tot_for_km2 = if (any(item == "for")) sum(area_km2[item == "for"]) else sum(area_km2[item %in% c("for|man", "for|prim")])),
                        by = .(model, region, Ns_reg, scenario, year)]
tot_for_dt[, for_rule := vapply(tolower(model), function(m) class_source(class_sources, m, "FOR|MAN"), character(1))]
prim_src <- unique(vapply(unique(tolower(tot_for_dt$model)), function(m) class_source(class_sources, m, "FOR|PRIM"), character(1)))
if (any(prim_src != "start_map")) stop("FOR|PRIM must come from the start map (agmip_class_sources.csv).", call. = FALSE)
for_targets <- merge(tot_for_dt, nb[, .(Ns_reg, prim_base_km2)], by = "Ns_reg", all.x = TRUE)
miss_prim <- unique(for_targets[is.na(prim_base_km2), Ns_reg])
if (length(miss_prim)) message(">>> [AgMIP] No start-map FOR|PRIM for region(s) outside the start map: ", paste(miss_prim, collapse = ", "))
for_targets[is.na(prim_base_km2), prim_base_km2 := 0]
bad_rule <- setdiff(unique(for_targets$for_rule), c("model_minus_start_map", "model"))
if (length(bad_rule)) stop("Unsupported FOR|MAN source in agmip_class_sources.csv: ", paste(bad_rule, collapse = ", "), call. = FALSE)
for_targets[, man_area_km2 := fifelse(for_rule == "model_minus_start_map", tot_for_km2 - prim_base_km2, tot_for_km2)]
neg_man <- for_targets[man_area_km2 < 0]
if (nrow(neg_man)) {
  warning(sprintf(">>> [AgMIP] Model forest is smaller than start-map FOR|PRIM in %d case(s) (FOR|MAN set to 0; %.1f km2 of primary forest not in the model): %s",
                  nrow(neg_man), -sum(neg_man$man_area_km2), paste(unique(paste(neg_man$model, neg_man$Ns_reg)), collapse = ", ")), call. = FALSE)
  for_targets[man_area_km2 < 0, man_area_km2 := 0]
}
for_targets[, prim_area_km2 := prim_base_km2]
message(sprintf(">>> [AgMIP] Forest: FOR|PRIM held at the start map (%.1f km2 per year); FOR|MAN from the model (%s).",
                sum(unique(for_targets[, .(Ns_reg, prim_base_km2)])$prim_base_km2), paste(unique(paste(for_targets$model, for_targets$for_rule)), collapse = ", ")))

forest_targets_country <- rbind(
  for_targets[, .(model, region, Ns_reg, lu_class = "FOR|MAN", scenario, year, area_km2 = man_area_km2)],
  for_targets[, .(model, region, Ns_reg, lu_class = "FOR|PRIM", scenario, year, area_km2 = prim_area_km2)]
)

if (nrow(crop_targets_country) > 0) {
  # If any permanent crops are already disaggregated or present in crop targets (e.g. CRP|PRM or CRP|PRM|FRU),
  # exclude aggregate crp|prm from dt_non_crop to prevent double counting.
  has_prm <- any(grepl("^CRP\\|PRM", crop_targets_country$lu_class))
  
  if (has_prm) {
    dt_non_crop <- dt_land[!item %in% c("crp", "crp|ara", "crp|prm", "agr", "tot", "for", "for|man", "for|prim", "nld")]
  } else {
    dt_non_crop <- dt_land[!item %in% c("crp", "crp|ara", "agr", "tot", "for", "for|man", "for|prim", "nld")]
  }
  
  land_targets_country <- dt_non_crop[, .(
    area_km2 = sum(area_km2, na.rm = TRUE)
  ), by = .(model, region, Ns_reg, lu_class = toupper(item), scenario, year = as.integer(year))]
  
  # Ensure crp|prm is standardized to CRP|PRM
  land_targets_country[lu_class %in% c("CRP|PRM", "PRM"), lu_class := "CRP|PRM"]
  
  # Combine non-cropland, forest Level 2, and crop targets
  LUC_targets_country <- rbindlist(list(land_targets_country, forest_targets_country, crop_targets_country), use.names = TRUE, fill = TRUE)
  message(">>> [AgMIP] Successfully integrated ", uniqueN(crop_targets_country$lu_class), 
          " physical crop types and Level 2 forests (FOR|MAN, FOR|PRIM) into downscaling targets.")
  
  if (nrow(ci_res$ci_summary) > 0) save_intermediate(ci_res$ci_summary, "ci_summary")
  if (nrow(ci_res$crop_physical_yields) > 0) save_intermediate(ci_res$crop_physical_yields, "crop_physical_yields")
} else {
  # Build LUC targets at country level using the raw items (and sum sub-national units e.g. CLUMONDO)
  dt_non_for <- dt_land[!item %in% c("agr", "tot", "for", "for|man", "for|prim", "nld")]
  land_targets_country <- dt_non_for[, .(
    area_km2 = sum(area_km2, na.rm = TRUE)
  ), by = .(model, region, Ns_reg, lu_class = toupper(item), scenario, year = as.integer(year))]
  land_targets_country[lu_class %in% c("CRP|PRM", "PRM"), lu_class := "CRP|PRM"]
  land_targets_country[lu_class %in% c("CRP|ARA", "ARA"), lu_class := "CRP|ARA"]
  
  LUC_targets_country <- rbindlist(list(land_targets_country, forest_targets_country), use.names = TRUE, fill = TRUE)
}

# ---------------------------------------------------------------
# 4.45 Fit to the start map: OLD|FOR pool, ONV as remainder, report where the model needs more land than exists
#      (targets kept there; the start-map harmonization absorbs the shortfall)
# ---------------------------------------------------------------
fit_res <- fit_targets_to_start_map(LUC_targets_country, nb, class_sources)
LUC_targets_country <- fit_res$targets
if (exists("save_intermediate")) {
  save_intermediate(fit_res$shortfall, "land_shortfall")
  onv_ledger <- build_onv_ledger(LUC_targets_country, nb, model_natural)
  save_intermediate(onv_ledger, "onv_pool_ledger")
  message(sprintf(">>> [AgMIP] ONV ledger: largest net take %.1f km2, largest give-back %.1f km2.",
                  max(onv_ledger$onv_net_take_km2), -min(onv_ledger$onv_net_take_km2)))
}

# ---------------------------------------------------------------
# 4.5 Area Integrity Check
# ---------------------------------------------------------------
message(">>> [AgMIP] Checking total land area consistency...")
area_check <- LUC_targets_country[, .(total_area = sum(area_km2, na.rm = TRUE)),
                                  by = .(model, region, Ns_reg, scenario, year)]

area_check[, mean_area := mean(total_area), by = .(model, region, Ns_reg, scenario)]
area_check[, pct_diff := abs(total_area - mean_area) / (mean_area + 1e-9) * 100]

outliers <- area_check[pct_diff > 1.0 | total_area < 0]
if (nrow(outliers) > 0) {
  warning(">>> [AgMIP] WARNING: Unreasonable total area fluctuations (>1%) or negative areas detected:")
  print(outliers[order(-pct_diff), .(model, Ns_reg, scenario, year, total_area = round(total_area, 1), pct_dev = round(pct_diff, 2))])
} else {
  message(">>> [AgMIP] Total area consistency check passed (fluctuations < 1%).")
}

message(">>> [AgMIP] Land-use targets: ", nrow(LUC_targets_country),
        " rows, ", uniqueN(LUC_targets_country$lu_class), " classes: ",
        paste(sort(unique(LUC_targets_country$lu_class)), collapse = ", "))

# Save land targets
save_intermediate(LUC_targets_country, "LUC_targets_country")
message(">>> [AgMIP] Saved LUC_targets_country.")

# ---------------------------------------------------------------
# 5. Extract Crop Area Targets (variable == "area")
# ---------------------------------------------------------------
message(">>> [AgMIP] Extracting crop area targets...")
dt_area <- dt[variable == "area"]

if (nrow(dt_area) > 0) {
  # Merge with LU mapping for area items
  dt_area <- merge(dt_area, lu_map[variable == "area", .(model_lower, agmip_item, agmip_parent, lum_class, lum_hierarchy, is_aggregate)],
                   by.x = c("model_lower", "item"), by.y = c("model_lower", "agmip_item"), all.x = TRUE)

  # Filter to mapped, non-aggregate items
  dt_area <- dt_area[is_aggregate == FALSE & !is.na(lum_class)]

  # Convert 1000 ha -> km2
  dt_area[, area_km2 := value * area_conv_factor]

  crop_parameters <- dt_area[, .(
    model = model,
    region = region,
    Ns_reg = Ns_reg,
    crop_type = item,
    lu_class = toupper(item),
    scenario = scenario,
    year = as.integer(year),
    area_km2 = area_km2
  )]

  # Aggregate to unique key
  crop_parameters <- crop_parameters[,
    .(area_km2 = sum(area_km2, na.rm = TRUE)),
    by = .(model, region, Ns_reg, crop_type, lu_class, scenario, year)
  ]

  message(">>> [AgMIP] Crop parameters: ", nrow(crop_parameters),
          " rows, ", uniqueN(crop_parameters$crop_type), " crop types.")
  save_intermediate(crop_parameters, "crop_parameters")
  message(">>> [AgMIP] Saved crop_parameters.")
} else {
  message(">>> [AgMIP] No 'area' variable data found for this model.")
}

# ---------------------------------------------------------------
# 6. Extract Livestock (variable == "annr")
# ---------------------------------------------------------------
message(">>> [AgMIP] Extracting livestock data...")
dt_lsu <- dt[variable == "annr"]

if (nrow(dt_lsu) > 0) {
  livestock_parameters <- dt_lsu[, .(
    model = model,
    region = region,
    Ns_reg = Ns_reg,
    livestock_type = item,
    scenario = scenario,
    year = as.integer(year),
    lsu_1000 = value  # already in 1000 LSU
  )]

  # Aggregate
  livestock_parameters <- livestock_parameters[,
    .(lsu_1000 = sum(lsu_1000, na.rm = TRUE)),
    by = .(model, region, Ns_reg, livestock_type, scenario, year)
  ]

  message(">>> [AgMIP] Livestock parameters: ", nrow(livestock_parameters), " rows.")
  save_intermediate(livestock_parameters, "livestock_parameters")
  message(">>> [AgMIP] Saved livestock_parameters.")
} else {
  message(">>> [AgMIP] No 'annr' variable data found for this model.")
}

# ---------------------------------------------------------------
# 7. Extract Production Data (variable == "prod")
# ---------------------------------------------------------------
message(">>> [AgMIP] Extracting production data...")
dt_prod <- dt[variable == "prod"]

if (nrow(dt_prod) > 0) {
  production_targets <- dt_prod[, .(
    model = model,
    region = region,
    Ns_reg = Ns_reg,
    crop_type = item,
    scenario = scenario,
    year = as.integer(year),
    value = value,
    unit = unit
  )]

  message(">>> [AgMIP] Production targets: ", nrow(production_targets), " rows.")
  save_intermediate(production_targets, "OUTPUT_targets")
  message(">>> [AgMIP] Saved OUTPUT_targets.")
} else {
  message(">>> [AgMIP] No 'prod' variable data found for this model.")
}

# ---------------------------------------------------------------
# 8. Extract Other Parameters (Inputs, Economics, Emissions, etc.)
# ---------------------------------------------------------------
message(">>> [AgMIP] Extracting other parameters (inputs, economics, etc.)...")
dt_other <- dt[!variable %in% c("land", "area", "annr", "prod")]

if (nrow(dt_other) > 0) {
  other_parameters <- dt_other[, .(
    model = model,
    region = region,
    Ns_reg = Ns_reg,
    variable = variable,
    item = item,
    scenario = scenario,
    year = as.integer(year),
    value = value,
    unit = unit
  )]

  # Aggregate in case of duplicates
  other_parameters <- other_parameters[,
    .(value = sum(value, na.rm = TRUE)),
    by = .(model, region, Ns_reg, variable, item, scenario, year, unit)
  ]

  message(">>> [AgMIP] Other parameters: ", nrow(other_parameters), " rows.")
  save_intermediate(other_parameters, "other_parameters")
  message(">>> [AgMIP] Saved other_parameters.")
} else {
  message(">>> [AgMIP] No other variable data found for this model.")
}

# ---------------------------------------------------------------
# 9. Summary
# ---------------------------------------------------------------
message("\n>>> [AgMIP] ===== COMPILATION SUMMARY =====")
message(">>> [AgMIP] Model: ", agmip_model_name)
message(">>> [AgMIP] Scenarios: ", paste(sort(unique(dt$scenario)), collapse = ", "))
message(">>> [AgMIP] Years: ", paste(sort(unique(as.integer(dt$year))), collapse = ", "))
message(">>> [AgMIP] Regions: ", uniqueN(dt$Ns_reg), " (",
        paste(sort(unique(dt$Ns_reg)), collapse = ", "), ")")
message(">>> [AgMIP] Land-use target classes: ",
        paste(sort(unique(LUC_targets_country$lu_class)), collapse = ", "))
message(">>> [AgMIP] ================================\n")

# Clean up
rm(dt, dt_land)
if (exists("dt_area")) rm(dt_area)
if (exists("dt_lsu")) rm(dt_lsu)
if (exists("dt_prod")) rm(dt_prod)
if (exists("dt_other")) rm(dt_other)
gc(verbose = FALSE)
