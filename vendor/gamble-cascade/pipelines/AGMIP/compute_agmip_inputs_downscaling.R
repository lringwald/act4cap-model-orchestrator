# ===============================================================
# compute_agmip_inputs_downscaling.R
# ===============================================================
# Step 5a: Production and Input Indices Downscaling for AgMIP
# Allocates crop production and agricultural inputs (fertilizer N, P,
# balances, pesticides, water) to 10km pixels with downscaled cropland,
# using the macro model's own per-hectare rates (see Allocation Principle).
#
# Supported Indicators (if available from macro model reporting):
# - FRTN: Total Fertilizer Nitrogen (1000 t -> metric tons, kg N/ha)
# - FRTIN: Inorganic Fertilizer Nitrogen (1000 t -> metric tons, kg N/ha)
# - FRTON: Organic Fertilizer Nitrogen (1000 t -> metric tons, kg N/ha)
# - NBAL: Gross Nitrogen Balance (1000 t -> metric tons, kg N/ha)
# - FRTP: Total Fertilizer Phosphorus (1000 t -> metric tons, kg P/ha)
# - FRTIP: Inorganic Fertilizer Phosphorus (1000 t -> metric tons, kg P/ha)
# - FRTOP: Organic Fertilizer Phosphorus (1000 t -> metric tons, kg P/ha)
# - PBAL: Gross Phosphorus Balance (1000 t -> metric tons, kg P/ha)
# - PEST: Use of chemical pesticides (t -> metric tons, kg/ha)
# - PESTH: Use of more hazardous pesticides (t -> metric tons, kg/ha)
# - PROD: Crop production (1000 t -> metric tons, t/ha yield)
# - WATR: Irrigation water consumption (km3 -> m3, mm depth)
#
# Allocation Principle (per-hectare route, user decision 2026-12-16):
# - Rate of a crop class = the model item's value / the model's area for the
#   classes taking that item (LUC_targets_country, after the multi-cropping
#   adjustment), applied to the downscaled class area. Nothing is redistributed.
# - Other crops, unclassified arable (and plain CRP|ARA) share the model's `ocr`
#   item over their combined model area.
# - A missing sub-item whose siblings are reported is 0; the group item applies
#   only when no sibling is reported. CRP|PRM|OTH takes crp|prm minus the named
#   permanent crops when crp|prm is reported.
# - No model item for a class (or no data for a country) = NA ("not modelled"),
#   never 0.
# - Variables reported only as agr/tot (no crop detail) are not put on crop
#   classes: their rate is the value / model cropland + grassland, applied to
#   downscaled cropland + grassland, and written as separate "_agland" layers.
# - Outputs: a ledger of every item (model value, model area, map area, rate,
#   placed, area gap), the national validation per variable, and a report of
#   implausible model rates (> 3x the model's crop average in the country,
#   input without area, the `ocr` rate on its own area).
# ===============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(terra)
  library(cli)
  library(arrow)
  library(qs2)
})

if (!exists("read_intermediate")) {
  aux_cands <- c("scripts/core/aux_codes.R", "scripts/aux_codes.R")
  source(aux_cands[file.exists(aux_cands)][1])
}
if (!exists("current_model_cfg")) {
  cfg_cands <- c("pipelines/AGMIP/config.R", "scripts/AGMIP/config.R")
  source(cfg_cands[file.exists(cfg_cands)][1])
}
if (!exists("model_name")) model_name <- "AGMIP"
if (!exists("run_basename")) run_basename <- paste0("AgMIP_", toupper(current_model_cfg$agmip_model_name))
if (!exists("RUN_DATE")) RUN_DATE <- format(Sys.Date(), "%Y%m%d")
if (!exists("paths")) {
  paths <- list(
    temp = current_model_cfg$temp_dir,          # required by config.R (.agmip_output_root), no default here
    output_dir = current_model_cfg$output_dir,
    gridwork_dir = "data/aux_files/"
  )
}

run_agmip_inputs_downscaling <- function() {
  cli_h1("AgMIP Step 5a: Production & Agricultural Input Indicators Downscaling")

  # ---------------------------------------------------------------
  # 0. Context & Paths
  # ---------------------------------------------------------------
  scen_name <- if (exists("safe_scen_chunk")) safe_scen_chunk else if (exists("scen_chunk")) scen_chunk else "base"
  prefix <- if (exists("output_prefix")) output_prefix else paste0("DS_AgMIP_", toupper(current_model_cfg$agmip_model_name), "_10km_", format(Sys.Date(), "%Y%m%d"))
  base_out <- if (exists("paths") && !is.null(paths$output_dir)) paths$output_dir else current_model_cfg$output_dir
  if (is.null(base_out) || !nzchar(base_out)) stop("No output directory: set AGMIP_OUTPUT_DIR (pipelines/AGMIP/config.R)")
  out_dir <- if (grepl(prefix, base_out) || identical(basename(base_out), "gamble-cascade") ||
                 identical(Sys.getenv("AGMIP_DIRECT_OUTPUT_DIR", ""), "1") ||
                 isTRUE(get0(".OUTPUT_DIR_READY", envir = .GlobalEnv))) base_out else file.path(base_out, prefix)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  model_tag <- if (exists("current_model_cfg") && !is.null(current_model_cfg$agmip_model_name)) {
    tolower(current_model_cfg$agmip_model_name)
  } else {
    "globiom"
  }

  cli_alert_info("Macro model: {toupper(model_tag)} | Scenario: {scen_name}")
  cli_alert_info("Output directory: {out_dir}")

  # ---------------------------------------------------------------
  # 1. Load Downscaled Cropland Areas (from Step 4)
  # ---------------------------------------------------------------
  lu_file <- if (exists("files") && !is.null(files$lu_output) && file.exists(files$lu_output)) {
    files$lu_output
  } else {
    pq_cand <- file.path(out_dir, paste0(prefix, "_lu_", scen_name, ".parquet"))
    if (file.exists(pq_cand)) pq_cand else file.path(out_dir, paste0(prefix, "_lu_", scen_name, ".csv"))
  }

  if (!file.exists(lu_file)) {
    fallback_pq <- file.path(out_dir, paste0(prefix, "_lu.parquet"))
    fallback_lu <- file.path(out_dir, paste0(prefix, "_lu.csv"))
    if (file.exists(fallback_pq)) {
      lu_file <- fallback_pq
    } else if (file.exists(fallback_lu)) {
      lu_file <- fallback_lu
    } else {
      stop(sprintf(
        "Downscaled Land Use output file not found for %s (%s): '%s'. Cross-model/cross-scenario globbing is prohibited.",
        toupper(model_tag), scen_name, lu_file
      ), call. = FALSE)
    }
  }

  cli_alert_info("Loading downscaled cropland from: {basename(lu_file)}")
  lu_dt <- if (grepl("\\.parquet$", lu_file, ignore.case = TRUE)) as.data.table(arrow::read_parquet(lu_file, memory_map = FALSE)) else fread(lu_file)
  
  # Normalize column names
  for (col in c("times", "year", "time")) {
    if (col %in% names(lu_dt)) setnames(lu_dt, col, "year", skip_absent = TRUE)
  }
  for (col in c("value", "area_km2", "area")) {
    if (col %in% names(lu_dt)) setnames(lu_dt, col, "crp_area_km2", skip_absent = TRUE)
  }
  
  # Filter to Cropland activities (preserve individual crop classes per pixel)
  crp_dt <- lu_dt[grepl("CRP|CROP", lu, ignore.case = TRUE) & crp_area_km2 > 0]
  if (nrow(crp_dt) == 0) {
    cli_alert_warning("No cropland found with positive area. Checking all lu classes...")
    crp_dt <- lu_dt[grepl("CRP|CROP", lu, ignore.case = TRUE) & crp_area_km2 > 0]
  }
  crp_dt[, year := as.integer(year)]
  crp_dt[, ns := as.integer(gsub("_.*", "", ns))]
  
  # Keep individual crop classes per pixel
  crp_dt <- crp_dt[, .(crp_area_km2 = sum(crp_area_km2, na.rm = TRUE)), by = .(ns, Ns_reg, year, lu)]
  
  unique_crops <- sort(unique(crp_dt$lu))
  cli_alert_success("Loaded {nrow(crp_dt)} crop records across {length(unique_crops)} crop classes: {paste(unique_crops, collapse=', ')}")

  # ---------------------------------------------------------------
  # 2. Load Macro Model Targets from Step 1 Intermediates
  # ---------------------------------------------------------------
  cli_alert_info("Loading macro model targets from Step 1...")
  oth_params <- read_intermediate("other_parameters", apply_filters = FALSE)
  prod_targets <- read_intermediate("OUTPUT_targets", apply_filters = FALSE)

  # Filter to current scenario and model
  f_sub <- data.table()
  if (!is.null(oth_params) && nrow(oth_params) > 0) {
    f_sub <- oth_params[tolower(model) == model_tag]
    if ("scenario" %in% names(f_sub) && scen_name != "ALL") {
      f_sub <- f_sub[scenario == scen_name]
    }
    f_sub[, variable := tolower(variable)]
    f_sub[, item := tolower(item)]
  }

  p_model <- data.table()
  if (!is.null(prod_targets) && nrow(prod_targets) > 0) {
    p_model <- prod_targets[tolower(model) == model_tag]
    if ("scenario" %in% names(p_model) && scen_name != "ALL") {
      p_model <- p_model[scenario == scen_name]
    }
  }

  ds_crop_inputs <- copy(crp_dt)

  # Downscaled grassland (needed for the agricultural-land average of farm-wide totals)
  grs_dt <- lu_dt[lu == "GRS" & crp_area_km2 > 0]
  grs_dt[, `:=`(year = as.integer(year), ns = as.integer(gsub("_.*", "", ns)))]
  grs_dt <- grs_dt[, .(grs_area_km2 = sum(crp_area_km2, na.rm = TRUE)), by = .(ns, Ns_reg, year)]

  # ---------------------------------------------------------------
  # 3. Model areas per class (denominators of the per-hectare rates)
  # ---------------------------------------------------------------
  # Per-hectare route (user decision 2026-12-16, findings doc "Input items"): every rate and yield is the
  # model's item value divided by the model's own area for that item, taken from the land targets after the
  # multi-cropping adjustment (LUC_targets_country), and applied to the downscaled area of the matching class.
  # Nothing is redistributed between classes, so national totals differ from the model totals only where the
  # downscaled land misses the model's area; every gap is written to a ledger.
  luc_t <- read_intermediate("LUC_targets_country", apply_filters = FALSE)
  if (is.null(luc_t) || nrow(luc_t) == 0) stop("Step 5a: LUC_targets_country intermediate is missing or empty: the per-hectare rates need the model areas.", call. = FALSE)
  luc_t <- as.data.table(luc_t)[tolower(model) == model_tag]
  if ("scenario" %in% names(luc_t) && scen_name != "ALL") luc_t <- luc_t[scenario == scen_name]
  luc_t <- luc_t[, .(target_km2 = sum(area_km2, na.rm = TRUE)), by = .(Ns_reg, year = as.integer(year), lu = lu_class)]
  crop_targets <- luc_t[startsWith(lu, "CRP")]
  grs_targets  <- luc_t[lu == "GRS"]

  # Item roles
  livestock_items <- c("lsp", "rum", "dry", "oap", "nrm", "fsh", "for")
  is_livestock <- function(x) x %in% livestock_items | grepl("^(rum|nrm|lsp)\\|", x)
  aggregate_items <- c("agr", "tot", "total", "crp", "crp|ara", "crp|prm")
  prm_named_items <- c("vfn|fru", "vfn|nut", "fru", "nut")

  # Class -> item for one country-year, given the items S the model reports there.
  # Returns list(key, status): key is the item (or "crp|prm-rest") whose rate the class takes; status explains
  # a class that gets no rate ("not_modelled" = NA, "item_not_reported_zero" / "subitem_missing_zero" = 0).
  resolve_class <- function(cl, S) {
    parts <- strsplit(cl, "\\|")[[1]]
    lp <- tolower(parts)
    if ("PRM" %in% parts) {
      if (length(parts) == 3) {
        if (parts[3] == "OTH") {
          if ("crp|prm" %in% S) return(list(key = "crp|prm-rest", status = "placed"))
          return(list(key = NA_character_, status = "not_modelled"))
        }
        for (k in c(paste0("vfn|", lp[3]), lp[3])) if (k %in% S) return(list(key = k, status = "placed"))
        return(list(key = NA_character_, status = "not_modelled"))
      }
      for (k in c("crp|prm", "prm")) if (k %in% S) return(list(key = k, status = "placed"))
      return(list(key = NA_character_, status = "not_modelled"))
    }
    # Arable: other crops, unclassified arable and plain CRP|ARA share the model's other-crops item (option B)
    if (length(parts) == 2 || parts[3] %in% c("OTH", "OCR")) {
      if ("ocr" %in% S) return(list(key = "ocr", status = "placed"))
      return(list(key = NA_character_, status = "item_not_reported_zero"))
    }
    if (length(parts) == 4) {
      sub <- paste0(lp[3], "|", lp[4])
      if (sub %in% S) return(list(key = sub, status = "placed"))
      if (lp[4] %in% S) return(list(key = lp[4], status = "placed"))
      if (any(startsWith(S, paste0(lp[3], "|")))) return(list(key = NA_character_, status = "subitem_missing_zero"))
      if (lp[3] %in% S) return(list(key = lp[3], status = "placed"))
      return(list(key = NA_character_, status = "item_not_reported_zero"))
    }
    if (lp[3] %in% S) return(list(key = lp[3], status = "placed"))
    list(key = NA_character_, status = "item_not_reported_zero")
  }

  # One variable: rates per (Ns_reg, year, lu) for the crop classes, agricultural-land rates for farm-wide
  # totals, and the ledger. `tbl` holds Ns_reg, year, item, value in model units; `fac` converts model units to
  # output units (t or m3); rates are in output units per km2 of model area.
  ledger_all <- list()
  allocate_per_ha <- function(var, tbl, fac, allow_negative = FALSE, farm_allowed = TRUE) {
    led <- list()
    crop_rates <- list(); farm_rates <- list()
    if (is.null(tbl) || nrow(tbl) == 0) return(list(crop = data.table(), farm = data.table(), ledger = data.table()))
    tbl <- tbl[!is.na(value), .(value = sum(value)), by = .(Ns_reg, year = as.integer(year), item = tolower(item))]
    if (!allow_negative && any(tbl$value < 0)) {
      neg <- tbl[value < 0]
      led[[length(led) + 1]] <- neg[, .(variable = var, Ns_reg, year, item, lu = NA_character_, route = "crop", status = "negative_value_not_placed",
                                        model_value = value * fac, target_km2 = NA_real_, map_km2 = NA_real_, rate_per_km2 = NA_real_)]
      tbl <- tbl[value >= 0]
    }
    ny <- unique(c(paste(tbl$Ns_reg, tbl$year), paste(ds_crop_inputs$Ns_reg, ds_crop_inputs$year)))
    map_area <- ds_crop_inputs[, .(map_km2 = sum(crp_area_km2)), by = .(Ns_reg, year, lu)]
    for (k in ny) {
      reg <- sub(" .*", "", k); yr <- as.integer(sub(".* ", "", k))
      tv <- tbl[Ns_reg == reg & year == yr]
      S <- tv$item
      V <- setNames(tv$value, tv$item)
      classes <- unique(c(crop_targets[Ns_reg == reg & year == yr & target_km2 > 0, lu], map_area[Ns_reg == reg & year == yr, lu]))
      if (length(classes) == 0) next
      tg <- setNames(crop_targets[Ns_reg == reg & year == yr][match(classes, lu), target_km2], classes); tg[is.na(tg)] <- 0
      ma <- setNames(map_area[Ns_reg == reg & year == yr][match(classes, lu), map_km2], classes); ma[is.na(ma)] <- 0
      if (length(S) == 0) {
        crop_rates[[k]] <- data.table(Ns_reg = reg, year = yr, lu = classes, rate = NA_real_, status = "not_modelled")
        led[[length(led) + 1]] <- data.table(variable = var, Ns_reg = reg, year = yr, item = NA_character_, lu = classes, route = "none", status = "not_modelled",
                                             model_value = NA_real_, target_km2 = tg, map_km2 = ma, rate_per_km2 = NA_real_)
        next
      }
      crop_level <- S[!S %in% aggregate_items & !is_livestock(S)]
      if (length(crop_level) == 0) {
        # No crop detail: crop total over all crop classes, else farm-wide total over cropland + grassland
        if ("crp" %in% S || !farm_allowed) {
          if (!"crp" %in% S) {
            crop_rates[[k]] <- data.table(Ns_reg = reg, year = yr, lu = classes, rate = NA_real_, status = "not_modelled")
            next
          }
          den <- sum(tg); val <- V[["crp"]] * fac
          r <- if (den > 0) val / den else NA_real_
          crop_rates[[k]] <- data.table(Ns_reg = reg, year = yr, lu = classes, rate = r, status = if (den > 0) "crop_total_only" else "input_without_area")
          led[[length(led) + 1]] <- data.table(variable = var, Ns_reg = reg, year = yr, item = "crp", lu = paste(classes, collapse = ";"), route = "crop_total",
                                               status = if (den > 0) "placed" else "input_without_area", model_value = val, target_km2 = den, map_km2 = sum(ma), rate_per_km2 = r)
        } else {
          it <- if ("agr" %in% S) "agr" else if ("tot" %in% S) "tot" else "total"
          gt <- grs_targets[Ns_reg == reg & year == yr, sum(target_km2)]
          gm <- grs_dt[Ns_reg == reg & year == yr, sum(grs_area_km2)]
          den <- sum(tg) + gt; val <- V[[it]] * fac
          r <- if (den > 0) val / den else NA_real_
          crop_rates[[k]] <- data.table(Ns_reg = reg, year = yr, lu = classes, rate = NA_real_, status = "farm_wide_total")
          farm_rates[[k]] <- data.table(Ns_reg = reg, year = yr, rate = r)
          led[[length(led) + 1]] <- data.table(variable = var, Ns_reg = reg, year = yr, item = it, lu = "CRP+GRS", route = "agricultural_land",
                                               status = if (den > 0) "placed" else "input_without_area", model_value = val, target_km2 = den, map_km2 = sum(ma) + gm, rate_per_km2 = r)
        }
        next
      }
      # Crop route
      res <- lapply(classes, resolve_class, S = S)
      key <- vapply(res, `[[`, "", "key"); st <- vapply(res, `[[`, "", "status")
      cr <- data.table(lu = classes, ikey = key, status = st, tg = tg, ma = ma)
      kv <- function(kk) {
        if (kk == "crp|prm-rest") return((V[["crp|prm"]] - sum(V[intersect(prm_named_items, S)])) * fac)
        V[[kk]] * fac
      }
      cr[, rate := NA_real_]
      cr[status %in% c("item_not_reported_zero", "subitem_missing_zero"), rate := 0]
      for (kk in unique(na.omit(cr$ikey))) {
        den <- cr[ikey == kk & !is.na(ikey), sum(tg)]; val <- kv(kk)
        if (kk == "crp|prm-rest" && val < 0) {
          cr[ikey == kk, `:=`(rate = NA_real_, status = "negative_remainder")]
        } else if (den > 0) {
          cr[ikey == kk, rate := val / den]
        } else {
          cr[ikey == kk, `:=`(rate = NA_real_, status = if (val != 0) "input_without_area" else "placed")]
          if (val == 0) cr[ikey == kk, rate := 0]
        }
        led[[length(led) + 1]] <- data.table(variable = var, Ns_reg = reg, year = yr, item = kk, lu = paste(cr[ikey == kk, lu], collapse = ";"), route = "crop",
                                             status = cr[ikey == kk, status][1], model_value = val, target_km2 = den, map_km2 = cr[ikey == kk, sum(ma)],
                                             rate_per_km2 = if (den > 0) val / den else NA_real_)
      }
      zero_na <- cr[is.na(ikey)]
      if (nrow(zero_na) > 0) led[[length(led) + 1]] <- zero_na[, .(variable = var, Ns_reg = reg, year = yr, item = NA_character_, lu, route = "crop", status,
                                                                     model_value = NA_real_, target_km2 = tg, map_km2 = ma, rate_per_km2 = rate)]
      # Reported crop items that no class with model area takes (e.g. input on a crop with zero area)
      used <- unique(na.omit(cr[tg > 0, ikey]))
      if ("crp|prm-rest" %in% used) used <- c(used, "crp|prm", intersect(prm_named_items, S))
      parents <- crop_level[vapply(crop_level, function(x) any(startsWith(S, paste0(x, "|"))), logical(1))]
      orphan <- setdiff(crop_level, c(used, parents))
      orphan <- orphan[abs(V[orphan]) > 0]
      if (length(orphan) > 0) led[[length(led) + 1]] <- data.table(variable = var, Ns_reg = reg, year = yr, item = orphan, lu = NA_character_, route = "crop",
                                                                   status = "input_without_area", model_value = V[orphan] * fac, target_km2 = 0, map_km2 = 0, rate_per_km2 = NA_real_)
      crop_rates[[k]] <- cr[, .(Ns_reg = reg, year = yr, lu, rate, status)]
    }
    list(crop = rbindlist(crop_rates), farm = rbindlist(farm_rates), ledger = rbindlist(led, fill = TRUE))
  }

  # Applies a variable's rates: crop columns on ds_crop_inputs, agricultural-land columns on agland_dt
  agland_dt <- unique(rbind(ds_crop_inputs[, .(ns, Ns_reg, year)], grs_dt[, .(ns, Ns_reg, year)]))
  agland_dt <- merge(agland_dt, ds_crop_inputs[, .(crop_km2 = sum(crp_area_km2)), by = .(ns, Ns_reg, year)], by = c("ns", "Ns_reg", "year"), all.x = TRUE)
  agland_dt <- merge(agland_dt, grs_dt, by = c("ns", "Ns_reg", "year"), all.x = TRUE)
  agland_dt[is.na(crop_km2), crop_km2 := 0]; agland_dt[is.na(grs_area_km2), grs_area_km2 := 0]
  agland_dt[, agland_km2 := crop_km2 + grs_area_km2]
  agland_cols <- character(0)
  apply_rates <- function(res, var, total_col, rate_col, rate_conv) {
    if (nrow(res$ledger) > 0) ledger_all[[var]] <<- res$ledger
    # crop columns only when some class has a model rate (a variable reported only as a farm-wide total gets
    # agricultural-land columns instead of empty crop columns)
    if (nrow(res$crop) > 0 && any(!is.na(res$crop$rate))) {
      ds_crop_inputs[res$crop, on = .(Ns_reg, year, lu), rate_tmp := i.rate]
      if (!"rate_tmp" %in% names(ds_crop_inputs)) ds_crop_inputs[, rate_tmp := NA_real_]
      ds_crop_inputs[, (total_col) := crp_area_km2 * rate_tmp]
      ds_crop_inputs[, (rate_col) := rate_tmp * rate_conv]
      ds_crop_inputs[, rate_tmp := NULL]
    }
    if (nrow(res$farm) > 0) {
      tc <- paste0(total_col, "_agland"); rc <- paste0(rate_col, "_agland")
      agland_dt[res$farm, on = .(Ns_reg, year), rate_tmp := i.rate]
      agland_dt[, (tc) := agland_km2 * rate_tmp]
      agland_dt[, (rc) := rate_tmp * rate_conv]
      agland_dt[, rate_tmp := NULL]
      agland_cols <<- c(agland_cols, tc, rc)
    }
  }

  # ---------------------------------------------------------------
  # 4. Crop Production & Yield
  # ---------------------------------------------------------------
  cli_alert_info("Calculating crop production from the model yields per hectare...")
  prod_t_table <- if (nrow(p_model) > 0) {
    if ("crop_type" %in% names(p_model)) {
      p_model[, .(Ns_reg, year = as.integer(year), item = tolower(crop_type), value)]
    } else {
      p_model[, .(Ns_reg, year = as.integer(year), item = tolower(item), value)]
    }
  } else data.table()

  # Rates: output units per km2; conversions to the per-ha / mm columns
  res_prod <- allocate_per_ha("prod", prod_t_table, fac = 1000, farm_allowed = FALSE)     # 1000 t -> t
  apply_rates(res_prod, "prod", "Crop_Production_tons", "Crop_Yield_t_ha", 1 / 100)       # t/km2 -> t/ha
  if (!"Crop_Production_tons" %in% names(ds_crop_inputs)) ds_crop_inputs[, `:=`(Crop_Production_tons = NA_real_, Crop_Yield_t_ha = NA_real_)]

  # ---------------------------------------------------------------
  # 5. Agricultural Inputs & Balances
  # ---------------------------------------------------------------
  has_var <- function(var_name) nrow(f_sub) > 0 && any(f_sub$variable == tolower(var_name))
  get_var_table <- function(var_names) {
    if (nrow(f_sub) == 0) return(data.table())
    f_sub[variable %in% tolower(var_names), .(value = sum(value, na.rm = TRUE)), by = .(Ns_reg, year = as.integer(year), item = tolower(item))]
  }
  # variable, model columns, total column, rate column, unit factor to t (or m3), rate conversion from per km2, negatives allowed
  var_specs <- list(
    list("frtn",  NULL,              "Total_N_tons",          "N_total_kg_ha",   1000, 10, FALSE),
    list("frtin", "frtin",           "Total_N_mineral_tons",  "N_mineral_kg_ha", 1000, 10, FALSE),
    list("frton", "frton",           "Total_N_organic_tons",  "N_organic_kg_ha", 1000, 10, FALSE),
    list("nbal",  "nbal",            "Total_N_balance_tons",  "N_balance_kg_ha", 1000, 10, TRUE),
    list("frtp",  NULL,              "Total_P_tons",          "P_total_kg_ha",   1000, 10, FALSE),
    list("frtip", "frtip",           "Total_P_mineral_tons",  "P_mineral_kg_ha", 1000, 10, FALSE),
    list("frtop", "frtop",           "Total_P_organic_tons",  "P_organic_kg_ha", 1000, 10, FALSE),
    list("pbal",  "pbal",            "Total_P_balance_tons",  "P_balance_kg_ha", 1000, 10, TRUE),
    list("pest",  "pest",            "Total_Pest_tons",       "Pest_kg_ha",      1,    10, FALSE),
    list("pesth", "pesth",           "Total_Pesth_tons",      "Pesth_kg_ha",     1,    10, FALSE),
    list("watr",  "watr",            "Total_Water_m3",        "Water_mm",        1e9,  1 / 1000, FALSE)
  )
  var_tables <- list()
  for (vs in var_specs) {
    v <- vs[[1]]
    # FRTN / FRTP: explicit total if reported, otherwise mineral + organic (never both)
    tbl <- if (v == "frtn") { if (has_var("frtn")) get_var_table("frtn") else if (has_var("frtin") && has_var("frton")) get_var_table(c("frtin", "frton")) else NULL
           } else if (v == "frtp") { if (has_var("frtp")) get_var_table("frtp") else if (has_var("frtip") && has_var("frtop")) get_var_table(c("frtip", "frtop")) else NULL
           } else if (has_var(vs[[2]])) get_var_table(vs[[2]]) else NULL
    if (is.null(tbl)) next
    cli_alert_success("Per-hectare allocation: {toupper(v)}")
    var_tables[[v]] <- tbl
    res <- allocate_per_ha(v, tbl, fac = vs[[5]], allow_negative = vs[[7]])
    apply_rates(res, v, vs[[3]], vs[[4]], vs[[6]])
  }

  # ---------------------------------------------------------------
  # 6. Ledger, national check and implausibility report
  # ---------------------------------------------------------------
  cli_h2("Validation: ledger, national totals and implausible model rates")
  ledger <- rbindlist(ledger_all, fill = TRUE)
  ledger[, `:=`(model = model_tag, scenario = scen_name)]
  ledger[, placed := fifelse(status == "placed", rate_per_km2 * map_km2, 0)]
  ledger[, area_gap_value := fifelse(status == "placed", rate_per_km2 * (map_km2 - target_km2), NA_real_)]
  setcolorder(ledger, c("model", "scenario", "variable", "Ns_reg", "year", "route", "item", "lu", "status"))
  fwrite(ledger, file.path(out_dir, paste0(prefix, "_inputs_ledger_", scen_name, ".csv")))

  # National totals: model total of the route used vs placed (output units: t, m3)
  tot_col <- c(prod = "Crop_Production_tons", setNames(vapply(var_specs, `[[`, "", 3), vapply(var_specs, `[[`, "", 1)))
  nat <- rbindlist(lapply(names(ledger_all), function(v) {
    tc <- tot_col[[v]]
    tbl <- if (v == "prod") prod_t_table else var_tables[[v]]
    fac <- if (v == "prod") 1000 else var_specs[[which(vapply(var_specs, `[[`, "", 1) == v)]][[5]]
    top <- tbl[, { pick <- intersect(c("crp", "agr", "tot", "total"), item)[1]
                   list(model_item = pick, model_total = if (is.na(pick)) NA_real_ else sum(value[item == pick]) * fac) }, by = .(Ns_reg, year = as.integer(year))]
    pc <- if (tc %in% names(ds_crop_inputs)) ds_crop_inputs[, .(placed_crop = sum(get(tc), na.rm = TRUE)), by = .(Ns_reg, year)] else data.table(Ns_reg = character(), year = integer(), placed_crop = numeric())
    ac <- paste0(tc, "_agland")
    pa <- if (ac %in% names(agland_dt)) agland_dt[, .(placed_agland = sum(get(ac), na.rm = TRUE)), by = .(Ns_reg, year)] else data.table(Ns_reg = character(), year = integer(), placed_agland = numeric())
    x <- merge(merge(top, pc, by = c("Ns_reg", "year"), all = TRUE), pa, by = c("Ns_reg", "year"), all = TRUE)
    x[is.na(placed_crop), placed_crop := 0]; x[is.na(placed_agland), placed_agland := 0]
    x[, `:=`(variable = v, placed = placed_crop + placed_agland)]
    x[, gap_pct := fifelse(!is.na(model_total) & abs(model_total) > 0, round(100 * (placed - model_total) / abs(model_total), 3), NA_real_)]
    # items actually used (their model values): the gap to these is the land-area gap alone; the difference
    # between this and the model total is coverage (e.g. CAPRI's crp leaves out energy crops, input on items
    # without area, classes not modelled)
    used <- ledger[variable == v & status == "placed", .(items_used_total = sum(model_value)), by = .(Ns_reg, year)]
    x <- merge(x, used, by = c("Ns_reg", "year"), all.x = TRUE)
    x[, gap_vs_items_pct := fifelse(!is.na(items_used_total) & abs(items_used_total) > 0, round(100 * (placed - items_used_total) / abs(items_used_total), 3), NA_real_)]
    x
  }), fill = TRUE)
  setcolorder(nat, c("variable", "Ns_reg", "year", "model_item", "model_total", "items_used_total", "placed_crop", "placed_agland", "placed", "gap_pct", "gap_vs_items_pct"))
  val_csv <- file.path(out_dir, paste0(prefix, "_inputs_national_validation_", scen_name, ".csv"))
  fwrite(nat, val_csv)
  big_gap <- nat[!is.na(gap_vs_items_pct) & abs(gap_vs_items_pct) > 1]
  cov_gap <- nat[!is.na(gap_pct) & abs(gap_pct) > 1]
  if (nrow(big_gap) > 0) {
    cli_alert_warning("{nrow(big_gap)} country-year-variable totals differ from the model items used by more than 1 % (downscaled land misses the model area; see the ledger).")
  } else cli_alert_success("All national totals within 1 % of the model items used (land-area gaps below 1 %).")
  if (nrow(cov_gap) > 0) cli_alert_info("{nrow(cov_gap)} country-year-variable totals differ from the model's headline total (crp/agr/tot) by more than 1 % (coverage: see gap_pct and the ledger).")
  n_nm <- ledger[status == "not_modelled", uniqueN(paste(variable, Ns_reg, year, lu))]
  n_iwa <- ledger[status == "input_without_area", .N]
  cli_alert_info("Ledger: {n_nm} variable-country-year-class cases not modelled (NA), {n_iwa} items with input but no model area (not placed).")

  # Implausibility: rates above 3 x the model's own crop average in the country, items with input but no
  # area, and the other-crops item's rate on its own area (user decision 2026-12-16)
  imp <- ledger[route == "crop" & status == "placed" & !is.na(item) & target_km2 > 0]
  avg <- ledger[route == "crop" & status == "placed" & !is.na(item) & target_km2 > 0,
                .(avg_rate_per_km2 = sum(model_value) / sum(target_km2)), by = .(variable, Ns_reg, year)]
  imp <- merge(imp, avg, by = c("variable", "Ns_reg", "year"))
  imp[, ratio_to_country_avg := rate_per_km2 / avg_rate_per_km2]
  # input rates only: yields differ by crop by nature, and balances can be negative
  imp <- imp[!variable %in% c("prod", "nbal", "pbal") & avg_rate_per_km2 > 0 & ratio_to_country_avg > 3][, flag := "rate_above_3x_country_crop_average"]
  ocr_own <- rbindlist(lapply(setdiff(names(ledger_all), "prod"), function(v) {
    tbl <- if (v == "prod") prod_t_table else var_tables[[v]]
    fac <- if (v == "prod") 1000 else var_specs[[which(vapply(var_specs, `[[`, "", 1) == v)]][[5]]
    o <- merge(tbl[item == "ocr", .(Ns_reg, year = as.integer(year), model_value = value * fac)],
               crop_targets[lu == "CRP|ARA|OCR", .(Ns_reg, year, target_km2)], by = c("Ns_reg", "year"), all.x = TRUE)
    o[, `:=`(variable = v, item = "ocr", lu = "CRP|ARA|OCR", rate_per_km2 = fifelse(!is.na(target_km2) & target_km2 > 0, model_value / target_km2, NA_real_),
             flag = "ocr_rate_on_own_area")]
  }), fill = TRUE)
  iwa <- ledger[status %in% c("input_without_area", "negative_value_not_placed", "negative_remainder")][, flag := status]
  implaus <- rbindlist(list(imp, ocr_own, iwa), fill = TRUE)
  implaus[, `:=`(model = model_tag, scenario = scen_name)]
  keep <- intersect(c("model", "scenario", "flag", "variable", "Ns_reg", "year", "item", "lu", "model_value", "target_km2", "map_km2", "rate_per_km2",
                      "avg_rate_per_km2", "ratio_to_country_avg"), names(implaus))
  implaus <- implaus[, ..keep]
  fwrite(implaus, file.path(out_dir, paste0(prefix, "_inputs_implausible_model_rates_", scen_name, ".csv")))
  cli_alert_info("Implausibility report: {nrow(implaus)} rows ({sum(implaus$flag == 'rate_above_3x_country_crop_average')} rates above 3x the country crop average).")

  # Agricultural-land averages (farm-wide totals) as their own table
  if (length(agland_cols) > 0) {
    ag_csv <- file.path(out_dir, paste0(prefix, "_inputs_agland_pixel_", scen_name, ".csv"))
    ag_out <- agland_dt[, c("ns", "Ns_reg", "year", "crop_km2", "grs_area_km2", "agland_km2", agland_cols), with = FALSE]
    fwrite(ag_out, ag_csv)
    cli_alert_success("Saved agricultural-land averages: {basename(ag_csv)}")
  }

  # ---------------------------------------------------------------
  # 7. Format & Save Standard Production Intermediate for Orchestrator
  # ---------------------------------------------------------------
  cli_alert_info("Saving standard intermediate for core orchestrator with all individual crop classes...")
  
  prod_intermediate <- ds_crop_inputs[, .(
    ns,
    GLOB_country = Ns_reg,
    Ns_reg,
    GLOB_CTYP = lu,
    GLOB_CSYS = "ALL",
    scenario = scen_name,
    year,
    area_km2 = crp_area_km2,
    prod_t = Crop_Production_tons,
    yield_t_km2 = Crop_Yield_t_ha * 100,
    N_input_kg = if ("N_total_kg_ha" %in% names(ds_crop_inputs)) N_total_kg_ha * 100 else NA_real_,
    Total_N_input_kg = if ("Total_N_tons" %in% names(ds_crop_inputs)) Total_N_tons * 1000 else NA_real_,
    P_input_kg = if ("P_total_kg_ha" %in% names(ds_crop_inputs)) P_total_kg_ha * 100 else if ("P_mineral_kg_ha" %in% names(ds_crop_inputs)) P_mineral_kg_ha * 100 else NA_real_,
    Total_P_input_kg = if ("Total_P_tons" %in% names(ds_crop_inputs)) Total_P_tons * 1000 else if ("Total_P_mineral_tons" %in% names(ds_crop_inputs)) Total_P_mineral_tons * 1000 else NA_real_,
    Water_m3 = if ("Total_Water_m3" %in% names(ds_crop_inputs)) fifelse(crp_area_km2 > 0, Total_Water_m3 / crp_area_km2, 0) else NA_real_,
    Total_Water_m3 = if ("Total_Water_m3" %in% names(ds_crop_inputs)) Total_Water_m3 else NA_real_
  )]

  save_intermediate(prod_intermediate, paste0("production_downscaled_", scen_name))
  cli_alert_success("Saved intermediate: production_downscaled_{scen_name} ({nrow(prod_intermediate)} records across {uniqueN(prod_intermediate$GLOB_CTYP)} crops)")

  # ---------------------------------------------------------------
  # 8. Export Pixel-Level CSV (with all available indicators)
  # ---------------------------------------------------------------
  pixel_csv <- file.path(out_dir, paste0(prefix, "_inputs_pixel_", scen_name, ".csv"))
  cli_alert_info("Exporting pixel-level inputs table to CSV: {basename(pixel_csv)}")
  
  # Format column values
  pixel_export <- copy(ds_crop_inputs)
  pixel_export[, crp_area_km2 := round(crp_area_km2, 3)]
  pixel_export[, Crop_Production_tons := round(Crop_Production_tons, 2)]
  pixel_export[, Crop_Yield_t_ha := round(Crop_Yield_t_ha, 3)]
  if ("yield_t_km2" %in% names(pixel_export)) pixel_export[, yield_t_km2 := NULL]

  for (cn in names(pixel_export)) {
    if (grepl("tons|Total_Water", cn)) pixel_export[, (cn) := round(get(cn), 3)]
    if (grepl("kg_ha|mm", cn)) pixel_export[, (cn) := round(get(cn), 2)]
  }

  fwrite(pixel_export, pixel_csv)

  # ---------------------------------------------------------------
  # 9. Generate Multi-Band Summary GeoTIFF Rasters
  # ---------------------------------------------------------------
  cli_h2("Generating GeoTIFF Rasters for Inputs & Production Indicators")

  template_rst <- NULL
  if (exists("template_custom") && !is.null(template_custom)) {
    template_rst <- template_custom
  } else {
    if (!exists("resolve_grid_mapping_file", mode = "function")) source("scripts/core/grid_mapping.R")
    mg_pq <- resolve_grid_mapping_file()   # newest mapping vintage by name unless config.R names one
    if (length(mg_pq) > 0) {
      mg <- as.data.table(arrow::read_parquet(mg_pq, col_select = c("EEA_10kmID", "x_10kmID", "y_10kmID"), memory_map = FALSE))
      mg_u <- unique(mg, by = "EEA_10kmID")
      template_rst <- terra::rast(data.frame(x = mg_u$x_10kmID, y = mg_u$y_10kmID, z = mg_u$EEA_10kmID), type = "xyz")
      names(template_rst) <- "EEA_10kmID"
      terra::crs(template_rst) <- "EPSG:3035"
    }
  }

  if (is.null(template_rst)) {
    cli_alert_warning("No spatial template available. Skipping raster export.")
    return(invisible(ds_crop_inputs))
  }

  cell_vals <- terra::values(template_rst[[1]], mat = FALSE)
  years_avail <- sort(unique(ds_crop_inputs$year))

  # Build dictionary of all possible indicator raster bands with descriptions
  all_possible_indicators <- list(
    # Production
    Crop_Production_tons   = "Crop Production (metric tons)",
    Crop_Yield_t_ha        = "Average Crop Yield (metric tons / ha)",
    # Nitrogen
    N_total_kg_ha          = "Total Fertilizer Nitrogen Rate (kg N / ha)",
    Total_N_tons           = "Total Fertilizer Nitrogen Application (metric tons N)",
    N_mineral_kg_ha        = "Inorganic Fertilizer Nitrogen Rate (kg N / ha)",
    Total_N_mineral_tons   = "Inorganic Fertilizer Nitrogen Application (metric tons N)",
    N_organic_kg_ha        = "Organic Fertilizer Nitrogen Rate (kg N / ha)",
    Total_N_organic_tons   = "Organic Fertilizer Nitrogen Application (metric tons N)",
    N_balance_kg_ha        = "Gross Nitrogen Balance Rate (kg N / ha)",
    Total_N_balance_tons   = "Gross Nitrogen Balance (metric tons N)",
    # Phosphorus
    P_total_kg_ha          = "Total Fertilizer Phosphorus Rate (kg P / ha)",
    Total_P_tons           = "Total Fertilizer Phosphorus Application (metric tons P)",
    P_mineral_kg_ha        = "Inorganic Fertilizer Phosphorus Rate (kg P / ha)",
    Total_P_mineral_tons   = "Inorganic Fertilizer Phosphorus Application (metric tons P)",
    P_organic_kg_ha        = "Organic Fertilizer Phosphorus Rate (kg P / ha)",
    Total_P_organic_tons   = "Organic Fertilizer Phosphorus Application (metric tons P)",
    P_balance_kg_ha        = "Gross Phosphorus Balance Rate (kg P / ha)",
    Total_P_balance_tons   = "Gross Phosphorus Balance (metric tons P)",
    # Pesticides
    Pest_kg_ha             = "Chemical Pesticides Rate (kg / ha)",
    Total_Pest_tons        = "Chemical Pesticides Application (metric tons)",
    Pesth_kg_ha            = "More Hazardous Pesticides Rate (kg / ha)",
    Total_Pesth_tons       = "More Hazardous Pesticides Application (metric tons)",
    # Water
    Water_mm               = "Irrigation Water Depth (mm)",
    Total_Water_m3         = "Irrigation Water Consumption (m3)"
  )

  # Filter to active indicators present in ds_crop_inputs
  active_raster_indicators <- all_possible_indicators[names(all_possible_indicators) %in% names(ds_crop_inputs)]

  # Aggregate to pixel level (total across all crops per pixel). Classes without a model rate (NA, "not
  # modelled") are left out of both the mass and the area of a rate; a pixel whose classes are all NA stays NA.
  rate_to_mass <- c(
    Crop_Yield_t_ha = "Crop_Production_tons", Water_mm = "Total_Water_m3",
    N_total_kg_ha = "Total_N_tons", N_mineral_kg_ha = "Total_N_mineral_tons", N_organic_kg_ha = "Total_N_organic_tons",
    N_balance_kg_ha = "Total_N_balance_tons", P_total_kg_ha = "Total_P_tons", P_mineral_kg_ha = "Total_P_mineral_tons",
    P_organic_kg_ha = "Total_P_organic_tons", P_balance_kg_ha = "Total_P_balance_tons", Pest_kg_ha = "Total_Pest_tons",
    Pesth_kg_ha = "Total_Pesth_tons"
  )
  # mass per km2 -> rate unit: t/km2 -> t/ha (yield), m3/km2 -> mm (water), t/km2 -> kg/ha (all others)
  rate_conv_of <- function(nm) if (nm == "Crop_Yield_t_ha") 1 / 100 else if (nm == "Water_mm") 1 / 1000 else 10
  sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  tot_pixel <- ds_crop_inputs[, {
    row_res <- list(crp_area_km2 = sum(crp_area_km2, na.rm = TRUE))
    for (nm in names(active_raster_indicators)) {
      if (nm %in% names(rate_to_mass)) {
        m <- get(rate_to_mass[[nm]]); ok <- !is.na(m)
        a <- sum(crp_area_km2[ok])
        row_res[[nm]] <- if (any(ok) && a > 0) sum(m[ok]) / a * rate_conv_of(nm) else NA_real_
      } else if (grepl("tons|Total_Water", nm)) {
        row_res[[nm]] <- sum_or_na(get(nm))
      } else {
        stop(sprintf("Cannot compute area-weighted rate for '%s': no paired mass column.", nm), call. = FALSE)
      }
    }
    row_res
  }, by = .(ns, year)]

  # Agricultural-land averages of farm-wide totals (cropland + grassland), as extra bands
  if (length(agland_cols) > 0) {
    crop_bands <- setdiff(names(tot_pixel), c("ns", "year"))
    tot_pixel <- merge(tot_pixel, agland_dt[, c("ns", "year", agland_cols), with = FALSE], by = c("ns", "year"), all = TRUE)
    # grassland-only pixels: no crop record, so the crop bands hold 0 there (as for any pixel without crops)
    no_crop <- is.na(tot_pixel$crp_area_km2)
    for (cb in crop_bands) set(tot_pixel, which(no_crop), cb, 0)
    for (cn in agland_cols) {
      base_nm <- sub("_agland$", "", cn)
      active_raster_indicators[[cn]] <- paste0(all_possible_indicators[[base_nm]], " - agricultural-land average of the model's farm-wide total (cropland + grassland)")
    }
  }

  band_meta <- data.table(
    band_index = seq_along(active_raster_indicators),
    band_name = names(active_raster_indicators),
    description = unlist(active_raster_indicators)
  )
  meta_csv <- file.path(out_dir, paste0(prefix, "_inputs_band_metadata.csv"))
  fwrite(band_meta, meta_csv)
  cli_alert_success("Saved indicator band metadata CSV: {basename(meta_csv)} ({nrow(band_meta)} bands)")

  for (yr in years_avail) {
    cli_alert_info("Generating consolidated multi-band input raster for year: {yr}...")
    sub_yr <- tot_pixel[year == yr]
    match_idx <- match(cell_vals, sub_yr$ns)

    band_layers <- list()
    for (ind_name in names(active_raster_indicators)) {
      ind_vals <- sub_yr[[ind_name]][match_idx]
      # Cells without any crop record hold 0; cells whose classes have no model rate stay NA ("not modelled")
      ind_vals[is.na(match_idx) & !is.na(cell_vals)] <- 0
      ind_vals[is.infinite(ind_vals)] <- NA_real_

      r_band <- terra::rast(template_rst[[1]])
      terra::values(r_band) <- ind_vals
      names(r_band) <- ind_name
      band_layers[[ind_name]] <- r_band
    }

    multi_stack <- terra::rast(band_layers)
    terra::crs(multi_stack) <- "EPSG:3035"
    multi_tif <- file.path(out_dir, paste0(prefix, "_inputs_", scen_name, "_", yr, ".tif"))
    if (file.exists(multi_tif)) {
      suppressWarnings(file.remove(multi_tif))
      aux <- paste0(multi_tif, ".aux.xml")
      if (file.exists(aux)) suppressWarnings(file.remove(aux))
    }
    terra::writeRaster(multi_stack, multi_tif, overwrite = TRUE, gdal = c("COMPRESS=LZW"))
    cli_alert_success("Exported multi-band input GeoTIFF: {basename(multi_tif)} ({terra::nlyr(multi_stack)} layers: {paste(names(multi_stack), collapse=', ')})")
  }

  cli_alert_success("All AgMIP input and production downscaling completed successfully.")
  return(invisible(ds_crop_inputs))
}

# Execute function
run_agmip_inputs_downscaling()
