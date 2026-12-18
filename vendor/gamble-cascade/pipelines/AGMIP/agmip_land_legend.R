# ===============================================================
# agmip_land_legend.R: AgMIP land-class legend rules
# ===============================================================
# Project decisions (2026-12-02):
#   * Agricultural land (all crops + grazing) and forest come from the model.
#   * BUI and OLD come from the model when it reports them; otherwise they are
#     held at their start-map area in every scenario and year.
#   * ONV comes from the model when it reports it; otherwise it is the residual,
#     routed by the ONV transition sink (compute_agmip_transitions.R) and by the
#     start-map harmonization.
#   * NLD is an aggregate (verified on CAPRI_act4cap27_results_20261111.csv:
#     NLD == BUI + OLD to 1e-12) and is never a target.
# ===============================================================
library(data.table)

#' Check NLD == BUI + OLD wherever a model reports all three, then drop NLD.
#' @param dt_land land rows (model, region, Ns_reg, scenario, year, item, area_km2)
#' @param tol_rel relative tolerance for the identity check
#' @return list(dt_land = rows without nld, dropped = per-model NLD area dropped)
drop_nld_aggregate <- function(dt_land, tol_rel = 1e-6) {
  keys <- c("model", "region", "Ns_reg", "scenario", "year")
  parts <- dt_land[item %in% c("nld", "bui", "old"),
                   .(area_km2 = sum(area_km2, na.rm = TRUE)), by = c(keys, "item")]
  if (nrow(parts) > 0) {
    w <- dcast(parts, as.formula(paste(paste(keys, collapse = " + "), "~ item")),
               value.var = "area_km2")
    if (all(c("nld", "bui", "old") %in% names(w))) {
      chk <- w[!is.na(nld) & !is.na(bui) & !is.na(old)]
      chk[, gap := abs(nld - bui - old) / pmax(abs(nld), 1e-9)]
      bad <- chk[gap > tol_rel]
      if (nrow(bad) > 0) {
        stop(sprintf(
          "[AgMIP legend] NLD != BUI + OLD for %d row(s), e.g. %s %s %s %s (NLD=%.3f, BUI+OLD=%.3f km2). Keeping both would double count BUI/OLD.",
          nrow(bad), bad$model[1], bad$Ns_reg[1], bad$scenario[1], bad$year[1],
          bad$nld[1], bad$bui[1] + bad$old[1]
        ), call. = FALSE)
      }
    }
  }
  dropped <- dt_land[item == "nld", .(nld_dropped_km2 = sum(area_km2, na.rm = TRUE),
                                      n_regions = uniqueN(Ns_reg)), by = .(model)]
  list(dt_land = dt_land[item != "nld"], dropped = dropped)
}

#' Add BUI / OLD targets held at start-map area for models that do not report them.
#' @param dt_land land rows after aggregates and NLD are removed
#' @param baseline data.table with Ns_reg, bui_base_km2, old_base_km2 (start-map areas)
#' @param classes item codes to treat as static when unreported
#' @return list(dt_land = rows incl. static rows, sources = per model x class source table)
add_static_start_map_classes <- function(dt_land, baseline, classes = c("bui", "old"), grid = NULL) {
  keys <- c("model", "region", "Ns_reg", "scenario", "year")
  # grid: every model x region x scenario x year to fill; by default those with land rows. Pass the full set
  # when a region has no land rows of its own (e.g. CAPRI crops come from area rows only).
  grid <- unique(if (is.null(grid)) dt_land[, ..keys] else grid[, ..keys])
  out <- list(dt_land)
  sources <- list()
  for (m in unique(grid$model)) {
    g_m <- grid[model == m]
    for (cls in classes) {
      reported <- dt_land[model == m & item == cls]
      if (nrow(reported) > 0) {
        # Reported by the model: every region x scenario x year must have it
        have <- unique(reported[, ..keys])
        miss <- g_m[!have, on = keys]
        if (nrow(miss) > 0) {
          stop(sprintf(
            "[AgMIP legend] %s reports '%s' but not for %d region/scenario/year combination(s), e.g. %s %s %s.",
            toupper(m), cls, nrow(miss), miss$Ns_reg[1], miss$scenario[1], miss$year[1]
          ), call. = FALSE)
        }
        sources[[length(sources) + 1]] <- data.table(model = m, item = cls, source = "model",
                                                     area_km2_first_year = reported[year == min(year), sum(area_km2)])
        next
      }
      base_col <- paste0(cls, "_base_km2")
      if (is.null(baseline) || !base_col %in% names(baseline)) {
        stop(sprintf("[AgMIP legend] %s does not report '%s' and the start-map baseline has no column '%s'.",
                     toupper(m), cls, base_col), call. = FALSE)
      }
      st <- merge(g_m, baseline[, c("Ns_reg", base_col), with = FALSE], by = "Ns_reg", all.x = TRUE)
      miss_regs <- unique(st[is.na(get(base_col))]$Ns_reg)
      if (length(miss_regs) > 0) {
        stop(sprintf("[AgMIP legend] Start-map baseline lacks '%s' for region(s): %s.",
                     base_col, paste(miss_regs, collapse = ", ")), call. = FALSE)
      }
      st <- st[get(base_col) > 0]
      st[, `:=`(model_lower = tolower(model), item = cls, variable = "land", unit = "1000 ha",
                area_km2 = get(base_col), lum_class = if (cls == "bui") "Urban" else "Natural_other",
                is_aggregate = FALSE, country = Ns_reg)]
      st[, value := area_km2 / 10]
      st[, (base_col) := NULL]
      out[[length(out) + 1]] <- st
      sources[[length(sources) + 1]] <- data.table(model = m, item = cls, source = "start_map_static",
                                                   area_km2_first_year = st[year == min(year), sum(area_km2)])
    }
  }
  list(dt_land = rbindlist(out, use.names = TRUE, fill = TRUE), sources = rbindlist(sources))
}

# ===============================================================
# Start-map harmonization concept (user decision 2026-12-11)
# ===============================================================
# data/aux_files/agmip_class_sources.csv declares, per model and Level-2 class, where the target comes from:
#   model                  the model's own area
#   model_minus_start_map  model area minus the start-map part held (FOR|MAN = land:for - start-map FOR|PRIM)
#   start_map              start-map area, held in every year, never harmonized
#   pool                   OLD|FOR (MAGNET): start-map managed forest beyond the model's forest
#   remainder              ONV = start-map country total - all other classes
# ===============================================================
AGMIP_CLASS_SOURCES <- c("model", "model_minus_start_map", "start_map", "pool", "remainder")

#' Read and check the per-model class source table.
read_class_sources <- function(path = "data/aux_files/agmip_class_sources.csv") {
  if (!file.exists(path)) stop(sprintf("[AgMIP legend] class source table '%s' not found.", path), call. = FALSE)
  cs <- fread(path)
  need <- c("model", "lu_class", "source", "expression")
  if (!all(need %in% names(cs))) stop(sprintf("[AgMIP legend] '%s' needs columns %s.", path, paste(need, collapse = ", ")), call. = FALSE)
  cs[, model := tolower(model)]
  bad <- cs[!source %in% AGMIP_CLASS_SOURCES]
  if (nrow(bad)) stop(sprintf("[AgMIP legend] unknown source(s) in '%s': %s", path, paste(unique(bad$source), collapse = ", ")), call. = FALSE)
  dup <- cs[, .N, by = .(model, lu_class)][N > 1]
  if (nrow(dup)) stop(sprintf("[AgMIP legend] duplicate class rows in '%s': %s", path, paste(dup$model, dup$lu_class, collapse = "; ")), call. = FALSE)
  cs
}

#' Source of one class for one model; stops when the class is not declared.
class_source <- function(cs, model, lu_class) {
  s <- cs$source[cs$model == tolower(model) & cs$lu_class == lu_class]
  if (!length(s)) stop(sprintf("[AgMIP legend] %s: class '%s' has no source in agmip_class_sources.csv.", toupper(model), lu_class), call. = FALSE)
  s
}

#' Level-2 key of a target class: CRP|ARA|WHT -> CRP|ARA, FOR|MAN -> FOR|MAN, BUI -> BUI.
class_key2 <- function(lu_class) {
  parts <- strsplit(lu_class, "|", fixed = TRUE)
  vapply(parts, function(p) paste(head(p, 2), collapse = "|"), character(1))
}

#' Stop when a target class of a model is not declared in the class source table.
check_target_classes_declared <- function(targets, cs) {
  k <- unique(targets[, .(model = tolower(model), key2 = class_key2(lu_class))])
  miss <- k[!cs, on = .(model, key2 = lu_class)]
  if (nrow(miss)) stop(sprintf("[AgMIP legend] target class(es) without a declared source: %s",
                               paste(toupper(miss$model), miss$key2, collapse = "; ")), call. = FALSE)
  invisible(TRUE)
}

#' Complete the targets of each model against the start map.
#'
#' Adds MAGNET's OLD|FOR pool and ONV (start-map total minus all other classes). Where the model's classes need
#' more land than the start map has, nothing is changed: ONV is 0, the shortfall is reported, and the start-map
#' harmonization absorbs it (user decision 2026-12-12).
#' @param targets model, region, Ns_reg, lu_class, scenario, year, area_km2 (no ONV, no OLD|FOR)
#' @param sm start_map_static_classes (Ns_reg, total_base_km2, ara_base_km2, prm_base_km2, grs_base_km2, man_base_km2)
#' @param cs class source table (read_class_sources)
#' @return list(targets, shortfall = per class/region/year area above the start map where land runs short, outside)
fit_targets_to_start_map <- function(targets, sm, cs, tol = 1e-6) {
  keys <- c("model", "Ns_reg", "scenario", "year")
  tg <- copy(targets)
  tg[, `:=`(model_lc = tolower(model), key2 = class_key2(lu_class))]
  check_target_classes_declared(tg, cs)
  if (any(tg$lu_class %in% c("ONV", "OLD|FOR"))) stop("[AgMIP legend] ONV and OLD|FOR are built here; remove them from the input targets.", call. = FALSE)
  if (any(tg$area_km2 < -tol)) stop("[AgMIP legend] negative targets reach fit_targets_to_start_map(); they must be set to 0 first.", call. = FALSE)
  tg <- merge(tg, cs[, .(model_lc = model, key2 = lu_class, source)], by = c("model_lc", "key2"), all.x = TRUE)
  tg[, grp := fifelse(startsWith(key2, "CRP"), "CRP", fifelse(key2 %in% c("GRS", "FOR|MAN"), key2, "held"))]
  tg[, driven := source %in% c("model", "model_minus_start_map") & grp != "held"]

  outside <- setdiff(unique(tg$Ns_reg), sm$Ns_reg)
  if (length(outside)) message(sprintf(">>> [AgMIP] Regions outside the start map (targets left as they are, not harmonized): %s",
                                       paste(sort(outside), collapse = ", ")))
  out_rows <- tg[Ns_reg %in% outside]
  tg <- tg[!Ns_reg %in% outside]
  smx <- sm[, .(Ns_reg, total_base_km2, crp_base_km2 = ara_base_km2 + prm_base_km2, grs_base_km2, man_base_km2)]

  # OLD|FOR pool (declared per model): start-map FOR|MAN beyond the model's forest in the base year,
  # drawn down by forest gain beyond the cropland + grassland loss since the base year
  pool_models <- cs[lu_class == "OLD|FOR" & source == "pool", model]
  pool_rows <- NULL
  if (any(tg$model_lc %in% pool_models)) {
    w <- tg[model_lc %in% pool_models, .(FOR = sum(area_km2[key2 == "FOR|MAN"]), AGR = sum(area_km2[grp %in% c("CRP", "GRS")])),
            by = c(keys, "region", "model_lc")]
    w[, t0 := min(year), by = .(model, Ns_reg, scenario)]
    w <- merge(w, w[year == t0, .(model, Ns_reg, scenario, FOR0 = FOR, AGR0 = AGR)], by = c("model", "Ns_reg", "scenario"))
    w <- merge(w, smx[, .(Ns_reg, man_base_km2)], by = "Ns_reg")
    w[, pool0 := pmax(man_base_km2 - FOR0, 0)]
    w[, extra := (FOR - FOR0) - (AGR0 - AGR)]
    w[, area_km2 := pool0 - pmin(pmax(extra, 0), pool0)]
    pool_rows <- w[area_km2 > 0, .(model, region, Ns_reg, lu_class = "OLD|FOR", scenario, year, area_km2,
                                    model_lc, key2 = "OLD|FOR", source = "pool", grp = "held", driven = FALSE)]
    tg <- rbindlist(list(tg, pool_rows), use.names = TRUE, fill = TRUE)
  }

  # Land balance against the start-map total
  bal <- tg[, .(S = sum(area_km2)), by = c(keys, "region")]
  bal <- merge(bal, smx, by = "Ns_reg")
  bal[, rem := total_base_km2 - S]
  short <- bal[rem < -tol * pmax(total_base_km2, 1)]
  # Not enough land (user decision 2026-12-12): the targets are left as the model gives them, ONV is 0, and the
  # start-map harmonization absorbs the shortfall (it keeps the start-map total, so the model classes are matched
  # pro rata to the land there is). BUI, OLD and FOR|PRIM have targets equal to their start-map area and are not
  # touched. Reported per region/year with each model class's area above the start map.
  shortfall <- data.table()
  if (nrow(short)) {
    g <- tg[driven == TRUE, .(model_area_km2 = sum(area_km2)), by = c(keys, "grp")]
    held_crp <- tg[grp == "CRP" & driven == FALSE, .(held_crp = sum(area_km2)), by = keys]
    g <- merge(g, short[, c(keys, "rem", "crp_base_km2", "grs_base_km2", "man_base_km2"), with = FALSE], by = keys)
    g <- merge(g, held_crp, by = keys, all.x = TRUE)[is.na(held_crp), held_crp := 0]
    g[, start_map_km2 := fifelse(grp == "CRP", pmax(crp_base_km2 - held_crp, 0), fifelse(grp == "GRS", grs_base_km2, man_base_km2))]
    shortfall <- g[, .(model, Ns_reg, scenario, year, class = grp, model_area_km2, start_map_km2,
                       above_start_map_km2 = pmax(model_area_km2 - start_map_km2, 0), shortfall_km2 = -rem)]
    by_reg <- unique(shortfall[, .(model, Ns_reg, scenario, year, shortfall_km2)])
    message(sprintf(">>> [AgMIP] Model classes need more land than the start map has in %d region/scenario/year case(s) (%s; largest %.1f km2): targets kept, ONV = 0, the start-map harmonization absorbs the shortfall (reported).",
                    nrow(short), paste(unique(paste(short$model, short$Ns_reg)), collapse = ", "), max(by_reg$shortfall_km2)))
  }

  # ONV = remainder
  bal2 <- tg[, .(S = sum(area_km2)), by = c(keys, "region")]
  bal2 <- merge(bal2, smx[, .(Ns_reg, total_base_km2)], by = "Ns_reg")
  bal2[, ONV := pmax(total_base_km2 - S, 0)]
  onv <- bal2[, .(model, region, Ns_reg, lu_class = "ONV", scenario, year, area_km2 = ONV)]
  res <- rbindlist(list(tg[, .(model, region, Ns_reg, lu_class, scenario, year, area_km2)], onv,
                        out_rows[, .(model, region, Ns_reg, lu_class, scenario, year, area_km2)]), use.names = TRUE)
  # Totals: equal to the start map, or above it by exactly the reported shortfall
  chk <- merge(res[Ns_reg %in% sm$Ns_reg, .(S = sum(area_km2)), by = keys], smx[, .(Ns_reg, total_base_km2)], by = "Ns_reg")
  if (nrow(shortfall)) chk <- merge(chk, unique(shortfall[, .(model, Ns_reg, scenario, year, shortfall_km2)]), by = keys, all.x = TRUE)
  if (!"shortfall_km2" %in% names(chk)) chk[, shortfall_km2 := NA_real_]
  chk[is.na(shortfall_km2), shortfall_km2 := 0]
  gap <- max(abs(chk$S - chk$total_base_km2 - chk$shortfall_km2) / pmax(chk$total_base_km2, 1))
  if (gap > 1e-9) stop(sprintf("[AgMIP legend] targets do not add up to the start-map totals plus the reported shortfall (max relative gap %.2e).", gap), call. = FALSE)
  list(targets = res, shortfall = shortfall, outside = outside)
}

#' Net ONV taken (+) or given back (-) since each model's base year, with the model's own natural land as cross-check.
#' @param targets fitted targets (with ONV)
#' @param model_natural optional: model, Ns_reg, scenario, year, natural_km2 (GLOBIOM onv+nld, CAPRI onv+bui+old)
build_onv_ledger <- function(targets, sm, model_natural = NULL) {
  l <- targets[lu_class == "ONV", .(ONV = sum(area_km2)), by = .(model, Ns_reg, scenario, year)]
  l[, t0 := min(year), by = .(model, Ns_reg, scenario)]
  l <- merge(l, l[year == t0, .(model, Ns_reg, scenario, ONV0 = ONV)], by = c("model", "Ns_reg", "scenario"))
  l[, onv_net_take_km2 := ONV0 - ONV]
  l <- merge(l, sm[, .(Ns_reg, onv_start_map_km2 = onv_base_km2)], by = "Ns_reg", all.x = TRUE)
  if (!is.null(model_natural) && nrow(model_natural)) {
    mn <- model_natural[, .(natural_km2 = sum(natural_km2)), by = .(model, Ns_reg, scenario, year)]
    l <- merge(l, mn, by = c("model", "Ns_reg", "scenario", "year"), all.x = TRUE)
    l[, natural0 := natural_km2[year == t0][1], by = .(model, Ns_reg, scenario)]
    l[, model_natural_change_km2 := natural_km2 - natural0]
    l[, natural0 := NULL]
  }
  l[, t0 := NULL]
  l[order(model, Ns_reg, scenario, year)]
}
