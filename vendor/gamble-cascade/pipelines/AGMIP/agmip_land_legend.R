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
add_static_start_map_classes <- function(dt_land, baseline, classes = c("bui", "old")) {
  keys <- c("model", "region", "Ns_reg", "scenario", "year")
  grid <- unique(dt_land[, ..keys])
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
