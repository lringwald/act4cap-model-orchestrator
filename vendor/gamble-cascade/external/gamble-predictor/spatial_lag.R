# =============================================================================
# spatial_lag.R -- the land-use SPATIAL LAG: queen-8 neighbourhood composition, centre excluded
# =============================================================================
# One routine for design building (drivers/run_lu_pixel_model.R), prediction and projection
# (codes/gamble_predictor.R). It was experiments/focal/compute_focal_coord.R, which the 2026-09
# workspace cleanup (9d8f44f) removed from git while the design builder kept sourcing it from an
# ignored local copy; moved here unchanged (2026-11-29) so a fresh clone builds the same columns.
#
# Coordinate based and resolution agnostic, computed per slice (e.g. year), with a DEFINED rule for
# duplicate coordinates: sub-units of one grid cell (PIXEL_INTERSECT fragments) are averaged to one
# representative cell composition first, then the 8 neighbouring cells are averaged, then the result
# is broadcast back to every sub-unit of the cell.
#   agg = "mean"  : unweighted mean of the sub-units' SHARES (what the design builder uses,
#                   drivers/run_lu_pixel_model.R: shares per fragment, then agg = "mean")
#   agg = "wmean" : weighted by `wcol` (e.g. sub-unit area -> the cell's true composition); wcol is
#                   required, weights finite and >= 0, every cell's weight sum > 0
#   complete_only = TRUE : a cell without all 8 neighbours present gets 0 (what the fits saw)
# The derived complement (`<prefix>NODATA` = 1 - sum of the class shares) is added by the callers.
#
# Column prefix: the fitted designs carry `focal_<class>`; the display name is "Spatial lag"
# (commit 45be644). `prefix` lets a caller write any other name.
# =============================================================================
suppressMessages(library(data.table))

spatial_lag_composition <- function(dt, classes, coord = c("X", "Y"), slice = "out_year",
                                    res = NULL, complete_only = TRUE, agg = c("mean", "wmean"),
                                    wcol = NULL, prefix = "focal_") {
  agg <- match.arg(agg); X <- coord[1]; Y <- coord[2]; out <- list()
  dt <- as.data.table(dt)
  # wmean needs its weight column: no silent fall-back to the unweighted mean (data-pipelines P2)
  if (agg == "wmean") {
    if (is.null(wcol) || !wcol %in% names(dt)) stop("agg = 'wmean' needs wcol, a weight column of dt")
    w <- dt[[wcol]]
    if (any(!is.finite(w) | w < 0)) stop(sprintf("weight column '%s' must be finite and >= 0", wcol))
  }
  if (!slice %in% names(dt)) { dt <- copy(dt); dt[, (slice) := 1L] }
  for (sl in unique(dt[[slice]])) {
    d <- dt[get(slice) == sl]
    r <- if (is.null(res)) min(diff(sort(unique(d[[X]])))) else res      # infer grid spacing
    # 1. representative per-cell composition (aggregate duplicate sub-units)
    if (agg == "wmean") {
      wsum <- d[, .(w = sum(get(wcol))), by = c(X, Y)]
      if (any(wsum$w <= 0)) stop(sprintf("%d cell(s) have a zero weight sum in '%s' (slice %s)", sum(wsum$w <= 0), wcol, sl))
      cell <- d[, lapply(.SD, function(v) sum(v * get(wcol)) / sum(get(wcol))), by = c(X, Y), .SDcols = classes]
    } else cell <- d[, lapply(.SD, mean), by = c(X, Y), .SDcols = classes]
    setnames(cell, c(X, Y), c("cx", "cy"))
    # 2. queen-8 neighbour lookups
    off <- CJ(dx = c(-r, 0, r), dy = c(-r, 0, r))[!(dx == 0 & dy == 0)]
    nb <- cell[, .(nx = cx + off$dx, ny = cy + off$dy, ox = cx, oy = cy), by = .(cx, cy)]
    setkey(cell, cx, cy); j <- cell[nb, on = .(cx = nx, cy = ny)]          # neighbour shares at (nx,ny); ox,oy = centre cell
    agg_j <- j[, c(list(npresent = sum(!is.na(get(classes[1])))),
                   lapply(.SD, function(v) sum(v, na.rm = TRUE))), by = .(ox, oy), .SDcols = classes]
    for (cc in classes) set(agg_j, j = paste0(prefix, cc),
        value = if (complete_only) fifelse(agg_j$npresent == 8L, agg_j[[cc]] / 8, 0) else agg_j[[cc]] / pmax(agg_j$npresent, 1))
    setnames(agg_j, c("ox", "oy"), c(X, Y))
    out[[as.character(sl)]] <- agg_j[, c(coord, paste0(prefix, classes)), with = FALSE][, (slice) := sl]
  }
  rbindlist(out, fill = TRUE)
}

# The historical name, kept so the design builder and saved scripts keep working.
compute_focal_coord <- function(dt, classes, coord = c("X", "Y"), slice = "out_year",
                                res = NULL, complete_only = TRUE, agg = c("mean", "wmean"), wcol = NULL)
  spatial_lag_composition(dt, classes, coord = coord, slice = slice, res = res,
                          complete_only = complete_only, agg = agg, wcol = wcol, prefix = "focal_")
