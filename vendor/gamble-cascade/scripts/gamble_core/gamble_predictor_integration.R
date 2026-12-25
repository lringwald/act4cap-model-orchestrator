# =============================================================================
# gamble_predictor_integration.R -- the GAMBLE prediction object as the MNL prior of the downscaling
# =============================================================================
# Path (a) of the integration: a `transition_utility_adapter` that cascade-core's solver calls once per
# (region, period, from-class) with the region's CURRENT state. The adapter
#   1. maps the state (GLOBIOM classes) onto the predictor's lag classes (class map, state side),
#   2. rebuilds the stlag from that state with the predictor's own lag_columns() (queen-8, NODATA
#      closes the block; region-isolated: only the region's units are in the neighbourhood),
#   3. predicts utilities with predict(pred, ..., output = "utility", mundlak_means = <domain means>,
#      unseen = "error"), parameters resolved PER ROW from the group key the unit table carries,
#   4. aggregates predictor classes to GLOBIOM classes (log-sum-exp over the class map members,
#      the exact MNL aggregation) and rotates to the from-class gauge (staying = 0).
# Uncertainty: mode "mean" passes the posterior mean of the utility the solver consumes (mean over the
# kept draws of the aggregated utility); mode "draw" passes one coherent posterior draw (one ensemble
# member per run). The mode and draw are recorded in the run manifest.
#
# Nothing here estimates anything. Fitted quantities come from the predictor object; class and group
# crosswalks come from versioned files (build_predictor_crosswalks.R); covariates come from the fit's
# design dump (same definitions and units as the fit).
# =============================================================================
suppressMessages(library(data.table))
if (!exists("%||%")) `%||%` <- function(a, b) if (!is.null(a)) a else b
if (!exists("resolve_class_donor", mode = "function")) source(file.path("scripts", "gamble_core", "class_donor.R"))

# ---- hashing -------------------------------------------------------------------------------------------
gp_sha256_file <- function(path) {
  if (!file.exists(path)) stop("file not found: ", path)
  digest::digest(file = path, algo = "sha256")
}
# text files: hash with line endings normalized to LF (a CRLF checkout must not change the hash)
gp_sha256_text_lf <- function(path) {
  raw <- readBin(path, "raw", file.info(path)$size)
  raw <- raw[!(raw == as.raw(0x0d) & c(raw[-1], as.raw(0)) == as.raw(0x0a))]
  digest::digest(raw, algo = "sha256", serialize = FALSE)
}

# The LUM legend (thematic mapping) the crosswalks were built from: config gamble_predictor$thematic_mapping when
# set, else the project's legend table (scripts/core/legend_table.R: newest vintage by name, env LUM_LEGEND_FILE
# overrides). Its SHA-256 is checked against the crosswalks' provenance, so a changed legend stops the run.
gp_thematic_mapping_path <- function(pcfg) {
  if (nzchar(pcfg$thematic_mapping %||% "")) return(pcfg$thematic_mapping)
  if (!exists("legend_table_path", mode = "function")) source(file.path("scripts", "core", "legend_table.R"))
  legend_table_path()
}

# ---- predictor code: hash-locked vendored copy -----------------------------------------------------------
load_gamble_predictor_code <- function(code_dir) {
  man_f <- file.path(code_dir, "MANIFEST.csv")
  if (!file.exists(man_f)) stop("gamble_predictor code: no MANIFEST.csv in ", code_dir)
  man <- fread(man_f)
  man[, sha256_found := vapply(file.path(code_dir, file), gp_sha256_text_lf, character(1))]
  bad <- man[sha256_found != sha256_lf]
  if (nrow(bad)) stop("gamble_predictor code in ", code_dir, " does not match its MANIFEST (edited or wrong copy): ",
                      paste(bad$file, collapse = ", "))
  if (length(unique(man$commit)) != 1) stop("gamble_predictor code: MANIFEST mixes commits")
  source(file.path(code_dir, "spatial_lag.R"))
  source(file.path(code_dir, "gamble_predictor.R"))
  Sys.setenv(GAMBLE_PREDICTOR_CPP = normalizePath(file.path(code_dir, "gamble_predictor.cpp"), winslash = "/"))
  list(dir = normalizePath(code_dir, winslash = "/"), commit = man$commit[1],
       files = setNames(as.list(man$sha256_lf), man$file))
}

# ---- object + C.1 gate -------------------------------------------------------------------------------------
#' Read the predictor, check its SHA-256 (if one is configured) and its C.1 status.
#' C.1 status: "hard" if any parameter is beyond a hard limit (the fit's beta_rotated flags rows derived
#' from such parameters, c1_hard); otherwise "uncertified" when fewer than 4 chains are used (C.1 needs
#' C >= 4), else "ok". A "hard" status stops unless allow_c1_hard = TRUE, which is logged.
#' @param override_env the environment variable that sets allow_c1_hard in the pipeline's config (named in the
#'   refusal message); c1_evidence_sha256: expected SHA-256 of the C.1 evidence file (checked when given)
load_gamble_predictor <- function(path, expected_sha256 = NULL, c1_evidence = NULL, allow_c1_hard = FALSE,
                                  override_env = "LAMASUS_ALLOW_C1_HARD", c1_evidence_sha256 = NULL) {
  if (!nzchar(path) || !file.exists(path)) stop("gamble_predictor not found: '", path, "' (config: predictor_path)")
  sha <- gp_sha256_file(path)
  if (!is.null(expected_sha256) && nzchar(expected_sha256) && !identical(tolower(expected_sha256), sha))
    stop(sprintf("gamble_predictor %s has SHA-256 %s, config expects %s (a different object)", path, sha, expected_sha256))
  pred <- readRDS(path)
  if (!inherits(pred, "gamble_predictor")) stop(path, " is not a gamble_predictor object")
  chains <- pred$provenance$chains_used
  if (is.null(c1_evidence) || !nzchar(c1_evidence) || !file.exists(c1_evidence))
    stop("predictor_c1_evidence (the fit's beta_rotated.rds for the chains the predictor uses) is required: '",
         c1_evidence %||% "", "'")
  ev_sha <- gp_sha256_file(c1_evidence)
  if (!is.null(c1_evidence_sha256) && nzchar(c1_evidence_sha256) && !identical(tolower(c1_evidence_sha256), ev_sha))
    stop(sprintf("C.1 evidence %s has SHA-256 %s, config expects %s", c1_evidence, ev_sha, c1_evidence_sha256))
  br <- readRDS(c1_evidence)
  if (!"c1_hard" %in% names(br)) stop(c1_evidence, " has no c1_hard column (regenerate the report with model_report.R >= d1363e6)")
  n_hard_rows <- sum(br$c1_hard)
  status <- if (n_hard_rows > 0) "hard" else if (length(chains) < 4) "uncertified" else "ok"
  c1 <- list(status = status, c1_hard_rows = n_hard_rows, rows = nrow(br), chains_used = chains,
             evidence = normalizePath(c1_evidence, winslash = "/"), evidence_sha256 = ev_sha,
             override = FALSE, override_env = override_env)
  if (status == "hard") {
    if (!isTRUE(allow_c1_hard))
      stop(sprintf(paste0("gamble_predictor %s fails rulebook C.1 (status 'hard': %d of %d rotated coefficient rows ",
                          "derive from parameters beyond a hard limit; chains %s). Refusing to run. Set ",
                          "predictor_allow_c1_hard = TRUE (env %s=1) to override; the override is logged."),
                   path, n_hard_rows, nrow(br), paste(chains, collapse = ","), override_env), call. = FALSE)
    c1$override <- TRUE
    c1$override_statement <- sprintf("C.1 OVERRIDE (%s=1): gamble_predictor with status 'hard' (%d of %d rotated rows c1_hard); results are interim, not reportable",
                                     override_env, n_hard_rows, nrow(br))
    warning(sprintf("C.1 OVERRIDE: running on gamble_predictor with status 'hard' (%d rows c1_hard). Results are interim, not reportable.",
                    n_hard_rows), call. = FALSE, immediate. = TRUE)
  } else if (status == "uncertified") {
    warning(sprintf("gamble_predictor uses %d chain(s): C.1 cannot certify convergence (needs >= 4).", length(chains)),
            call. = FALSE, immediate. = TRUE)
  }
  list(pred = pred, path = normalizePath(path, winslash = "/"), sha256 = sha, c1 = c1)
}

# ---- class map ---------------------------------------------------------------------------------------------
#' Map every GLOBIOM class of the downscaling (start map and targets) onto predictor classes.
#' Rules, in order (method column):
#'   crosswalk         the class equals a crosswalk class (GLOBIOM_UNFCCC[_GLOBIOM_mngmt]) with fitted members
#'   crosswalk_prefix  the longest token prefix of the class is such a crosswalk class (Cropland_HI_Barl -> Cropland_HI)
#'   crosswalk_family  the class is a token prefix of crosswalk classes (Pasture -> Pasture_HI, _HIO, _LI, _LIO)
#'   donor / donor_family  resolve_class_donor() (the pipeline's existing donor rule, with the configured
#'                     token equivalents), one class or the whole family
#'   nodata            NODATA: no members (it closes the stlag block)
#'   unresolved        none of the above: the run stops
#' Members are the fitted classes (pred$classes) only; LAMASUS_GLOBIOM crosswalk values without a fitted class
#' (e.g. Cropland_IR) contribute nothing.
build_predictor_class_map <- function(classes, pred_classes, thematic, token_equivalents = list(),
                                      nodata_classes = "NODATA") {
  th <- as.data.table(thematic)
  need <- c("GLOBIOM_UNFCCC", "GLOBIOM_mngmt", "LAMASUS_GLOBIOM")
  if (!all(need %in% names(th))) stop("thematic mapping lacks ", paste(setdiff(need, names(th)), collapse = ", "))
  th[, comp := fifelse(is.na(GLOBIOM_mngmt) | trimws(GLOBIOM_mngmt) == "", trimws(GLOBIOM_UNFCCC),
                       paste(trimws(GLOBIOM_UNFCCC), trimws(GLOBIOM_mngmt), sep = "_"))]
  cw <- th[LAMASUS_GLOBIOM %in% pred_classes, .(members = list(sort(unique(LAMASUS_GLOBIOM)))), by = comp]
  cw_members <- setNames(cw$members, cw$comp)
  toks <- function(x) strsplit(x, "_", fixed = TRUE)[[1]]
  out <- list()
  for (k in sort(unique(classes))) {
    tk <- toks(k); mem <- character(0); method <- "unresolved"; via <- NA_character_
    if (k %in% nodata_classes) { method <- "nodata" }
    else {
      for (n in length(tk):1) {                                        # crosswalk / crosswalk_prefix
        cand <- paste(tk[1:n], collapse = "_")
        if (cand %in% names(cw_members)) { mem <- cw_members[[cand]]; via <- cand
          method <- if (n == length(tk)) "crosswalk" else "crosswalk_prefix"; break }
      }
      if (!length(mem)) {                                              # crosswalk_family
        fam <- names(cw_members)[vapply(names(cw_members), function(cn) {
          ct <- toks(cn); length(ct) > length(tk) && identical(ct[seq_along(tk)], tk) }, logical(1))]
        if (length(fam)) { mem <- sort(unique(unlist(cw_members[fam]))); method <- "crosswalk_family"
          via <- paste(sort(fam), collapse = "|") }
      }
      if (!length(mem)) {                                              # donor rule
        d <- resolve_class_donor(k, pred_classes, token_equivalents)
        if (length(d) && !anyNA(d)) { mem <- sort(d); method <- if (length(d) == 1) "donor" else "donor_family" }
      }
    }
    out[[k]] <- if (length(mem)) data.table(globiom_class = k, predictor_class = mem, method = method, via = via)
                else data.table(globiom_class = k, predictor_class = NA_character_, method = method, via = via)
  }
  cm <- rbindlist(out)
  cm[, n_members := sum(!is.na(predictor_class)), by = globiom_class]
  cm[]
}

#' Apply reviewed class decisions (class_map_overrides.csv) to a class map
#' Each rule replaces the members of every class matching class_pattern (regex) with `members`
#' ("|"-separated predictor classes, or "@<class>" = the members another class has before overrides).
#' A rule that matches no class, names an unknown predictor class, or overlaps another rule stops.
#' Overridden rows get method "override" and via "rule <n>".
apply_class_map_overrides <- function(cm, overrides, pred_classes) {
  ov <- as.data.table(overrides); cm <- copy(cm)
  base <- split(cm$predictor_class, cm$globiom_class)
  hit <- lapply(ov$class_pattern, function(p) grep(p, names(base), value = TRUE))
  empty <- ov$rule[lengths(hit) == 0]
  if (length(empty)) stop("class_map override rule(s) ", paste(empty, collapse = ", "), " match no class of this run")
  dup <- unlist(hit)[duplicated(unlist(hit))]
  if (length(dup)) stop("classes matched by several override rules: ", paste(unique(dup), collapse = ", "))
  rows <- list()
  for (i in seq_len(nrow(ov))) {
    m <- ov$members[i]
    mem <- if (startsWith(m, "@")) { src <- substring(m, 2)
      if (!src %in% names(base)) stop("override rule ", ov$rule[i], ": class ", src, " is not in the class map")
      sort(base[[src]]) } else sort(strsplit(m, "|", fixed = TRUE)[[1]])
    bad <- setdiff(mem, pred_classes)
    if (length(bad) || !length(mem)) stop("override rule ", ov$rule[i], ": not predictor classes: ", paste(bad, collapse = ", "))
    rows[[i]] <- CJ(globiom_class = hit[[i]], predictor_class = mem)[, `:=`(method = "override", via = paste("rule", ov$rule[i]))]
  }
  new <- rbindlist(rows)
  cm <- rbind(cm[!globiom_class %in% new$globiom_class, .(globiom_class, predictor_class, method, via)], new)
  setorder(cm, globiom_class, predictor_class)
  cm[, n_members := sum(!is.na(predictor_class)), by = globiom_class]
  cm[]
}

# ---- unit table ---------------------------------------------------------------------------------------------
#' The predictor's unit table for the downscaling domain: one row per downscaling unit (ns), with
#' the fit's covariates (design dump, raw design scale, as predict() expects), the group key
#' pred$groups$col, coordinates X, Y (EPSG:3035 cell centres, master mapping x/y_<res>kmID; equal to the
#' design's coord_X/coord_Y on every design unit, checked) and has_cov.
#' Units of the domain without a design row take their covariates from the input space (build_predictor_input_space.R:
#' the builder's own aggregation from the design's inputs, verified against the design, with the declared fallback
#' for covariates missing over the whole unit), when one is given: cov_source = "input_space", the fill flags and
#' extrapolation flags kept. Units in neither are kept with has_cov = FALSE: they enter the stlag of their
#' neighbours through their state, but get no model utility (policy in the adapter).
#' @param input_space NULL, or a data.table(ns, <pred$input_cols>, fill_*, n_filled, n_outside_range, outside_cols)
#' @param unit_cell NULL (the unit's lag cell is the key prefix of ns: downscaling units at the fit's lag
#'   resolution), or data.table(ns, cell): the lag-resolution cell of each unit when the units are SUB-UNITS of
#'   the fit's lag cells (e.g. 5 km units in 10 km cells). The unit then carries its parent cell's coordinates,
#'   so lag_columns() combines the sub-units of one cell before taking the queen-8 lag.
build_predictor_units <- function(pred, design, domain, re_groups, cell_coords, input_space = NULL, unit_cell = NULL) {
  d <- design
  if (!identical(colnames(d$X_mat), pred$design_cols)) stop("design X_mat columns differ from the predictor's design columns")
  gcol <- pred$groups$col
  if (!identical(d$re_group_col, gcol)) stop(sprintf("design re_group_col '%s' != predictor group col '%s'", d$re_group_col, gcol))
  du <- data.table(ns = d$row_ID, .grp_design = d$re_group_names[d$group_idx_vec], X = d$coord_X, Y = d$coord_Y)
  du <- cbind(du, as.data.table(d$X_mat[, pred$input_cols, drop = FALSE]))
  # did the FIT see a complete neighbourhood here? (complete_only: an incomplete one is all-zero in the design)
  if (!all(pred$nbhd_lag$cols %in% colnames(d$X_mat))) stop("design X_mat lacks the predictor's spatial-lag columns")
  du[, fit_lag_complete := rowSums(d$X_mat[, pred$nbhd_lag$cols, drop = FALSE]) > 0]
  du[, cov_source := "design"]
  if (anyDuplicated(du$ns)) stop("design row_ID is not unique")
  if (!is.null(input_space)) {
    is <- as.data.table(input_space)
    miss <- setdiff(c("ns", pred$input_cols), names(is))
    if (length(miss)) stop("input space lacks columns: ", paste(miss, collapse = ", "))
    if (anyDuplicated(is$ns)) stop("input space ns is not unique")
    if (length(intersect(is$ns, du$ns))) stop("input space overlaps the design (", length(intersect(is$ns, du$ns)), " units): the design rows must win")
    if (is[, anyNA(.SD), .SDcols = pred$input_cols]) stop("input space has NA covariates (the fallback must have filled them)")
    keep <- c("ns", pred$input_cols, grep("^fill_", names(is), value = TRUE), intersect(c("n_filled", "n_outside_range", "outside_cols"), names(is)))
    # a per-unit group (the unit's own fit group, e.g. ISO3C BEL / LUX inside the merged region BLX) wins over the
    # region crosswalk label
    if ("group" %in% names(is)) keep <- c(keep, "group")
    is <- is[, ..keep][, `:=`(.grp_design = NA_character_, X = NA_real_, Y = NA_real_, fit_lag_complete = NA, cov_source = "input_space")]
    if ("group" %in% names(is)) setnames(is, "group", ".grp_unit")
    du <- rbind(du, is, fill = TRUE)
  }
  dom <- unique(as.data.table(domain)[, .(ns, Ns_reg = as.character(Ns_reg))])
  if (anyDuplicated(dom$ns)) stop("a downscaling unit belongs to more than one Ns_reg")
  u <- merge(dom, du, by = "ns", all.x = TRUE, sort = TRUE)
  u[is.na(cov_source), cov_source := "none"]
  u[, has_cov := cov_source != "none"]
  # coordinates for every unit from the master mapping cell table (the design's own source)
  if (is.null(unit_cell)) u[, cell := sub("_.*$", "", ns)] else {
    uc <- unique(as.data.table(unit_cell)[, .(ns = as.character(ns), cell = as.character(cell))])
    if (anyDuplicated(uc$ns)) stop("unit_cell: a unit with several lag cells")
    u[uc, cell := i.cell, on = "ns"]
    if (u[, anyNA(cell)]) stop(sprintf("unit_cell: %d domain units without a lag cell", u[is.na(cell), .N]))
  }
  cc <- as.data.table(cell_coords)
  u[cc, `:=`(Xm = i.x, Ym = i.y), on = "cell"]
  if (u[cov_source == "design", any(is.na(Xm) | Xm != X | Ym != Y)]) stop("design coordinates differ from the master-mapping cell coordinates")
  if (u[, anyNA(Xm)]) stop(sprintf("%d units have no cell coordinates in the master mapping", u[is.na(Xm), .N]))
  u[, `:=`(X = Xm, Y = Ym)][, c("Xm", "Ym") := NULL]
  # Input-space units are not design units (other keys, e.g. cell x GLOB_country downscaling units vs cell x
  # GLOB_NUTS3 fit units). Whether the FIT saw a complete neighbourhood is a property of the grid cell: taken from
  # the design rows of the same cell (complete if any design row of the cell has a non-zero lag); NA where the
  # cell has no design row (then the fit's rule holds: zero lag when the neighbourhood is incomplete).
  dcell <- data.table(cell = sub("_.*$", "", d$row_ID), lc = rowSums(d$X_mat[, pred$nbhd_lag$cols, drop = FALSE]) > 0)[
    , .(lc = any(lc)), by = cell]
  u[dcell, fit_lag_cell := i.lc, on = "cell"]
  u[cov_source == "input_space", fit_lag_complete := fit_lag_cell]
  u[, fit_lag_cell := NULL]
  # group key: the design's label for design units; the region's crosswalk label otherwise
  rg <- as.data.table(re_groups)[, .(Ns_reg = as.character(Ns_reg), .grp_region = group_label)]
  u[rg, .grp_region := i..grp_region, on = "Ns_reg"]
  if (u[cov_source == "design", any(.grp_design != .grp_region | is.na(.grp_region))])
    stop("the design's group label differs from the region crosswalk on some units")
  if (!".grp_unit" %in% names(u)) u[, .grp_unit := NA_character_]
  u[cov_source == "input_space" & !is.na(.grp_unit), .grp_region := .grp_unit]
  if (u[cov_source == "input_space", anyNA(.grp_region)])
    stop("input-space units in regions without a group label in re_groups.csv: ",
         paste(u[cov_source == "input_space" & is.na(.grp_region), unique(Ns_reg)], collapse = ", "))
  u[, (gcol) := fifelse(cov_source == "design", .grp_design, .grp_region)][, c(".grp_design", ".grp_region", ".grp_unit") := NULL]
  setcolorder(u, c("ns", "Ns_reg", gcol, "X", "Y", "cell", "has_cov", "cov_source"))
  u[]
}

#' Read the input space (units without a design row) and check it belongs to this design and predictor.
read_predictor_input_space <- function(dir, sha256 = NULL, design_sha256, predictor_sha256) {
  f <- file.path(dir, "input_space.parquet"); pf <- file.path(dir, "provenance.json")
  if (!file.exists(f) || !file.exists(pf)) stop("input space not found in ", dir, " (build it with scripts/gamble_core/build_predictor_input_space.R)")
  sha <- gp_sha256_file(f)
  if (nzchar(sha256 %||% "") && !identical(sha, tolower(sha256))) stop(sprintf("input space %s has SHA-256 %s, config expects %s", f, sha, sha256))
  prov <- jsonlite::fromJSON(pf, simplifyVector = FALSE)
  if (!identical(prov$output$sha256, sha)) stop(f, " does not match the SHA-256 in its provenance.json")
  if (!identical(prov$inputs$design$sha256, design_sha256)) stop("input space ", dir, " was built from another design")
  if (!identical(prov$inputs$predictor$sha256, predictor_sha256)) stop("input space ", dir, " was built for another predictor (column set and zero-sum check)")
  # time-varying socio covariates (build_predictor_input_space_from_dsinputs.R): checked against the provenance
  sy <- NULL
  if (!is.null(prov$output$socio_by_year)) {
    fs <- file.path(dir, prov$output$socio_by_year$file)
    if (!file.exists(fs)) stop("input space ", dir, " declares ", prov$output$socio_by_year$file, " but it is missing")
    if (!identical(gp_sha256_file(fs), prov$output$socio_by_year$sha256)) stop(fs, " does not match the SHA-256 in its provenance.json")
    sy <- list(data = as.data.table(arrow::read_parquet(fs)), path = normalizePath(fs, winslash = "/"),
               sha256 = prov$output$socio_by_year$sha256, cols = unlist(prov$socio_cols), base_year = prov$base_year,
               source = prov$inputs$source[c("path", "store", "sha256")], rules = prov$rules)
  }
  list(data = as.data.table(arrow::read_parquet(f)), path = normalizePath(f, winslash = "/"), sha256 = sha,
       fallback = prov$fallback, verification = prov$verification, extrapolation = prov$extrapolation, socio_by_year = sy)
}

#' Within-unit composition used to split a GLOBIOM state class over several lag classes
#' (Pasture -> Pasture_HI/HIO/LI/LIO, Urban -> Urban_*, Natural_unmanaged -> ...). Declared rule:
#' the unit's observed outcome-year (2018) shares over the members (design Y_pixel); for a unit that is not a
#' design unit (input space), the mean shares of the design rows of the same grid cell; where the unit has none
#' of the members, the mean composition of its group (country); else the mean over the whole design.
build_split_composition <- function(pred, design, units) {
  Y <- as.matrix(design$Y_pixel)
  if (is.null(colnames(Y))) stop("design Y_pixel has no class names")
  miss <- setdiff(pred$classes, colnames(Y)); if (length(miss)) stop("Y_pixel lacks ", paste(miss, collapse = ", "))
  Y <- Y[, pred$classes, drop = FALSE]
  Y <- Y / pmax(rowSums(Y), 1e-12)
  grp <- design$re_group_names[design$group_idx_vec]
  G <- rowsum(Y, grp) / as.vector(table(grp)[sort(unique(grp))])
  all_mean <- colMeans(Y)
  gcol <- pred$groups$col
  out <- matrix(NA_real_, nrow(units), length(pred$classes), dimnames = list(units$ns, pred$classes))
  i <- match(units$ns, design$row_ID)
  out[!is.na(i), ] <- Y[i[!is.na(i)], ]
  # units that are not design units: mean composition of the design rows of the same grid cell
  dcell <- sub("_.*$", "", design$row_ID)
  C <- rowsum(Y, dcell) / as.vector(table(dcell)[sort(unique(dcell))])
  ucell <- if ("cell" %in% names(units)) units$cell else sub("_.*$", "", units$ns)
  k <- which(is.na(i)); ic <- match(ucell[k], rownames(C))
  out[k[!is.na(ic)], ] <- C[ic[!is.na(ic)], ]
  list(unit = out, group = G, all = all_mean)
}

# ---- the adapter ---------------------------------------------------------------------------------------------
#' @param mode "mean" (posterior mean of the consumed utility), "mean_prob" (posterior mean over the kept draws of
#'   the class probabilities: per draw the predictor's softmax over all its classes, summed over a downscaling
#'   class's members, averaged over draws; passed as utility log(p_bar), floored at 1e-300) or "draw" (one draw)
#' @param missing_units what happens to units without a model utility (no covariates, has_cov = FALSE, or a
#'   group not in the fit without the pooled opt-in):
#'   "flat" (default): a region with NO unit with a model utility is declared in `flat_regions` and solved
#'     without MNL priors (cascade-core skips the adapter there: exogenous priors alone, as without a prior
#'     model). Units without a model utility in a region that has one get utility 0 (logged).
#'   "neutral": every such unit gets utility 0, also where the whole region has none (no flat regions).
#'   "stop": any such unit stops when the adapter is built.
#'   Independently, check_prior_coverage() stops when too much of the domain is left without a model utility.
#' @param pooled_regions Ns_reg values whose (unseen) group may use the pooled coefficients (explicit opt-in); a unit whose
#'   own group equals one of them is opted in too (e.g. CYP units inside the merged region GCM).
#' @param stlag_partial where the spatial lag is built from the neighbours present (region-isolated state):
#'   "region_border" (default) only for units whose neighbourhood was complete in the fit but is cut by the
#'   region border; "all_incomplete" for every unit with fewer than 8 neighbour cells in its region. There the
#'   lag is the mean composition of the present neighbour cells AND the unit's own cell (so it is defined even
#'   without neighbours). Elsewhere the fit's definition holds: 8 neighbours, or all zero where the fit had zero.
#' @param lag_weights NULL (default): the lag of a cell with several sub-units (units passed with their parent
#'   cell's coordinates) is the unweighted mean of the sub-units' shares, the fit's rule; "area": weighted by each
#'   unit's total area in the current state (the cell's true composition). gamble-core 2ceb3aa lag_columns(weights=).
#' The class map may carry a `lag_class` column: the STATE side (which lag class a downscaling class's area counts
#' as in the spatial lag) then uses it, the UTILITY side uses predictor_class. Without it, both use predictor_class.
#' Static lag classes (lag classes that are not model outcomes, e.g. water) must come from the state through
#' lag_class (as areas, normalized with the other lag classes per unit) or as share columns of `units`.
make_gamble_predictor_adapter <- function(pred, units, class_map, split_comp, mode = c("mean", "draw", "mean_prob"), draw = NULL,
                                          missing_units = c("flat", "stop", "neutral"), pooled_regions = character(0),
                                          stlag_partial = c("region_border", "all_incomplete"), chunk = 1500L,
                                          trace_dir = Sys.getenv("LAMASUS_PREDICTOR_TRACE_DIR", ""), lag_weights = NULL,
                                          pooled_mundlak = c("own", "pooled"), socio_by_year = NULL) {
  pooled_mundlak <- match.arg(pooled_mundlak)
  pooled_info <- NULL
  mode <- match.arg(mode); missing_units <- match.arg(missing_units); stlag_partial <- match.arg(stlag_partial)
  if (!is.null(lag_weights) && !identical(lag_weights, "area")) stop("lag_weights must be NULL or \"area\", not ", deparse(lag_weights))
  gcol <- pred$groups$col
  if (mode == "draw" && (is.null(draw) || !draw %in% pred_draw_ids(pred))) stop("mode 'draw' needs draw in 1..", dim(pred$draws$pooled)[3])
  has_lag_map <- "lag_class" %in% names(class_map)
  static_cl <- pred$nbhd_lag$static_classes %||% character(0)
  if (length(static_cl)) {
    from_state <- if (has_lag_map) intersect(static_cl, class_map$lag_class) else character(0)
    from_units <- intersect(setdiff(static_cl, from_state), names(units))
    miss_st <- setdiff(static_cl, c(from_state, from_units))
    if (length(miss_st)) stop("predictor has static lag classes (", paste(miss_st, collapse = ", "),
                              ") that neither the class map's lag_class nor the unit table supplies")
    if (length(from_units)) stop("static lag classes as unit-table share columns are not implemented here (",
                                 paste(from_units, collapse = ", "), "); supply them from the state through lag_class")
  }
  if (length(pred$tlag$cols)) stop("predictor has tlag columns; not implemented for this pipeline")
  lag_all <- c(pred$nbhd_lag$cols, pred$nbhd_lag$nodata_col)
  if (length(intersect(pred$mundlak$mean_cols, lag_all))) stop("Mundlak means include lag columns: they would have to be recomputed every period")
  if (any(class_map$method == "unresolved")) stop("class map has unresolved classes: ", paste(unique(class_map[method == "unresolved", globiom_class]), collapse = ", "))
  units <- copy(as.data.table(units)); setkey(units, ns)
  # parameters per row: label must be a fitted group, or the region opted in to pooled coefficients
  # the predictor cuts the group key itself when the fit did (groups$sliced: CAPRI_NUTS -> 2-letter country)
  units[, seen := (if (isTRUE(pred$groups$sliced)) substr(get(gcol), 1, 2) else get(gcol)) %in% pred$groups$levels]
  # the opt-in names regions; it also reaches a unit whose own group is such a region (CYP units in MAGNET's GCM)
  units[, pooled_ok := !seen & (Ns_reg %in% pooled_regions | get(gcol) %in% pooled_regions)]
  units[, predict_row := has_cov & (seen | pooled_ok)]
  no_model <- units[predict_row == FALSE, .(units = .N, no_cov = sum(!has_cov), unseen_group = sum(has_cov & !seen & !pooled_ok),
                                             groups = paste(unique(get(gcol)[!seen]), collapse = "|")), by = Ns_reg]
  if (missing_units == "stop" && nrow(no_model))
    stop("gamble_predictor: units without a model utility (no covariates, or a group not in the fit and no pooled opt-in):\n",
         paste(capture.output(print(no_model)), collapse = "\n"),
         "\nSet missing_units = 'flat' (regions without any model utility are downscaled without MNL priors) or ",
         "'neutral' (utility 0, logged), or list regions in pooled_regions.")
  # regions in which no unit has a model utility: solved flat (no MNL priors) under "flat"
  reg_cov <- units[, .(predicted = sum(predict_row)), by = Ns_reg]
  flat_regions <- if (missing_units == "flat") sort(reg_cov[predicted == 0, Ns_reg]) else character(0)
  # Time-varying socio covariates (input space socio_by_year): per downscaling period the socio columns of every
  # unit with covariates take that year's values (the period's end year = the downscaling timestep; the fit's
  # covariates are contemporaneous with the outcome year), the rest stay at the input space's base year.
  socio_cols <- character(0); SY <- NULL
  if (!is.null(socio_by_year)) {
    socio_cols <- socio_by_year$cols
    if (!length(socio_cols) || length(setdiff(socio_cols, pred$input_cols)))
      stop("socio_by_year columns must be predictor input columns: ", paste(socio_cols, collapse = ", "))
    if (length(intersect(socio_cols, lag_all))) stop("socio_by_year includes lag columns")
    SY <- as.data.table(socio_by_year$data)[ns %in% units$ns]
    if (anyDuplicated(SY[, .(ns, year)])) stop("socio_by_year: more than one row per unit and year")
    if (SY[, anyNA(.SD), .SDcols = socio_cols]) stop("socio_by_year has NA values")
    setkey(SY, year, ns)
  }
  socio_year <- function(nd, timestep) {
    y <- suppressWarnings(as.integer(as.character(timestep)))
    if (is.na(y) || !y %in% SY$year) stop(sprintf("socio_by_year has no year %s (years: %s)", timestep, paste(unique(SY$year), collapse = ", ")))
    v <- SY[.(y, as.character(nd$ns))]
    has <- !is.na(v[[socio_cols[1]]])
    if (any(nd$has_cov & !has)) stop(sprintf("socio_by_year %d: %d units with covariates have no values, e.g. %s", y,
                                             sum(nd$has_cov & !has), nd$ns[nd$has_cov & !has][1]))
    for (cc in socio_cols) nd[[cc]][has] <- v[[cc]][has]
    nd
  }
  # Mundlak means over all domain units with covariates (dynamic = this domain); with socio_by_year once per period,
  # from that period's covariates (the group means move with the projected socio covariates), else once
  mm_of <- function(nd_dom) {
    if (!nrow(nd_dom)) return(NULL)                                   # no predictable unit: nothing is ever predicted
    for (j in lag_all) nd_dom[[j]] <- 0                               # not among the mean columns (checked)
    MM <- mundlak_group_means(pred, nd_dom)
    # pooled_mundlak = "pooled": groups predicted with the pooled coefficients (opted-in regions, group not in the
    # fit) also take the pooled Mundlak means: the mean over all domain units of fitted groups, instead of their
    # own group's means. "own" (default): their own units' means.
    pk <- unique(as.character(.gp_group_key(pred, nd_dom[nd_dom$pooled_ok, , drop = FALSE])))
    if (pooled_mundlak == "pooled" && length(pk)) {
      seen_rows <- nd_dom[nd_dom$seen, , drop = FALSE]
      if (!nrow(seen_rows)) stop("pooled_mundlak = 'pooled': no domain unit of a fitted group to average over")
      grand <- colMeans(.gp_design_cols(pred, seen_rows)[, colnames(MM), drop = FALSE])
      MM[pk, ] <- matrix(grand, nrow = length(pk), ncol = ncol(MM), byrow = TRUE)
      pooled_info <<- list(groups = pk, units_averaged = nrow(seen_rows))
    }
    MM
  }
  nd_dom0 <- as.data.frame(units[predict_row == TRUE])
  MM <- mm_of(nd_dom0)
  mm_cache <- new.env()
  mm_for <- function(timestep) {
    if (is.null(SY)) return(MM)
    k <- as.character(as.integer(as.character(timestep)))
    if (is.null(mm_cache[[k]])) mm_cache[[k]] <- mm_of(socio_year(nd_dom0, timestep))
    mm_cache[[k]]
  }
  members <- split(class_map[!is.na(predictor_class), predictor_class], class_map[!is.na(predictor_class), globiom_class])
  gl_classes <- names(members)
  multi <- names(members)[lengths(members) > 1]
  pc <- pred$classes
  # state side: lag_class when the class map has it (several downscaling classes may count as one lag class;
  # a class with lag_class NA is left out of the lag composition, like NODATA), else predictor_class
  state_cm <- if (has_lag_map) {
    sc <- class_map[!is.na(lag_class), .(globiom_class, predictor_class = lag_class)]
    sc <- unique(sc)[, n_members := .N, by = globiom_class]
    bad_lag <- setdiff(sc$predictor_class, pred$nbhd_lag$classes)
    if (length(bad_lag)) stop("class map lag_class values that are not lag classes of the predictor: ", paste(bad_lag, collapse = ", "))
    if (any(sc$n_members > 1)) stop("lag_class: one lag class per downscaling class (", paste(unique(sc[n_members > 1, globiom_class]), collapse = ", "), ")")
    sc
  } else class_map[!is.na(predictor_class)]
  env <- new.env()
  env$pooled_mundlak <- pooled_info
  env$log <- list(); env$lag_log <- list()
  env$trace_id <- sprintf("%s-%d", format(Sys.time(), "%Y%m%d%H%M%OS3"), Sys.getpid())   # one per adapter (scenario chunk)

  # state (ns, from_class, value) -> lag-class areas, wide, rows = units$ns order of `ns_reg`
  lag_state <- function(areas, ns_reg) {
    a <- as.data.table(areas)[, .(value = sum(value)), by = .(ns, globiom_class = as.character(from_class))]
    unk <- setdiff(unique(a$globiom_class), class_map$globiom_class)
    if (length(unk)) stop("state classes missing from the class map: ", paste(unk, collapse = ", "))
    a <- merge(a, state_cm[, .(globiom_class, predictor_class, n_members)], by = "globiom_class", allow.cartesian = TRUE)
    a[, w := 1]
    mm <- a[n_members > 1]
    if (nrow(mm)) {                                                   # split rule: unit -> group -> domain
      U <- split_comp$unit; Gm <- split_comp$group; Al <- split_comp$all
      grp <- units[.(mm$ns), get(gcol)]
      mm[, wu := U[cbind(match(ns, rownames(U)), match(predictor_class, colnames(U)))]]
      mm[, wg := Gm[cbind(match(grp, rownames(Gm)), match(predictor_class, colnames(Gm)))]]
      mm[, wa := unname(Al[predictor_class])]
      mm[, rule := { su <- sum(wu, na.rm = TRUE); sg <- sum(wg, na.rm = TRUE)
                     if (su > 0) "unit" else if (sg > 0) "group" else "domain" }, by = .(ns, globiom_class)]
      mm[, w := switch(rule[1], unit = wu / sum(wu), group = wg / sum(wg), domain = wa / sum(wa)), by = .(ns, globiom_class)]
      env$split_rules <- rbind(env$split_rules, mm[, .(area = value[1]), by = .(ns, globiom_class, rule)][
        , .(timestep = env$cur_time, units = .N, area = sum(area)), by = .(globiom_class, rule)])
      a <- rbind(a[n_members == 1], mm[, names(a), with = FALSE])
    }
    S <- dcast(a[, .(v = sum(value * w)), by = .(ns, predictor_class)], ns ~ predictor_class, value.var = "v", fill = 0)
    for (cl in setdiff(names(S), c("ns", pred$nbhd_lag$classes))) S[, (cl) := NULL]   # outcome classes that are no lag class
    for (cl in setdiff(pred$nbhd_lag$classes, names(S))) S[, (cl) := 0]
    S <- S[.(ns_reg), on = "ns"]; for (cl in pred$nbhd_lag$classes) set(S, which(is.na(S[[cl]])), cl, 0)
    S
  }

  # Spatial lag where the region-isolated neighbourhood is incomplete: mean composition over the present
  # neighbour cells plus the unit's own cell (same per-cell composition as spatial_lag_composition(): shares
  # over the lag classes, sub-units of a cell averaged). Rows: see stlag_partial.
  sl <- pred$nbhd_lag; r_m <- sl$res_m
  off9 <- CJ(dx = c(-r_m, 0, r_m), dy = c(-r_m, 0, r_m))
  partial_lag <- function(nd, S, wts = NULL) {
    Sh <- .gp_shares(as.data.frame(S)[, sl$classes, drop = FALSE], sl$classes, "state")
    dt <- data.table(X = round(nd[[sl$coord[1]]]), Y = round(nd[[sl$coord[2]]]), Sh)
    cell <- if (is.null(wts)) dt[, lapply(.SD, mean), by = .(X, Y), .SDcols = sl$classes] else {
      dt[, .w := wts]
      dt[, lapply(.SD, function(v) if (sum(.w) > 0) sum(v * .w) / sum(.w) else mean(v)), by = .(X, Y), .SDcols = sl$classes] }
    nb <- cell[, .(nx = X + off9$dx, ny = Y + off9$dy, self = off9$dx == 0 & off9$dy == 0), by = .(X, Y)]
    j <- cell[nb, on = .(X = nx, Y = ny)]
    agg <- j[, c(list(n_nb = sum(!is.na(get(sl$classes[1])) & !self), n_all = sum(!is.na(get(sl$classes[1])))),
                 lapply(.SD, function(v) sum(v, na.rm = TRUE))), by = .(cx = i.X, cy = i.Y), .SDcols = sl$classes]
    key <- data.table(.row = seq_len(nrow(dt)), cx = dt$X, cy = dt$Y)
    m <- agg[key, on = .(cx, cy)][order(.row)]
    n_present <- m$n_nb
    target <- n_present < 8L & (stlag_partial == "all_incomplete" | (nd$fit_lag_complete %in% TRUE))
    rows <- which(target)
    Lp <- as.matrix(m[rows, sl$classes, with = FALSE]) / m$n_all[rows]
    Lp <- cbind(Lp, pmax(0, 1 - rowSums(Lp)))
    list(rows = rows, L = Lp, n_present = n_present)
  }

  # aggregated utilities V (units x GLOBIOM classes) in the baseline gauge for the region's state
  compute_V <- function(areas, timestep) {
    env$cur_time <- as.character(timestep)
    ns_reg <- sort(unique(as.character(areas$ns)))
    miss <- setdiff(ns_reg, units$ns); if (length(miss)) stop(length(miss), " state units are not in the predictor unit table, e.g. ", miss[1])
    S <- lag_state(areas, ns_reg)
    nd <- as.data.frame(units[.(ns_reg)])
    if (!is.null(SY)) nd <- socio_year(nd, timestep)
    MMt <- mm_for(timestep)
    wts <- if (identical(lag_weights, "area")) {                       # each unit's total area in the current state
      ua <- as.data.table(areas)[, .(a = sum(value)), by = .(ns = as.character(ns))]
      ua[.(ns_reg), on = "ns"]$a
    } else NULL
    L <- lag_columns(pred, nd, as.data.frame(S)[, pred$nbhd_lag$classes, drop = FALSE], weights = wts)$nbhd
    P <- partial_lag(nd, S, wts)
    L[P$rows, ] <- P$L
    for (j in colnames(L)) nd[[j]] <- L[, j]
    env$lag_log[[length(env$lag_log) + 1L]] <- data.table(timestep = as.character(timestep), Ns_reg = paste(unique(nd$Ns_reg), collapse = "|"),
      rule = c("fit_8_neighbours", "partial_present_plus_self", "zero_as_in_fit"),
      units = c(sum(P$n_present == 8L), length(P$rows), sum(P$n_present < 8L) - length(P$rows)))
    V <- matrix(0, length(ns_reg), length(gl_classes), dimnames = list(ns_reg, gl_classes))
    pr <- which(nd$predict_row)
    agg <- function(U) {                                              # U: rows x predictor classes (one draw)
      out <- matrix(0, nrow(U), length(gl_classes), dimnames = list(NULL, gl_classes))
      for (k in gl_classes) { m <- members[[k]]
        out[, k] <- if (length(m) == 1) U[, m] else { M <- U[, m, drop = FALSE]; mx <- apply(M, 1, max); mx + log(rowSums(exp(M - mx))) } }
      out
    }
    for (rows in split(pr, ceiling(seq_along(pr) / chunk))) {
      if (!length(rows)) next
      ndc <- nd[rows, , drop = FALSE]
      unseen_arg <- if (any(ndc$pooled_ok)) "pooled" else "error"     # pooled only reachable for opted-in rows
      if (unseen_arg == "pooled" && any(!ndc$seen & !ndc$pooled_ok)) stop("internal: unseen rows without opt-in")
      if (mode == "draw") {
        U <- predict(pred, ndc, draw = draw, output = "utility", mundlak_means = MMt, unseen = unseen_arg)
        V[rows, ] <- agg(U)
      } else if (mode == "mean_prob") {
        A <- predict(pred, ndc, draw = "all", output = "prob", mundlak_means = MMt, unseen = unseen_arg)
        Pm <- apply(A, c(1, 2), mean)                                 # rows x predictor classes: mean over draws
        pk <- vapply(gl_classes, function(k) rowSums(Pm[, members[[k]], drop = FALSE]), numeric(nrow(Pm)))
        if (!is.matrix(pk)) pk <- matrix(pk, nrow = nrow(Pm), dimnames = list(NULL, gl_classes))
        env$floored <- (env$floored %||% 0) + sum(pk < 1e-300)
        V[rows, ] <- log(pmax(pk, 1e-300))
      } else if (!length(multi)) {
        U <- predict(pred, ndc, stat = "mean", output = "utility", mundlak_means = MMt, unseen = unseen_arg)
        V[rows, ] <- agg(U)                                           # linear: mean coefficients = mean utility
      } else {
        A <- predict(pred, ndc, draw = "all", output = "utility", mundlak_means = MMt, unseen = unseen_arg)
        acc <- matrix(0, length(rows), length(gl_classes))
        for (dd in seq_len(dim(A)[3])) acc <- acc + agg(A[, , dd])
        V[rows, ] <- acc / dim(A)[3]
      }
    }
    env$log[[length(env$log) + 1L]] <- data.table(timestep = as.character(timestep), Ns_reg = paste(unique(nd$Ns_reg), collapse = "|"),
                                                  units = length(ns_reg), predicted = length(pr), neutral = length(ns_reg) - length(pr))
    # diagnostic trace (LAMASUS_PREDICTOR_TRACE_DIR): the state the utilities were computed from, the lag covariates and V
    if (nzchar(trace_dir)) {
      dir.create(trace_dir, showWarnings = FALSE, recursive = TRUE)
      rownames(L) <- ns_reg
      qs2::qs_save(list(timestep = as.character(timestep), Ns_reg = unique(as.character(nd$Ns_reg)),
                        state = as.data.table(areas)[, .(ns = as.character(ns), from_class = as.character(from_class), value)],
                        lag = L, V = V),
                   file.path(trace_dir, sprintf("V_%s_%s_%s_%03d.qs2", env$trace_id, paste(unique(nd$Ns_reg), collapse = "-"), timestep, length(env$log))))
    }
    V
  }

  utilities <- function(from_class, ns, to_class, timestep, areas) {
    if (!identical(env$key_time, timestep) || !identical(env$key_areas, areas)) {
      env$V <- compute_V(areas, timestep); env$key_time <- timestep; env$key_areas <- areas
    }
    V <- env$V
    unk <- setdiff(c(from_class, to_class), colnames(V))
    if (length(unk)) stop("classes not in the predictor class map: ", paste(unk, collapse = ", "))
    if (!all(ns %in% rownames(V))) stop("requested units are not in the region state")
    out <- V[ns, to_class, drop = FALSE] - V[ns, from_class]
    dimnames(out) <- list(ns, to_class)
    out
  }
  structure(list(utilities = utilities, env = env, units = units, mundlak_means = MM, members = members,
                 flat_regions = flat_regions,                        # read by cascade-core: these regions skip the adapter
                 lag_state = lag_state, partial_lag = partial_lag,      # exposed for diagnostics (lag comparisons)
                 info = list(mode = mode, draw = draw, draws_available = dim(pred$draws$pooled)[3], lag_weights = lag_weights %||% "none",
                             missing_units = missing_units, pooled_regions = pooled_regions, stlag_partial = stlag_partial,
                             pooled_mundlak = pooled_mundlak, pooled_mundlak_groups = env$pooled_mundlak$groups,
                             no_model_units = no_model, flat_regions = flat_regions)),
            class = c("transition_utility_adapter", "gamble_predictor_adapter"))
}

# ---- coverage gate --------------------------------------------------------------------------------------------
#' Hard error when the MNL prior would be missing for too much of the domain (decision 2026-12-02: a region without
#' covariates is downscaled flat, but if that holds for most of the area, or for several or very large countries,
#' the run is not the MNL-prior run it was meant to be). Regions are countries here (one Ns_reg per country; ROWE = UK).
#' A region counts as uncovered when at least `region_uncovered_share` of its area has no model utility.
#' @param units adapter units (ns, Ns_reg, predict_row)
#' @param area data.table(ns, area_km2)
#' @param gate list(max_area_share, max_uncovered_regions, large_region_km2, region_uncovered_share, scope)
#'   scope "domain" (default): every region of the domain counts; "target_regions": only regions with targets
#'   (`target_regions`) count -- regions without targets are not downscaled with a prior (static or kept as _other);
#'   they are reported (excluded_regions), not counted
#' @return the per-region coverage table and the domain totals (for the run manifest)
check_prior_coverage <- function(units, area, gate = list(), target_regions = NULL) {
  g <- modifyList(list(max_area_share = 0.5, max_uncovered_regions = 1L, large_region_km2 = 1e5,
                       region_uncovered_share = 0.5, scope = "domain"), gate)
  if (!g$scope %in% c("domain", "target_regions")) stop("coverage_gate scope must be 'domain' or 'target_regions'")
  a <- as.data.table(area)[, .(area_km2 = sum(area_km2)), by = .(ns = as.character(ns))]
  u <- merge(as.data.table(units)[, .(ns, Ns_reg, predict_row)], a, by = "ns", all.x = TRUE)
  excluded <- NULL
  if (g$scope == "target_regions") {
    if (is.null(target_regions)) stop("coverage_gate scope 'target_regions' needs the regions with targets")
    excluded <- u[!Ns_reg %in% target_regions, .(area_km2 = sum(area_km2), units = .N, units_without = sum(!predict_row)), by = Ns_reg]
    u <- u[Ns_reg %in% target_regions]
    if (!nrow(u)) stop("coverage gate: no unit of the domain lies in a region with targets")
  }
  if (u[, anyNA(area_km2)]) stop("check_prior_coverage: ", u[is.na(area_km2), .N], " units without an area")
  reg <- u[, .(area_km2 = sum(area_km2), area_without_km2 = sum(area_km2[!predict_row]),
               units = .N, units_without = sum(!predict_row)), by = Ns_reg]
  reg[, share_without := area_without_km2 / pmax(area_km2, 1e-12)]
  reg[, uncovered := share_without >= g$region_uncovered_share]
  setorder(reg, -area_without_km2)
  tot <- reg[, .(area_km2 = sum(area_km2), area_without_km2 = sum(area_without_km2))]
  tot[, share_without := area_without_km2 / area_km2]
  unc <- reg[uncovered == TRUE]
  why <- c(if (tot$share_without > g$max_area_share)
             sprintf("%.1f%% of the domain area has no model utility (limit %.0f%%)", 100 * tot$share_without, 100 * g$max_area_share),
           if (nrow(unc) > g$max_uncovered_regions)
             sprintf("%d regions are mostly without a model utility (limit %d): %s", nrow(unc), g$max_uncovered_regions,
                     paste(unc$Ns_reg, collapse = ", ")),
           if (any(unc$area_km2 >= g$large_region_km2))
             sprintf("large region(s) mostly without a model utility (>= %s km2): %s", format(g$large_region_km2, big.mark = ","),
                     paste(unc[area_km2 >= g$large_region_km2, sprintf("%s (%.0f km2)", Ns_reg, area_km2)], collapse = ", ")))
  if (length(why))
    stop("gamble_predictor coverage gate: the MNL prior would be missing for too much of the domain:\n  - ",
         paste(why, collapse = "\n  - "), "\n", paste(capture.output(print(reg[area_without_km2 > 0])), collapse = "\n"),
         "\nProvide covariates (or a fitted/pooled group) for these regions, or run with another prior_source. ",
         "Limits: config gamble_predictor$coverage_gate.")
  list(gate = g, regions = reg, total = tot, uncovered_regions = unc$Ns_reg, excluded_regions = excluded)
}

# ---- one entry point for the pipeline ------------------------------------------------------------------------
#' Load, check and assemble everything the predictor path needs, and return the adapter plus its provenance.
#' @param pcfg current_model_cfg$gamble_predictor
#' @param domain data.table(ns, Ns_reg, area_km2): the downscaling units of this run (after country filters) and
#'   their area (start map), for the coverage gate
#' @param run_classes every class of this run's start map and targets
#' @param target_regions the regions with targets (needed when coverage_gate$scope = "target_regions")
prepare_gamble_predictor_prior <- function(pcfg, domain, run_classes, grid_mapping_file, target_regions = NULL) {
  code <- load_gamble_predictor_code(pcfg$code_dir)
  obj <- load_gamble_predictor(pcfg$path, pcfg$sha256, pcfg$c1_evidence, isTRUE(pcfg$allow_c1_hard),
                               override_env = pcfg$allow_c1_hard_env %||% "LAMASUS_ALLOW_C1_HARD",
                               c1_evidence_sha256 = pcfg$c1_evidence_sha256)
  pred <- obj$pred
  des_sha <- gp_sha256_file(pcfg$design)
  if (nzchar(pcfg$design_sha256 %||% "") && !identical(des_sha, tolower(pcfg$design_sha256)))
    stop(sprintf("design %s has SHA-256 %s, config expects %s", pcfg$design, des_sha, pcfg$design_sha256))
  design <- readRDS(pcfg$design)
  # crosswalks: built for exactly this predictor, design and legend
  prov <- jsonlite::fromJSON(file.path(pcfg$crosswalk_dir, "provenance.json"))
  th_path <- gp_thematic_mapping_path(pcfg)
  th_sha <- gp_sha256_file(th_path)
  chk <- c(predictor = identical(prov$inputs$predictor$sha256, obj$sha256), design = identical(prov$inputs$design$sha256, des_sha),
           thematic_mapping = identical(prov$inputs$thematic_mapping$sha256, th_sha))
  if (!all(chk)) stop("crosswalks in ", pcfg$crosswalk_dir, " were built from a different ", paste(names(chk)[!chk], collapse = ", "),
                      ": rebuild them with scripts/gamble_core/build_predictor_crosswalks.R")
  re_groups <- fread(file.path(pcfg$crosswalk_dir, "re_groups.csv"), na.strings = c("", "NA"))
  class_map <- fread(file.path(pcfg$crosswalk_dir, "class_map.csv"), na.strings = c("", "NA"))
  miss_cls <- setdiff(run_classes, class_map$globiom_class)
  if (length(miss_cls)) stop("classes of this run missing from the class map (rebuild the crosswalks): ", paste(miss_cls, collapse = ", "))
  if (!"area_km2" %in% names(domain)) stop("prepare_gamble_predictor_prior: domain needs area_km2 per unit (coverage gate)")
  dom_area <- as.data.table(domain)[, .(area_km2 = sum(area_km2)), by = .(ns = as.character(ns))]
  domain <- unique(as.data.table(domain)[, .(ns = as.character(ns), Ns_reg = as.character(Ns_reg))])
  # Regions missing from re_groups.csv (a merged region of another macro model, e.g. MAGNET's GCM = GRC + CYP + MLT)
  # are checked below, once the input space is read: allowed only when every unit carries its own group there.
  miss_reg <- setdiff(domain$Ns_reg, re_groups$Ns_reg)
  # Cell coordinates from the master-mapping vintage the DESIGN was built on (found by its recorded file
  # name next to the run's mapping, checked by hash); the run's own vintage must place every domain cell at
  # the same coordinates, else stop (the stlag geometry would differ from the fit's).
  dgm <- design$input_provenance$grid_mapping
  design_gm <- file.path(dirname(grid_mapping_file), dgm$file)
  if (!file.exists(design_gm)) stop("the design's master mapping vintage ", dgm$file, " is not in ", dirname(grid_mapping_file))
  if (!identical(gp_sha256_file(design_gm), dgm$sha256)) stop(design_gm, " does not match the SHA-256 the design recorded")
  r <- pred$nbhd_lag$res_m / 1000
  cols <- paste0(c("EEA_", "x_", "y_"), r, "kmID")
  read_cells <- function(f) { cc <- unique(as.data.table(arrow::read_parquet(f, col_select = dplyr::all_of(cols))))
    setnames(cc, cols, c("cell", "x", "y")); cc[, cell := as.character(cell)]
    if (anyDuplicated(cc$cell)) stop(f, ": a ", r, " km cell with several coordinates"); cc }
  cc <- read_cells(design_gm)
  gm_sha <- gp_sha256_file(grid_mapping_file)
  # Downscaling units finer than the fit's lag cells (pcfg$unit_res_km, e.g. 5 km units, 10 km lag): each unit's
  # lag cell is its parent EEA_<r>kmID in the RUN's master mapping (EEA_<u>kmID -> EEA_<r>kmID, one parent each).
  u_res <- pcfg$unit_res_km %||% r
  unit_cell <- NULL; parent_check <- NULL
  if (!isTRUE(all.equal(as.numeric(u_res), as.numeric(r)))) {
    if (r %% u_res != 0) stop(sprintf("unit_res_km %s does not nest in the predictor's lag resolution %s km", u_res, r))
    pc <- c(paste0("EEA_", u_res, "kmID"), paste0("EEA_", r, "kmID"))
    pm <- unique(as.data.table(arrow::read_parquet(grid_mapping_file, col_select = dplyr::all_of(pc))))
    setnames(pm, pc, c("ucell", "cell")); pm[, `:=`(ucell = as.character(ucell), cell = as.character(cell))]
    pm <- pm[!is.na(ucell) & !is.na(cell)]
    multi <- pm[, .N, by = ucell][N > 1]
    if (nrow(multi)) stop(sprintf("%s: %d %s km cells map to several %s km cells, e.g. %s", basename(grid_mapping_file),
                                  nrow(multi), u_res, r, multi$ucell[1]))
    ua <- copy(dom_area)[, ucell := sub("_.*$", "", ns)]
    ua[pm, cell := i.cell, on = "ucell"]
    parent_check <- list(mapping = basename(grid_mapping_file), unit_res_km = u_res, lag_res_km = r,
                         units = nrow(ua), units_matched = ua[!is.na(cell), .N], area_matched_km2 = ua[!is.na(cell), sum(area_km2)],
                         units_unmatched = ua[is.na(cell), .N], area_unmatched_km2 = ua[is.na(cell), sum(area_km2)],
                         unmatched = ua[is.na(cell), .(ns, area_km2)])
    if (parent_check$units_unmatched > 0)
      stop(sprintf("%d downscaling units (%.1f km2) have no %s km parent cell in %s, e.g. %s", parent_check$units_unmatched,
                   parent_check$area_unmatched_km2, r, basename(grid_mapping_file), ua[is.na(cell), ns][1]))
    unit_cell <- ua[, .(ns, cell)]
  }
  dom_cells <- if (is.null(unit_cell)) unique(sub("_.*$", "", domain$ns)) else unique(unit_cell$cell)
  if (!identical(gm_sha, dgm$sha256)) {
    cr <- read_cells(grid_mapping_file)[cell %in% dom_cells]
    cmp <- merge(cr, cc, by = "cell", all.x = TRUE, suffixes = c("_run", "_design"))
    if (cmp[, any(is.na(x_design) | x_run != x_design | y_run != y_design)])
      stop(sprintf("run mapping %s and design mapping %s place %d domain cells differently", basename(grid_mapping_file), dgm$file,
                   cmp[is.na(x_design) | x_run != x_design | y_run != y_design, .N]))
  }
  ins <- if (nzchar(pcfg$input_space_dir %||% ""))
    read_predictor_input_space(pcfg$input_space_dir, pcfg$input_space_sha256, des_sha, obj$sha256) else NULL
  # A region missing from re_groups.csv takes no label of its own: each unit's own input-space group (as the
  # <cell>_BEL / <cell>_LUX units of BLX) is then the only label. Every unit of the region must have one, else stop.
  regions_by_unit_group <- NULL
  if (length(miss_reg)) {
    ig <- if (!is.null(ins) && "group" %in% names(ins$data)) unique(as.data.table(ins$data)[, .(ns = as.character(ns), group)]) else NULL
    mu <- domain[Ns_reg %in% miss_reg]
    if (!is.null(ig)) mu <- merge(mu, ig, by = "ns", all.x = TRUE) else mu[, group := NA_character_]
    bad <- mu[is.na(group), .(units = .N), by = Ns_reg]
    if (nrow(bad)) stop("regions missing from re_groups.csv: ", paste(bad$Ns_reg, collapse = ", "),
                        " (units without their own input-space group: ", paste(sprintf("%s %d", bad$Ns_reg, bad$units), collapse = ", "), ")")
    regions_by_unit_group <- mu[, .(units = .N, groups = paste(sort(unique(group)), collapse = "|")), by = Ns_reg]
    message(sprintf(">>> Regions not in re_groups.csv, labelled by their units' own groups: %s",
                    paste(sprintf("%s (%s)", regions_by_unit_group$Ns_reg, regions_by_unit_group$groups), collapse = "; ")))
  }
  units <- build_predictor_units(pred, design, domain, re_groups, cc, if (is.null(ins)) NULL else ins$data, unit_cell = unit_cell)
  design_lag_complete <- rowSums(design$X_mat[, pred$nbhd_lag$cols, drop = FALSE]) > 0
  if (nrow(units) != nrow(domain)) stop("unit table rows != domain units")
  split <- build_split_composition(pred, design, units)
  mode <- pcfg$uncertainty %||% "mean"
  adapter <- make_gamble_predictor_adapter(pred, units, class_map, split, mode = mode,
                                           draw = if (identical(mode, "draw")) as.integer(pcfg$draw) else NULL,
                                           missing_units = pcfg$missing_units %||% "flat",
                                           pooled_regions = pcfg$pooled_regions %||% character(0),
                                           stlag_partial = pcfg$stlag_partial %||% "region_border",
                                           lag_weights = pcfg$lag_weights,
                                           pooled_mundlak = pcfg$pooled_mundlak %||% "own",
                                           socio_by_year = if (is.null(ins)) NULL else ins$socio_by_year)
  if (nzchar(Sys.getenv("LAMASUS_PREDICTOR_TRACE_DIR", ""))) {          # diagnostic: the adapter for offline recomputation
    dir.create(Sys.getenv("LAMASUS_PREDICTOR_TRACE_DIR"), showWarnings = FALSE, recursive = TRUE)
    saveRDS(adapter, file.path(Sys.getenv("LAMASUS_PREDICTOR_TRACE_DIR"), sprintf("adapter_%s.rds", adapter$env$trace_id)))
  }
  coverage <- check_prior_coverage(adapter$units, dom_area, pcfg$coverage_gate %||% list(), target_regions)
  unseen <- re_groups[Ns_reg %in% domain$Ns_reg & !in_fit]
  if (!is.null(regions_by_unit_group)) unseen <- rbind(unseen, data.table(Ns_reg = regions_by_unit_group$Ns_reg), fill = TRUE)
  provenance <- list(
    prior_source = "gamble_predictor",
    predictor = list(path = obj$path, sha256 = obj$sha256, built = format(pred$provenance$built),
                     run_dir = pred$provenance$run_dir, design = pred$provenance$design,
                     chains_used = pred$provenance$chains_used, chains_excluded = pred$provenance$chains_excluded,
                     draws_kept = pred$provenance$draws_kept, design_gamble_core_commit = pred$provenance$design_provenance$commit),
    c1 = obj$c1,
    code = code,
    design = list(path = normalizePath(pcfg$design, winslash = "/"), sha256 = des_sha),
    crosswalks = list(dir = normalizePath(pcfg$crosswalk_dir, winslash = "/"), built = prov$built,
                      re_groups_sha256 = gp_sha256_file(file.path(pcfg$crosswalk_dir, "re_groups.csv")),
                      class_map_sha256 = gp_sha256_file(file.path(pcfg$crosswalk_dir, "class_map.csv"))),
    thematic_mapping = list(path = th_path, sha256 = th_sha),
    grid_mapping = list(run = list(path = grid_mapping_file, sha256 = gm_sha),
                        design = list(path = design_gm, sha256 = dgm$sha256),
                        same_vintage = identical(gm_sha, dgm$sha256),
                        domain_cells_checked = length(dom_cells),
                        unit_parent_cells = if (is.null(parent_check)) "units are lag cells" else parent_check[setdiff(names(parent_check), "unmatched")]),
    lag_weights = list(setting = pcfg$lag_weights %||% "NULL",
                       statement = if (is.null(pcfg$lag_weights)) "unweighted mean of the sub-units' shares per lag cell (the fit's design rule)"
                                   else "sub-units weighted by their area in the current state (the lag cell's true composition)"),
    uncertainty = list(mode = mode, draw = adapter$info$draw, draws_available = adapter$info$draws_available,
                       statement = if (mode == "mean") "declared point estimate: posterior mean (over the kept draws) of the transition utility the solver consumes; downscaled outputs carry no parameter uncertainty"
                                   else if (mode == "mean_prob") sprintf("declared point estimate: posterior mean over the %d kept draws of the class probabilities (per draw the predictor's softmax over its classes, summed over each downscaling class's members), passed to the solver as utility log(p_bar); not probabilities from mean coefficients; downscaled outputs carry no parameter uncertainty", adapter$info$draws_available)
                                   else sprintf("ensemble member: posterior draw %d of %d (one complete run per draw)", adapter$info$draw, adapter$info$draws_available)),
    covariates = if (is.null(ins$socio_by_year)) "static: the fit's covariate year (design cov_years) in every period; no projected covariates" else
      list(statement = sprintf("time-varying %s: each downscaling period takes the values of its timestep year from %s; every other covariate stays at the input space's base year %s",
                               paste(ins$socio_by_year$cols, collapse = ", "), basename(ins$socio_by_year$path), ins$socio_by_year$base_year),
           file = ins$socio_by_year$path, sha256 = ins$socio_by_year$sha256, source = ins$socio_by_year$source,
           rules = ins$socio_by_year$rules, years = sort(unique(ins$socio_by_year$data$year))),
    stlag = list(definition = "rebuilt every period from the region's own downscaled state (previous period as is); queen-8, region-isolated",
                 partial = sprintf("stlag_partial = '%s': where the region border cuts the neighbourhood%s, the lag is the mean composition of the present neighbour cells and the unit's own cell (the fit's definition: 8 neighbours, all zero when incomplete)",
                                   adapter$info$stlag_partial, if (adapter$info$stlag_partial == "region_border") " of a unit whose neighbourhood was complete in the fit" else " (any incomplete neighbourhood)"),
                 fit_incomplete_design_rows = sum(!design_lag_complete),
                 lag_step = "fit: 2010 state for 2018 outcomes (8 years); projection: one downscaling period (10 years for GLOBIOM)"),
    mundlak = if (is.null(ins$socio_by_year)) "dynamic: group means over all domain units with covariates (static covariates, so constant over periods)"
              else "dynamic: group means over all domain units with covariates, recomputed every period from that period's covariates (the time-varying socio columns move them)",
    input_space = if (is.null(ins)) "none: units without a design row have no covariates" else
      list(path = ins$path, sha256 = ins$sha256, verification = ins$verification, fallback = ins$fallback,
           domain_units = sum(units$cov_source == "input_space"),
           domain_units_filled = if ("n_filled" %in% names(units)) units[cov_source == "input_space", sum(n_filled > 0)] else 0L,
           domain_units_outside_fit_range = if ("n_outside_range" %in% names(units)) units[cov_source == "input_space", sum(n_outside_range > 0)] else 0L,
           by_region = units[cov_source == "input_space", .(units = .N,
                             filled = if ("n_filled" %in% names(units)) sum(n_filled > 0) else 0L,
                             outside_fit_range = if ("n_outside_range" %in% names(units)) sum(n_outside_range > 0) else 0L), by = Ns_reg]),
    units = list(domain = nrow(units), with_covariates = sum(units$has_cov), predicted = sum(adapter$units$predict_row),
                 from_design = sum(units$cov_source == "design"), from_input_space = sum(units$cov_source == "input_space"),
                 without_model_utility = sum(!adapter$units$predict_row),
                 area_policy = adapter$info$missing_units),
    flat_regions = adapter$flat_regions,
    coverage = list(gate = coverage$gate, total = coverage$total, uncovered_regions = coverage$uncovered_regions,
                    regions_not_counted_no_targets = coverage$excluded_regions,
                    regions_with_missing_area = coverage$regions[area_without_km2 > 0]),
    no_model_units_by_region = adapter$info$no_model_units,
    regions_without_fitted_group = unseen$Ns_reg,
    regions_by_unit_group = regions_by_unit_group,
    pooled_regions = adapter$info$pooled_regions,
    pooled = list(regions = adapter$info$pooled_regions, coefficients = "population-level (unseen = 'pooled')",
                  mundlak_means = if (identical(adapter$info$pooled_mundlak, "pooled"))
                    sprintf("pooled: mean over the %s domain units of fitted groups", adapter$env$pooled_mundlak$units_averaged %||% 0)
                    else "own: the region's own units", groups = adapter$info$pooled_mundlak_groups),
    class_map_methods = class_map[globiom_class %in% run_classes, .(classes = uniqueN(globiom_class)), by = method])
  list(adapter = adapter, provenance = provenance, pred = pred, units = units, class_map = class_map, design = design)
}
