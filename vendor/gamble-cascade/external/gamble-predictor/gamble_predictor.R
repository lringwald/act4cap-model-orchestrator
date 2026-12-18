# =============================================================================
# gamble_predictor.R -- a fitted production run as ONE self-contained predictor object
# =============================================================================
#   pred <- build_gamble_predictor(run_dir, design)          # once, from a finished flat_fit run
#   saveRDS(pred, "gamble_predictor_AGMIP.rds")
#
#   P <- predict(pred, newdata)                               # posterior-mean coefficients -> shares
#   P <- predict(pred, newdata, y_lag_state = A_prev)          # land-use lags rebuilt from the lag-year state
#   U <- predict(pred, newdata, output = "utility")            # log-utilities (cascade-core predict_model)
#   P <- predict(pred, newdata, stat = 0.975)                  # coefficient-wise 97.5% quantile (scenario)
#   P <- predict(pred, newdata, draw = 17)                     # ONE posterior draw (a coherent parameter set)
#   S <- predict(pred, newdata, draw = "all", probs = c(.025, .5, .975))   # predictive mean + quantiles
#
# WHAT `newdata` IS: the SIMPLE unit table -- one row per spatial unit, the covariates as they enter the
# design (or their raw form for log1p_ columns: `Pop` instead of `log1p_Pop`), every column of each
# constant-sum block (soil-class shares; the sampler's dropped reference column is reconstructed in the
# draws, so the FULL block goes in), the RE group key (pred$groups$col) and, when y_lag_state is given,
# the coordinates (X, Y). Everything else happens here, with the fit's own definitions:
#   * log1p transforms                       (log1p_<v> from <v> when only the raw column is given)
#   * the land-use LAGS (naming decided 2026-11-29; the stored columns still carry focal_/prev_):
#       stlag  spatio-temporal lag: neighbourhood composition at the LAG year (focal_* when the fit's
#              Y_lag year precedes the outcome year -- AGMIP/BIOCLIMA/LAMASUS: 2010 for 2018)
#       slag   spatial lag: the same, contemporaneous (BMLEH's focal_*)
#       tlag   temporal lag: the unit's own lag-year shares (prev_*), if the fit has such columns
#     built from y_lag_state (areas or shares per unit): shares over the lag classes -> cell mean over
#     fragments -> queen-8 mean, incomplete neighbourhoods 0 -> NODATA complement
#     (codes/spatial_lag.R, the routine that built the design). newdata may instead carry the lag
#     columns precomputed, under the fit's names or as slag_/stlag_/tlag_<class>.
#     Sub-units (rows sharing one lag cell's coordinates): unweighted mean of their shares by default, as
#     in the fit; lag_weights = <per-row weights or a column name> for the area-weighted composition.
#   * Mundlak group-mean columns             DYNAMIC by default (user decision 2026-11-29): the group
#                                            means are recomputed from newdata, so a projected change
#                                            in a country's covariates also moves the contextual
#                                            (between-group) effect; standardised with the FITTED
#                                            centre/scale. mundlak = "fit" reproduces the training
#                                            design (fit-time means; validation only).
#   * random effects                         the group's coefficients (mu + u_g); unseen groups pooled
#
# PARAMETERS. `stat` (mean / median / a probability) summarises EACH coefficient separately across the
# kept draws. That is a valid point estimate or scenario, but a set of coefficient-wise 97.5% quantiles
# is not a parameter vector the posterior ever produced, and its prediction is NOT the 97.5% quantile of
# the predicted land use. For credible intervals of predictions -- and above all of DOWNSCALED results,
# where the regional target matching couples all units -- run per draw (`draw = i` for i in
# pred_draw_ids(pred)) and take quantiles across the per-draw results, keeping each draw's own
# trajectory through time.
#
# Mundlak and regional calls: the dynamic group means need the WHOLE group (country). When predicting a
# subset of a country (e.g. one NUTS region at a time), compute the means once on the full domain with
# mundlak_group_means(pred, newdata_full, y_lag_state_full) and pass them as `mundlak_means`.
# =============================================================================
suppressMessages(library(data.table))
`%||%` <- function(a, b) if (!is.null(a)) a else b

# ---- build -------------------------------------------------------------------------------------------
# run_dir      : a flat_fit output dir (run_config.rds, mundlak_def.rds, posterior/)
# design       : the design dump the run was fitted on (path or the list itself)
# chains       : chains to use (default all found); exclude_chains: e.g. a chain that failed to mix
# n_draws      : kept draws stored in the object, spread evenly over chains and iterations (NULL = all)
build_gamble_predictor <- function(run_dir, design, posterior_dir = file.path(run_dir, "posterior"),
                                   chains = NULL, exclude_chains = integer(0), n_draws = 200L,
                                   verbose = TRUE) {
  if (!exists("recover_mnlogit_posterior")) stop("source codes/mnl_aux_func.R and codes/mnlogit_rcpp_sym.R first")
  des <- if (is.character(design)) readRDS(design) else design
  rc  <- readRDS(file.path(run_dir, "run_config.rds"))
  mdef_f <- file.path(run_dir, "mundlak_def.rds")
  mdef <- if (file.exists(mdef_f)) readRDS(mdef_f) else NULL
  meta <- qs2::qs_read(file.path(posterior_dir, "model_metadata.qs"))

  found <- sort(unique(as.integer(sub(".*_chain_(\\d+)\\.qs$", "\\1",
                 list.files(posterior_dir, "^posterior_batch_.*_chain_\\d+\\.qs$")))))
  chains <- setdiff(chains %||% found, exclude_chains)
  if (!length(chains)) stop("no chains left to read in ", posterior_dir)

  # ---- draws: pooled [k,J,D] and the RE rows' group deviations [r,J,G,D] ----
  re_names <- rc$data$re_idx
  pooled <- list(); dev <- list(); src <- list(); cov_names <- cat_names <- NULL
  per_chain <- if (is.null(n_draws)) NULL else diff(round(seq(0, n_draws, length.out = length(chains) + 1)))
  for (i in seq_along(chains)) {
    f <- recover_mnlogit_posterior(posterior_dir, chain_id = chains[i])
    nd <- dim(f$postb_pooled)[3]
    ix <- if (is.null(per_chain)) seq_len(nd) else unique(round(seq(1, nd, length.out = min(nd, per_chain[i]))))
    cov_names <- cov_names %||% dimnames(f$postb_total)[[1]] %||% f$var_names
    cat_names <- cat_names %||% dimnames(f$postb_total)[[2]] %||% f$cat_names
    re_rows <- match(re_names, cov_names)
    if (anyNA(re_rows)) stop("RE column(s) not among the fitted covariates: ", paste(re_names[is.na(re_rows)], collapse = ", "))
    # the group coefficients must equal the pooled ones outside the RE rows, or the compact storage is wrong
    chk <- max(abs(sweep(f$postb_total[-re_rows, , , ix[1], drop = FALSE], c(1, 2),
                         f$postb_pooled[-re_rows, , ix[1]], "-")))
    if (chk > 1e-8) stop(sprintf("group and pooled coefficients differ outside the RE rows (%.2e)", chk))
    pooled[[i]] <- f$postb_pooled[, , ix, drop = FALSE]
    dev[[i]] <- sweep(f$postb_total[re_rows, , , ix, drop = FALSE], c(1, 2, 4),
                      f$postb_pooled[re_rows, , ix, drop = FALSE], "-")
    src[[i]] <- data.frame(chain = chains[i], draw_in_chain = ix)
    rm(f); gc(FALSE)
  }
  pooled <- array(unlist(pooled), c(dim(pooled[[1]])[1:2], sum(sapply(pooled, function(a) dim(a)[3]))))
  dev <- array(unlist(lapply(dev, as.vector)), c(dim(dev[[1]])[1:3], dim(pooled)[3]))
  # unlist on a list of arrays concatenates along the LAST axis only when each block is contiguous in it:
  # true for [k,J,d_i] (draw is the slowest axis) and for [r,J,G,d_i].
  dimnames(pooled) <- list(cov_names, cat_names, NULL)

  # ---- groups: sampler appearance order -> labels ----
  gl_codes <- as.integer(meta$group_levels)
  labels <- if (!is.null(des$re_group_names)) des$re_group_names[gl_codes] else as.character(gl_codes)
  if (anyNA(labels)) stop("group codes in the posterior do not map onto the design's re_group_names")

  # ---- recipe: what newdata must carry and how the design columns are formed ----
  Xn <- colnames(des$X_mat)
  slag_cols <- des$focal_cov_cols %||% grep("^focal_", Xn, value = TRUE)
  tlag_cols <- grep("^prev_", Xn, value = TRUE)
  nodata_col <- grep("NODATA$", slag_cols, value = TRUE)
  slag_classes <- sub("^focal_", "", setdiff(slag_cols, nodata_col))
  input_cols <- setdiff(Xn, c("intercept", slag_cols, tlag_cols))
  log1p_cols <- grep("^log1p_", input_cols, value = TRUE)
  design_cols <- Xn
  mdl_names <- if (!is.null(mdef)) mdef$names else character(0)
  if (!identical(cov_names, c(design_cols, mdl_names)))
    stop("fitted covariates are not design columns + Mundlak columns in order; refusing to guess the mapping")
  blocks <- if (exists("detect_constant_sum_blocks")) detect_constant_sum_blocks(des$X_mat) else list()
  blocks <- lapply(blocks, function(ix) Xn[ix])
  yrs <- des$input_provenance$years

  obj <- list(
    classes = cat_names, baseline = rc$data$baseline,
    cov_names = cov_names, design_cols = design_cols, input_cols = input_cols,
    transforms = list(log1p = setNames(log1p_cols, sub("^log1p_", "", log1p_cols))),
    const_sum_blocks = blocks,
    nbhd_lag = list(kind = if (length(yrs$y_lag_years) && length(yrs$model_years) &&
                                 all(as.numeric(yrs$y_lag_years) < as.numeric(yrs$model_years))) "stlag" else "slag",
                    cols = setdiff(slag_cols, nodata_col), classes = slag_classes,
                    # lag classes that are NOT model outcomes (e.g. BIOCLIMA's Waterbodies_*/Wetlands_natural,
                    # merged with other non-choice land into no_choice on the outcome side): never predicted, so a
                    # projected state cannot carry them. Static per-unit inputs, read from newdata (.gp_lag_state)
                    static_classes = setdiff(slag_classes, cat_names),
                    nodata_col = if (length(nodata_col)) nodata_col else NULL,
                    res_m = (des$pixel_res_km %||% NA) * 1000, coord = c("X", "Y"), complete_only = TRUE),
    tlag = list(cols = tlag_cols, classes = sub("^prev_", "", tlag_cols)),
    mundlak = if (is.null(mdef)) NULL else mdef[c("names", "mean_cols", "re_cols", "center", "scale",
                                                  "xbar", "group_levels")],
    groups = list(col = des$re_group_col %||% rc$data$group_col, sliced = isTRUE(des$re_group_sliced),
                  levels = labels, codes = gl_codes),
    re = list(cols = re_names, rows = match(re_names, cov_names)),
    draws = list(pooled = pooled, re_dev = dev, source = do.call(rbind, src)),
    provenance = list(run_dir = normalizePath(run_dir, mustWork = FALSE), posterior_dir = posterior_dir,
                      design = if (is.character(design)) design else rc$design,
                      chains_found = found, chains_used = chains, chains_excluded = exclude_chains,
                      draws_kept = dim(pooled)[3], mcmc = rc$mcmc, built = Sys.time(),
                      design_provenance = des$input_provenance$gamble_core,
                      # the fit's lag (e.g. 2010 land use for a 2018 outcome). A projection step of a
                      # different length uses the previous step's state as is (user decision 2026-11-29).
                      lag = list(model_years = yrs$model_years, y_lag_years = yrs$y_lag_years)))
  # the mundlak def's stored group_levels are the SAMPLER's integer codes; key them by label too
  if (!is.null(obj$mundlak)) obj$mundlak$group_labels <- des$re_group_names[as.integer(obj$mundlak$group_levels)]
  class(obj) <- "gamble_predictor"
  if (verbose) print(obj)
  obj
}

print.gamble_predictor <- function(x, ...) {
  cat(sprintf("gamble_predictor: %d classes, %d coefficients (%d design + %d Mundlak), %d groups (%s), %d draws from chain(s) %s%s\n",
              length(x$classes), length(x$cov_names), length(x$design_cols), length(x$mundlak$names),
              length(x$groups$levels), x$groups$col, dim(x$draws$pooled)[3],
              paste(x$provenance$chains_used, collapse = ","),
              if (length(x$provenance$chains_excluded)) sprintf(" (excluded %s)", paste(x$provenance$chains_excluded, collapse = ",")) else ""))
  cat(sprintf("  inputs: %d covariates (%d log1p), %d const-sum block(s); %s over %d classes; tlag %s; RE on %s\n",
              length(x$input_cols), length(x$transforms$log1p), length(x$const_sum_blocks),
              x$nbhd_lag$kind, length(x$nbhd_lag$classes), if (length(x$tlag$cols)) "yes" else "none",
              paste(x$re$cols, collapse = ", ")))
  invisible(x)
}

pred_draw_ids <- function(pred) seq_len(dim(pred$draws$pooled)[3])

# ---- design assembly ---------------------------------------------------------------------------------
.gp_group_key <- function(pred, newdata) {
  col <- pred$groups$col
  if (!col %in% names(newdata)) stop(sprintf("newdata has no group key column '%s'", col))
  g <- as.character(newdata[[col]])
  if (isTRUE(pred$groups$sliced)) g <- substr(g, 1, 2)
  g
}

.gp_shares <- function(A, classes, what) {
  A <- as.data.frame(A)
  miss <- setdiff(classes, names(A))
  if (length(miss)) stop(sprintf("%s lacks class column(s): %s", what, paste(miss, collapse = ", ")))
  M <- as.matrix(A[, classes, drop = FALSE]); M[!is.finite(M)] <- 0
  rs <- rowSums(M)
  M / ifelse(rs > 0, rs, 1)                                       # all-zero rows stay 0, as in the design build
}

# The lag-year state over `classes`. Modelled classes come from y_lag_state. STATIC lag classes (lag classes
# that are not model outcomes, so a projected state never carries them) come from y_lag_state if present,
# else from newdata, as shares in [0, 1]. Objects built before static_classes existed derive them here.
.gp_lag_state <- function(pred, newdata, y_lag_state, classes) {
  A <- as.data.frame(y_lag_state)
  static <- pred$nbhd_lag$static_classes %||% setdiff(pred$nbhd_lag$classes, pred$classes)
  for (cl in intersect(intersect(setdiff(classes, names(A)), static), names(newdata))) {
    v <- as.numeric(newdata[[cl]])
    if (any(v > 1 + 1e-9, na.rm = TRUE))
      stop(sprintf("static lag class '%s' in newdata must be a share in [0, 1] (max %.3g; the design's X_full stores percent: divide by 100)",
                   cl, max(v, na.rm = TRUE)))
    A[[cl]] <- v
  }
  miss <- setdiff(classes, names(A))
  if (length(miss)) {
    st <- intersect(miss, static)
    stop(sprintf("y_lag_state lacks class column(s): %s%s", paste(miss, collapse = ", "),
                 if (length(st)) sprintf(". Not model outcomes (static): %s; give them as share columns in newdata or y_lag_state",
                                         paste(st, collapse = ", ")) else ""))
  }
  A
}

# The neighbourhood lag (slag/stlag) and temporal lag (tlag) columns from the lag-year land-use state.
# SUB-UNITS: several newdata rows with the same lag-cell coordinates (fragments of one cell, e.g. 5 km units
# passed with the coordinates of their 10 km parent) are first combined into ONE cell composition, the
# queen-8 lag is taken over cells, and the result is broadcast to every sub-unit of the cell.
#   weights = NULL     : unweighted mean of the sub-units' shares -- the rule the fitted design used
#                        (drivers/run_lu_pixel_model.R: per-fragment shares, spatial_lag_composition(agg = "mean"))
#   weights = <vector> : one non-negative weight per newdata row (e.g. sub-unit area in km2), or the name of
#                        a newdata column holding them -> weighted mean (agg = "wmean"), the cell's true
#                        composition when the weights are areas. Only the neighbourhood lag uses them; the
#                        temporal lag (tlag) is the unit's own state.
lag_columns <- function(pred, newdata, y_lag_state, weights = NULL) {
  sl <- pred$nbhd_lag
  if (nrow(y_lag_state) != nrow(newdata)) stop("y_lag_state must have one row per newdata row")
  if (!is.null(weights)) {
    if (is.character(weights) && length(weights) == 1) {
      if (!weights %in% names(newdata)) stop(sprintf("weights: newdata has no column '%s'", weights))
      weights <- newdata[[weights]]
    }
    if (!is.numeric(weights) || length(weights) != nrow(newdata))
      stop(sprintf("weights must be one number per newdata row (%d), or a newdata column name; got %d value(s)",
                   nrow(newdata), length(weights)))
    if (any(!is.finite(weights) | weights < 0)) stop("weights must be finite and >= 0")
  }
  y_lag_state <- .gp_lag_state(pred, newdata, y_lag_state, unique(c(sl$classes, pred$tlag$classes)))
  co <- sl$coord
  if (!all(co %in% names(newdata))) stop("newdata needs the coordinates ", paste(co, collapse = ", "), " to build the spatial lag")
  if (!is.finite(sl$res_m)) stop("the predictor has no grid resolution (design pixel_res_km missing)")
  out <- list()
  if (length(sl$classes)) {
    S <- .gp_shares(y_lag_state, sl$classes, "y_lag_state")
    dt <- data.table(X = newdata[[co[1]]], Y = newdata[[co[2]]], S)
    setnames(dt, c("X", "Y"), co)
    lag <- if (is.null(weights))
      spatial_lag_composition(dt, sl$classes, coord = co, slice = ".slice", res = sl$res_m,
                              complete_only = sl$complete_only, prefix = "focal_")
    else {
      dt[, .gp_w := as.numeric(weights)]
      spatial_lag_composition(dt, sl$classes, coord = co, slice = ".slice", res = sl$res_m,
                              complete_only = sl$complete_only, agg = "wmean", wcol = ".gp_w", prefix = "focal_")
    }
    key <- data.table(.row = seq_len(nrow(dt)), X = round(dt[[co[1]]]), Y = round(dt[[co[2]]]))
    lag[, `:=`(X = round(get(co[1])), Y = round(get(co[2])))]
    m <- merge(key, lag[, c("X", "Y", sl$cols), with = FALSE], by = c("X", "Y"), all.x = TRUE, sort = FALSE)
    setorder(m, .row)
    L <- as.matrix(m[, sl$cols, with = FALSE]); L[is.na(L)] <- 0
    if (!is.null(sl$nodata_col)) L <- cbind(L, pmax(0, 1 - rowSums(L)))
    colnames(L) <- c(sl$cols, sl$nodata_col)
    out$nbhd <- L
  }
  tl <- pred$tlag
  if (length(tl$cols)) {
    out$tlag <- .gp_shares(y_lag_state, tl$classes, "y_lag_state")
    colnames(out$tlag) <- tl$cols
  }
  out
}

# Dynamic Mundlak group means from a (full-domain) unit table: G x mean_cols, rows named by group label.
mundlak_group_means <- function(pred, newdata, y_lag_state = NULL, lag_weights = NULL) {
  if (is.null(pred$mundlak)) return(NULL)
  Xd <- .gp_design_cols(pred, newdata, y_lag_state, lag_weights)
  g <- .gp_group_key(pred, newdata)
  mc <- pred$mundlak$mean_cols
  M <- vapply(mc, function(nm) tapply(Xd[, nm], g, mean), numeric(length(unique(g))))
  M <- matrix(M, ncol = length(mc), dimnames = list(sort(unique(g)), mc))
  M
}

# design columns (before Mundlak) in the fitted order
.gp_design_cols <- function(pred, newdata, y_lag_state = NULL, lag_weights = NULL) {
  nd <- as.data.frame(newdata)
  n <- nrow(nd)
  # log1p transforms: accept the transformed column, else build it from the raw one
  for (raw in names(pred$transforms$log1p)) {
    tc <- pred$transforms$log1p[[raw]]
    if (!tc %in% names(nd)) {
      if (!raw %in% names(nd)) stop(sprintf("newdata needs '%s' (or the raw '%s')", tc, raw))
      if (any(nd[[raw]] < -1, na.rm = TRUE)) stop(sprintf("'%s' has values below -1; log1p undefined", raw))
      nd[[tc]] <- log1p(nd[[raw]])
    }
  }
  if (!is.null(lag_weights) && is.null(y_lag_state))
    stop("lag_weights only apply when the lag is built from y_lag_state; precomputed lag columns are used as given")
  lagc <- if (!is.null(y_lag_state)) lag_columns(pred, nd, y_lag_state, weights = lag_weights) else list()
  if (!is.null(lagc$nbhd)) for (j in colnames(lagc$nbhd)) nd[[j]] <- lagc$nbhd[, j]
  if (!is.null(lagc$tlag)) for (j in colnames(lagc$tlag)) nd[[j]] <- lagc$tlag[, j]
  # precomputed lag columns under the new names: slag_/stlag_<class> -> focal_<class>, tlag_ -> prev_
  for (j in c(pred$nbhd_lag$cols, pred$nbhd_lag$nodata_col)) if (!j %in% names(nd)) {
    al <- intersect(paste0(c("slag_", "stlag_"), sub("^focal_", "", j)), names(nd))
    if (length(al)) nd[[j]] <- nd[[al[1]]]
  }
  for (j in pred$tlag$cols) if (!j %in% names(nd)) {
    al <- sub("^prev_", "tlag_", j); if (al %in% names(nd)) nd[[j]] <- nd[[al]]
  }
  nd$intercept <- 1
  miss <- setdiff(pred$design_cols, names(nd))
  if (length(miss)) stop(sprintf("newdata lacks %d design column(s): %s%s", length(miss),
                                 paste(head(miss, 8), collapse = ", "),
                                 if (any(miss %in% c(pred$nbhd_lag$cols, pred$nbhd_lag$nodata_col, pred$tlag$cols)))
                                   " -- pass y_lag_state to build the land-use lags" else ""))
  X <- as.matrix(nd[, pred$design_cols, drop = FALSE]); storage.mode(X) <- "double"
  X[!is.finite(X)] <- 0                                            # as run_flat_fit.R treats the design
  X
}

.gp_check_blocks <- function(pred, X, tol = 0.01, max_frac = 0.02) {
  for (b in names(pred$const_sum_blocks)) {
    cols <- intersect(pred$const_sum_blocks[[b]], colnames(X))
    if (length(cols) < 2) next
    rs <- rowSums(X[, cols, drop = FALSE]); valid <- rs > 1e-4
    bad <- mean(abs(rs[valid] - 1) > tol)
    if (is.finite(bad) && bad > max_frac)
      warning(sprintf("const-sum block %s: %.1f%% of non-empty rows do not sum to 1 (pass the FULL block of shares)",
                      b, 100 * bad), call. = FALSE)
  }
}

# The full fitted design for newdata (design columns + Mundlak columns, in coefficient order).
gamble_design <- function(pred, newdata, y_lag_state = NULL, mundlak = c("dynamic", "fit"),
                          mundlak_means = NULL, lag_weights = NULL) {
  mundlak <- match.arg(mundlak)
  X <- .gp_design_cols(pred, newdata, y_lag_state, lag_weights)
  .gp_check_blocks(pred, X)
  g <- .gp_group_key(pred, newdata)
  md <- pred$mundlak
  if (!is.null(md)) {
    if (mundlak == "fit" && is.null(mundlak_means)) {
      xb <- md$xbar; rownames(xb) <- md$group_labels
      unseen <- setdiff(unique(g), rownames(xb))
      if (length(unseen)) {                                        # transport case: their own means
        xn <- vapply(md$mean_cols, function(nm) tapply(X[, nm], g, mean)[unseen], numeric(length(unseen)))
        xb <- rbind(xb, matrix(xn, nrow = length(unseen), dimnames = list(unseen, md$mean_cols)))
      }
    } else {
      xb <- mundlak_means %||% {
        M <- vapply(md$mean_cols, function(nm) tapply(X[, nm], g, mean), numeric(length(unique(g))))
        matrix(M, ncol = length(md$mean_cols), dimnames = list(sort(unique(g)), md$mean_cols))
      }
      miss <- setdiff(unique(g), rownames(xb))
      if (length(miss)) stop("mundlak_means lacks group(s): ", paste(head(miss, 8), collapse = ", "))
    }
    xs <- sweep(sweep(xb[, md$mean_cols, drop = FALSE], 2, md$center, "-"), 2, pmax(md$scale, 1e-12), "/")
    gi <- match(g, rownames(xs))
    A <- matrix(0, nrow(X), length(md$names), dimnames = list(NULL, md$names)); j <- 0L
    for (rcn in md$re_cols) {
      base <- if (identical(rcn, "intercept")) rep(1, nrow(X)) else X[, rcn]
      for (m in seq_along(md$mean_cols)) { j <- j + 1L; A[, j] <- base * xs[gi, m] }
    }
    X <- cbind(X, A)
  }
  stopifnot(identical(colnames(X), pred$cov_names))
  list(X = X, group = g)
}

# ---- coefficients ------------------------------------------------------------------------------------
# k x J x (G+1): group coefficient matrices, the last slice is pooled (for unseen groups).
# from (class index): ROTATE first -- every draw's coefficients become beta[, to] - beta[, from], and the
# summary is taken over those differences, as rotate_draws() builds beta_rotated (the median of a
# difference is not the difference of medians).
.gp_coefs <- function(pred, draw = NULL, stat = "mean", from = NULL) {
  P <- pred$draws$pooled; Dv <- pred$draws$re_dev; rr <- pred$re$rows
  if (!is.null(from)) {
    P  <- sweep(P,  c(1, 3),    P[, from, , drop = TRUE], "-")
    Dv <- sweep(Dv, c(1, 3, 4), Dv[, from, , , drop = FALSE][, 1, , , drop = TRUE] |> array(dim(Dv)[c(1, 3, 4)]), "-")
  }
  k <- dim(P)[1]; J <- dim(P)[2]; G <- dim(Dv)[3]
  summ <- function(A, along) {
    if (identical(stat, "mean"))   return(apply(A, seq_len(length(dim(A)) - 1), mean))
    if (identical(stat, "median")) return(apply(A, seq_len(length(dim(A)) - 1), stats::median))
    if (is.numeric(stat) && length(stat) == 1 && stat > 0 && stat < 1)
      return(apply(A, seq_len(length(dim(A)) - 1), stats::quantile, probs = stat, names = FALSE))
    stop("stat must be 'mean', 'median' or a single probability in (0, 1)")
  }
  B <- array(0, c(k, J, G + 1))
  if (!is.null(draw)) {
    if (!is.numeric(draw) || length(draw) != 1 || draw < 1 || draw > dim(P)[3]) stop("draw must be one index in pred_draw_ids(pred)")
    Pd <- P[, , draw]
    for (gg in seq_len(G)) { Bg <- Pd; Bg[rr, ] <- Bg[rr, ] + Dv[, , gg, draw]; B[, , gg] <- Bg }
    B[, , G + 1] <- Pd
  } else {
    Ps <- summ(P)
    for (gg in seq_len(G)) {
      Bg <- Ps
      Bg[rr, ] <- summ(P[rr, , , drop = FALSE] + Dv[, , gg, , drop = FALSE][, , 1, , drop = TRUE])
      B[, , gg] <- Bg
    }
    B[, , G + 1] <- Ps
  }
  B
}

.gp_load_cpp <- function() {
  if (exists("gp_draws_summary_cpp", mode = "function")) return(invisible())
  f <- Sys.getenv("GAMBLE_PREDICTOR_CPP", "codes/gamble_predictor.cpp")
  if (!file.exists(f)) stop("cannot find ", f, " (set GAMBLE_PREDICTOR_CPP or run from the repo root)")
  Rcpp::sourceCpp(f, env = globalenv())
}

.gp_softmax <- function(U) { U <- U - apply(U, 1, max); E <- exp(U); E / rowSums(E) }

.gp_eta <- function(X, gi, B) {
  U <- matrix(0, nrow(X), dim(B)[2])
  for (s in unique(gi)) { r <- which(gi == s); U[r, ] <- X[r, , drop = FALSE] %*% B[, , s] }
  U
}

# ---- predict -----------------------------------------------------------------------------------------
predict.gamble_predictor <- function(object, newdata, y_lag_state = NULL, draw = NULL, stat = "mean",
                                     output = c("prob", "utility"), probs = NULL, from_class = NULL,
                                     mundlak = c("dynamic", "fit"), mundlak_means = NULL,
                                     unseen = c("pooled", "error"), lag_weights = NULL, ...) {
  output <- match.arg(output); unseen <- match.arg(unseen); mundlak <- match.arg(mundlak)
  # from_class: utilities relative to the unit's CURRENT class (that class = 0), the transition gauge
  # cascade-core's solver works in (one call per from-class). Shares do not depend on it.
  from <- NULL
  if (!is.null(from_class)) {
    if (output != "utility") stop("from_class rotates UTILITIES; shares are invariant to it (use output = 'utility')")
    from <- if (is.numeric(from_class)) as.integer(from_class) else match(from_class, object$classes)
    if (length(from) != 1 || is.na(from) || from < 1 || from > length(object$classes))
      stop("from_class must be one of: ", paste(object$classes, collapse = ", "))
  }
  des <- gamble_design(object, newdata, y_lag_state, mundlak = mundlak, mundlak_means = mundlak_means,
                       lag_weights = lag_weights)
  G <- length(object$groups$levels)
  gi <- match(des$group, object$groups$levels)
  if (anyNA(gi)) {
    if (unseen == "error") stop("unseen group(s): ", paste(head(unique(des$group[is.na(gi)]), 8), collapse = ", "))
    gi[is.na(gi)] <- G + 1L                                        # pooled coefficients
  }
  fin <- function(U) { if (output == "prob") U <- .gp_softmax(U); dimnames(U) <- list(NULL, object$classes); U }

  if (is.null(draw) || is.numeric(draw)) return(fin(.gp_eta(des$X, gi, .gp_coefs(object, draw, stat, from))))
  if (!identical(draw, "all")) stop("draw must be NULL, one index, or 'all'")

  ids <- pred_draw_ids(object); n <- nrow(des$X); J <- length(object$classes)
  if (is.null(probs)) {                                            # full array: n x J x D
    A <- array(0, c(n, J, length(ids)), dimnames = list(NULL, object$classes, NULL))
    for (d in ids) A[, , d] <- fin(.gp_eta(des$X, gi, .gp_coefs(object, d, from = from)))
    return(A)
  }
  # summaries across draws: C++ kernel (codes/gamble_predictor.cpp), row chunks per group, so the
  # n x J x D array never exists; quantiles are R's type 7
  if (!is.numeric(probs) || any(probs <= 0 | probs >= 1)) stop("probs must be probabilities in (0, 1)")
  .gp_load_cpp()
  Dv <- object$draws$re_dev
  res <- gp_draws_summary_cpp(des$X, as.integer(gi), object$draws$pooled, as.vector(Dv), dim(Dv),
                              as.integer(object$re$rows), as.integer(ids), as.numeric(probs),
                              softmax = identical(output, "prob"), from1 = if (is.null(from)) 0L else from)
  mean_ <- res$mean; Q <- res$quantiles
  dimnames(mean_) <- list(NULL, object$classes)
  dimnames(Q) <- list(NULL, object$classes, sprintf("q%g", 100 * probs))
  list(mean = mean_, quantiles = Q, draws = length(ids), output = output)
}
