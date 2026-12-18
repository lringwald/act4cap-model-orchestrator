#!/usr/bin/env Rscript
# =============================================================================
# build_predictor_crosswalks_legend.R -- crosswalks for pipelines whose downscaling legend IS the fit's legend column
# =============================================================================
#   Rscript scripts/gamble_core/build_predictor_crosswalks_legend.R <out_dir> <predictor.rds> <design.rds> \
#           <thematic_mapping.csv> <legend_col> <start_map (processed_ds_start_map .qs)> <targets (LUC_targets_full .qs)> \
#           <class_map_overrides.csv> [<input_space_dir>]
#
# For pipelines such as BIOCLIMA3_CAPRI, whose downscaling classes are the values of one legend column
# (BIOCLIMA3_CAPRI) of the LUM legend the predictor was fitted with. (LAMASUS_GLOBIOM, with composite GLOBIOM classes and
# donor rules, uses build_predictor_crosswalks.R.)
#
# Writes, into <out_dir>:
#   class_map.csv   downscaling class (column globiom_class, the adapter's name for it) -> predictor_class (UTILITY side)
#                   and lag_class (STATE side: which spatial-lag class its area counts as). Rules (method):
#                     legend            the class is a fitted class of the predictor: itself on both sides
#                     fit_no_choice     the class is a static lag class of the predictor (a lag class that is not a
#                                       model outcome: the fit folded it into the outcome "no_choice"): utility
#                                       no_choice, lag itself. Checked against the design: the fit's no_choice share
#                                       per unit vs the static classes' share (correlation reported)
#                     nodata            NODATA: no members
#                     outside_model     <primary>_other classes of zones kept outside the model (exogenous): no
#                                       members on either side (never a transition class; left out of the lag)
#                     override          a reviewed decision from <class_map_overrides.csv> (columns class,
#                                       predictor_class, lag_class, status, reason; empty = none)
#                     unresolved        none of the above: the build stops
#   re_groups.csv   Ns_reg -> group label. The predictor's group column is cut by the predictor itself
#                   (groups$sliced): the label is the region's own group-column value (Ns_reg = CAPRI_NUTS), and
#                   in_fit = its sliced value is a fitted group. With an input space, each region's units' `group`
#                   (the fit's group column per 1 km row, sliced, majority) must equal the sliced label.
#   provenance.json SHA-256 of every input, code commit, counts. prepare_gamble_predictor_prior() refuses crosswalks
#                   whose provenance does not match the configured predictor, design and legend.
# =============================================================================
suppressMessages(library(data.table))
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
a <- commandArgs(TRUE)
if (length(a) < 8) stop("usage: see header")
out_dir <- a[1]; pred_f <- a[2]; des_f <- a[3]; th_f <- a[4]; lcol <- a[5]; sm_f <- a[6]; tg_f <- a[7]; ov_f <- a[8]
is_dir <- if (length(a) >= 9) a[9] else ""
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

pred <- readRDS(pred_f); des <- readRDS(des_f)
if (!identical(colnames(des$X_mat), pred$design_cols)) stop("design and predictor do not match (design columns)")
th <- fread(th_f)
if (!lcol %in% names(th)) stop(th_f, " has no legend column ", lcol)
th_sha <- gp_sha256_file(th_f)
# The legend may be newer than the fit's (project decision: the newest vintage, as the start map). The fit's legend
# is found next to it by its SHA-256 (design input_provenance); every LUM code whose <legend_col> class differs is
# recorded in provenance.json (legend_vs_fit). A fit legend that cannot be found stops.
des_leg <- des$input_provenance$legend_table$sha256
legend_vs_fit <- list(same_as_fit = identical(des_leg, th_sha), fit_legend_sha256 = des_leg)
if (!is.null(des_leg) && !identical(des_leg, th_sha)) {
  cands <- list.files(dirname(th_f), pattern = "thematic_mapping.*[.]csv$", full.names = TRUE)
  hit <- cands[vapply(cands, function(f) identical(gp_sha256_file(f), des_leg), logical(1))]
  if (!length(hit)) stop("the fit's legend (SHA ", des_leg, ") is not in ", dirname(th_f), ": cannot compare the legend vintages")
  fl <- fread(hit[1])
  if (!lcol %in% names(fl)) stop("fit legend ", hit[1], " has no column ", lcol)
  dd <- merge(fl[, .(LUM_Code, fit = trimws(get(lcol)))], th[, .(LUM_Code, LUM_label = get(names(th)[2]), run = trimws(get(lcol)))],
              by = "LUM_Code", all = TRUE)
  dd[fit == "", fit := NA_character_][run == "", run := NA_character_]
  dd <- dd[is.na(fit) != is.na(run) | (!is.na(fit) & !is.na(run) & fit != run)]
  legend_vs_fit <- c(legend_vs_fit, list(fit_legend = hit[1], codes_differing = nrow(dd), differences = dd))
  message(sprintf(">>> legend %s is not the fit's (%s): %d LUM code(s) with another %s class -- recorded in provenance.json",
                  basename(th_f), basename(hit[1]), nrow(dd), lcol))
  if (nrow(dd)) print(dd)
}
sm <- as.data.table(qs2::qs_read(sm_f)); tg <- as.data.table(qs2::qs_read(tg_f))
ccol <- intersect(c("BIOCLIMA_class", "lu_class", "from_class"), names(sm))[1]
if (is.na(ccol)) stop("start map: no class column")
sm_classes <- unique(as.character(sm[[ccol]]))
legend_vals <- sort(unique(na.omit(trimws(th[[lcol]]))))
legend_vals <- legend_vals[nzchar(legend_vals)]
# every legend class the predictor knows (fitted or static lag class) is mapped, also when this start map and these
# targets have none of it (e.g. a class the harmonization emptied), so later targets cannot meet an unmapped class
classes <- sort(unique(c(sm_classes, tg$from_class, tg$to_class,
                         intersect(legend_vals, c(pred$classes, pred$nbhd_lag$classes)))))

# ---- class map ----
static_cl <- pred$nbhd_lag$static_classes %||% setdiff(pred$nbhd_lag$classes, pred$classes)
if (length(static_cl) && !"no_choice" %in% pred$classes) stop("predictor has static lag classes but no no_choice outcome")
ov <- if (file.exists(ov_f)) fread(ov_f, na.strings = c("", "NA")) else data.table()
if (nrow(ov)) {
  need <- c("class", "predictor_class", "lag_class", "status", "reason")
  if (!all(need %in% names(ov))) stop(ov_f, " needs columns ", paste(need, collapse = ", "))
  bad <- c(setdiff(na.omit(ov$predictor_class), pred$classes), setdiff(na.omit(ov$lag_class), pred$nbhd_lag$classes))
  if (length(bad)) stop("overrides name classes the predictor does not have: ", paste(unique(bad), collapse = ", "))
  if (anyDuplicated(ov$class)) stop("overrides: a class listed twice")
  unused <- setdiff(ov$class, classes)
  if (length(unused)) stop("override rows for classes not in this start map / targets: ", paste(unused, collapse = ", "))
}
rows <- lapply(classes, function(k) {
  if (nrow(ov) && k %in% ov$class) { o <- ov[class == k]
    return(data.table(globiom_class = k, predictor_class = o$predictor_class, lag_class = o$lag_class, method = "override",
                      via = sprintf("%s: %s", o$status, o$reason))) }
  if (k %in% pred$classes)
    return(data.table(globiom_class = k, predictor_class = k, lag_class = if (k %in% pred$nbhd_lag$classes) k else NA_character_,
                      method = "legend", via = lcol))
  if (k %in% static_cl)
    return(data.table(globiom_class = k, predictor_class = "no_choice", lag_class = k, method = "fit_no_choice",
                      via = "static lag class; outcome folded into no_choice in the fit"))
  if (k == "NODATA") return(data.table(globiom_class = k, predictor_class = NA_character_, lag_class = NA_character_,
                                       method = "nodata", via = NA_character_))
  if (grepl("_other$", k) && !k %in% legend_vals)
    return(data.table(globiom_class = k, predictor_class = NA_character_, lag_class = NA_character_,
                      method = "outside_model", via = "exogenous <primary>_other class (no targets, not in the lag)"))
  data.table(globiom_class = k, predictor_class = NA_character_, lag_class = NA_character_, method = "unresolved",
             via = if (k %in% legend_vals) "legend class without a fitted class" else "not a legend class")
})
cm <- rbindlist(rows)
if (any(cm$method == "unresolved"))
  stop("classes without a rule (add a reviewed row to ", ov_f, "):\n", paste(capture.output(print(cm[method == "unresolved"])), collapse = "\n"))
tg_cl <- unique(c(tg$from_class, tg$to_class))
if (cm[globiom_class %in% tg_cl, any(is.na(predictor_class))])
  stop("target classes without a predictor class: ", paste(cm[globiom_class %in% tg_cl & is.na(predictor_class), globiom_class], collapse = ", "))
cm[, n_members := sum(!is.na(predictor_class)), by = globiom_class]
cm[, in_targets := globiom_class %in% tg_cl]
cm[, area_start_map_km2 := sm[, .(a = sum(area_km2)), by = .(k = as.character(get(ccol)))][.(cm$globiom_class), on = "k"]$a]
# fitted classes absent from this run (their probability mass is still in the predictor's softmax)
miss_fit <- setdiff(pred$classes, c(cm$predictor_class, "no_choice"))
fwrite(cm, file.path(out_dir, "class_map.csv"))

# check of the no_choice fold on the design: outcome no_choice share vs static lag classes' share (X_full, percent)
fold_check <- NULL
xf <- as.data.table(des$X_full)
if (length(static_cl) && all(static_cl %in% names(xf))) {
  st <- rowSums(as.matrix(xf[, ..static_cl])) / 100
  nc <- des$Y_pixel[, "no_choice"] / pmax(rowSums(des$Y_pixel), 1e-12)
  fold_check <- list(units = length(st), cor = cor(st, nc), mean_static_share = mean(st), mean_no_choice_share = mean(nc),
                     note = "static shares are the lag-year (X_full) state, no_choice the outcome-year share: close, not identical")
}

# ---- RE groups ----
gcol <- pred$groups$col; sliced <- isTRUE(pred$groups$sliced)
rg <- unique(sm[, .(Ns_reg = as.character(Ns_reg))])
rg[, `:=`(group_label = Ns_reg, label_source = paste0("Ns_reg = ", gcol))]
rg[, sliced_label := if (sliced) substr(group_label, 1, 2) else group_label]
rg[, in_fit := sliced_label %in% pred$groups$levels]
units_n <- sm[, .(units_total = uniqueN(ns)), by = .(Ns_reg = as.character(Ns_reg))]
rg <- merge(rg, units_n, by = "Ns_reg")
is_check <- NULL
if (nzchar(is_dir)) {
  isd <- as.data.table(arrow::read_parquet(file.path(is_dir, "input_space.parquet"), col_select = c("ns", "group")))
  j <- merge(unique(sm[, .(ns = as.character(ns), Ns_reg = as.character(Ns_reg))]), isd, by = "ns", all.x = TRUE)
  j <- merge(j, rg[, .(Ns_reg, sliced_label)], by = "Ns_reg")
  is_check <- list(units = nrow(j), units_without_input_space = j[is.na(group), .N],
                   units_group_mismatch = j[!is.na(group) & group != sliced_label, .N],
                   regions_with_mismatch = j[!is.na(group) & group != sliced_label, unique(Ns_reg)])
  # A unit's own group wins over the region label (build_predictor_units(): input-space `group`), e.g. AGMIP units
  # <cell>_BEL / <cell>_LUX in the merged region BLX. A mismatch is recorded; it stops only when the unit's group is
  # not a fitted group (it would then need the region's pooled opt-in, which the region label cannot give it).
  mm_groups <- j[!is.na(group) & group != sliced_label, unique(group)]
  is_check$mismatch_groups <- mm_groups
  bad_mm <- setdiff(mm_groups, pred$groups$levels)
  if (length(bad_mm)) stop("input-space groups that differ from their region label and are not fitted groups: ", paste(bad_mm, collapse = ", "))
  if (is_check$units_group_mismatch > 0)
    message(sprintf(">>> %d units take their own fitted group instead of the region label (regions %s; groups %s)",
                    is_check$units_group_mismatch, paste(is_check$regions_with_mismatch, collapse = ", "), paste(mm_groups, collapse = ", ")))
}
setorder(rg, Ns_reg)
fwrite(rg[, .(Ns_reg, group_label, label_source, sliced_label, in_fit, units_total)], file.path(out_dir, "re_groups.csv"))

git1 <- function(...) tryCatch(system(paste("git", ...), intern = TRUE), error = function(e) NA_character_)
prov <- list(
  built = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
  builder = "scripts/gamble_core/build_predictor_crosswalks_legend.R",
  code_commit = git1("rev-parse HEAD"), code_dirty = length(git1("-c filter.lfs.process= -c filter.lfs.required=false status --porcelain --untracked-files=no")) > 0,
  legend_col = lcol,
  inputs = list(
    predictor = list(path = pred_f, sha256 = gp_sha256_file(pred_f)),
    design = list(path = des_f, sha256 = gp_sha256_file(des_f)),
    thematic_mapping = list(path = th_f, sha256 = th_sha),
    start_map = list(path = sm_f, sha256 = gp_sha256_file(sm_f)),
    targets = list(path = tg_f, sha256 = gp_sha256_file(tg_f)),
    class_map_overrides = list(path = ov_f, sha256 = if (file.exists(ov_f)) gp_sha256_file(ov_f) else NA, rules = nrow(ov)),
    input_space = if (nzchar(is_dir)) list(dir = is_dir, sha256 = gp_sha256_file(file.path(is_dir, "input_space.parquet"))) else NULL),
  legend_vs_fit = legend_vs_fit,
  no_choice_fold_check = fold_check,
  fitted_classes_absent_from_run = miss_fit,
  groups = list(col = gcol, sliced = sliced, fitted_levels = pred$groups$levels,
                regions = nrow(rg), regions_in_fit = sum(rg$in_fit),
                countries_in_run = sort(unique(rg$sliced_label)),
                countries_in_fit_and_run = sort(intersect(unique(rg$sliced_label), pred$groups$levels)),
                fitted_countries_not_in_run = sort(setdiff(pred$groups$levels, rg$sliced_label)),
                run_countries_not_in_fit = sort(setdiff(unique(rg$sliced_label), pred$groups$levels)),
                input_space_check = is_check),
  counts = list(classes = length(classes), by_method = as.list(cm[, .(n = uniqueN(globiom_class)), by = method][, setNames(n, method)])))
writeLines(jsonlite::toJSON(prov, auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null"), file.path(out_dir, "provenance.json"))
cat("class map:\n"); print(cm)
cat("\nno_choice fold check:\n"); str(fold_check)
cat("\ngroups: ", sum(rg$in_fit), " of ", nrow(rg), " regions in a fitted group; countries in fit and run: ",
    length(prov$groups$countries_in_fit_and_run), " of ", length(pred$groups$levels), "\n", sep = "")
cat("run countries not in the fit: ", paste(prov$groups$run_countries_not_in_fit, collapse = ", "), "\n")
cat("fitted countries not in the run: ", paste(prov$groups$fitted_countries_not_in_run, collapse = ", "), "\n")
