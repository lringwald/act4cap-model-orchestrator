#!/usr/bin/env Rscript
# =============================================================================
# build_predictor_crosswalks.R -- versioned crosswalks between a gamble_predictor and a downscaling legend
# =============================================================================
#   Rscript scripts/gamble_core/build_predictor_crosswalks.R <out_dir> <predictor.rds> <design.rds> \
#           <thematic_mapping.csv> <start_map (processed_ds_start_map .qs)> <targets (LUC_targets_full .qs)> \
#           <token_equivalents, e.g. "HI,IR;other,unmanaged"> <class_map_overrides.csv>
#
# Writes, into <out_dir>:
#   re_groups.csv   Ns_reg -> fitted RE group label. Taken from the DESIGN's own per-unit labels
#                   (re_group_names[group_idx_vec] on row_ID = ns), never derived from the Ns_reg string.
#                   One label per region. Regions without any design unit take their own group-column value
#                   (GLOB_country) from the start map (label_source); in_fit = FALSE (no fitted group).
#   class_map.csv   GLOBIOM class -> predictor classes, with the rule that produced each row
#                   (build_predictor_class_map(); rows with method donor* are for review). The reviewed
#                   decisions in <class_map_overrides.csv> are applied last (method "override", via "rule <n>").
#   provenance.json SHA-256 of every input, the code commit, and counts. process_gamble_predictor.R refuses
#                   crosswalks whose provenance does not match the configured inputs.
# =============================================================================
suppressMessages(library(data.table))
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
a <- commandArgs(TRUE)
if (length(a) < 8) stop("usage: see header")
out_dir <- a[1]; pred_f <- a[2]; des_f <- a[3]; th_f <- a[4]; sm_f <- a[5]; tg_f <- a[6]
equiv <- lapply(strsplit(strsplit(a[7], ";", fixed = TRUE)[[1]], ",", fixed = TRUE), trimws)
ov_f <- a[8]
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

pred <- readRDS(pred_f); des <- readRDS(des_f)
sm <- as.data.table(qs2::qs_read(sm_f)); tg <- as.data.table(qs2::qs_read(tg_f))

# ---- RE groups per region, from the design's per-unit labels ----
du <- data.table(ns = des$row_ID, label = des$re_group_names[des$group_idx_vec])
dom <- unique(sm[, .(ns, Ns_reg = as.character(Ns_reg))])
if (anyDuplicated(dom$ns)) stop("start map: a unit in more than one Ns_reg")
j <- merge(dom, du, by = "ns", all.x = TRUE)
rg <- j[, .(units_total = .N, units_with_design = sum(!is.na(label)),
            labels = list(sort(unique(na.omit(label))))), by = Ns_reg]
rg[, n_labels := lengths(labels)]
if (any(rg$n_labels > 1)) stop("regions with units of several RE groups (per-row labels needed): ",
                               paste(rg[n_labels > 1, Ns_reg], collapse = ", "))
rg[, group_label := vapply(labels, function(x) if (length(x)) x else NA_character_, character(1))]
rg[, label_source := fifelse(is.na(group_label), NA_character_, "design")]
# Regions without any design unit (e.g. CyprusReg, MaltaReg): label = the region's own value of the group
# column (pred$groups$col, here GLOB_country) in the start map, so input-space units there form their own
# group (own Mundlak means, pooled coefficients when the region opts in). Never derived from the Ns_reg string.
gcol <- pred$groups$col
if (!gcol %in% names(sm)) stop("start map lacks the predictor's group column ", gcol)
sg <- sm[, .(sm_labels = list(sort(unique(na.omit(as.character(get(gcol))))))), by = .(Ns_reg = as.character(Ns_reg))]
rg <- merge(rg, sg, by = "Ns_reg", all.x = TRUE)
nolab <- rg[is.na(group_label)]
bad <- nolab[lengths(sm_labels) != 1, Ns_reg]
if (length(bad)) stop("regions without design units and not exactly one ", gcol, " in the start map: ", paste(bad, collapse = ", "))
rg[is.na(group_label), `:=`(group_label = vapply(sm_labels, `[`, character(1), 1), label_source = paste0("start_map_", gcol))]
clash <- rg[label_source != "design" & group_label %in% rg[label_source == "design", group_label], Ns_reg]
if (length(clash)) stop("start-map labels that equal a design group of another region: ", paste(clash, collapse = ", "))
rg[, in_fit := group_label %in% pred$groups$levels]
rg[, c("labels", "sm_labels") := NULL]
setorder(rg, Ns_reg)
fwrite(rg[, .(Ns_reg, group_label, label_source, in_fit, units_total, units_with_design)], file.path(out_dir, "re_groups.csv"))

# ---- class map over every class of the start map and the targets ----
sm[, cls := gsub("_$", "", gsub("_+", "_", paste(GLOB_lu_class, GLOB_CSYS, GLOB_CTYP, sep = "_")))]
classes <- sort(unique(c(sm$cls, tg$from_class, tg$to_class)))
th <- fread(th_f)
cm <- build_predictor_class_map(classes, pred$classes, th, equiv)
ov <- fread(ov_f)
cm <- apply_class_map_overrides(cm, ov, pred$classes)
if (cm[, any(is.na(predictor_class) & method != "nodata")]) stop("classes without predictor members: ",
  paste(cm[is.na(predictor_class) & method != "nodata", globiom_class], collapse = ", "))
cm[, in_targets := globiom_class %in% c(tg$from_class, tg$to_class)]
fwrite(cm, file.path(out_dir, "class_map.csv"))

prov <- list(
  built = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
  code_commit = tryCatch(system("git rev-parse HEAD", intern = TRUE), error = function(e) NA),
  token_equivalents = equiv,
  inputs = list(
    predictor = list(path = pred_f, sha256 = gp_sha256_file(pred_f)),
    design = list(path = des_f, sha256 = gp_sha256_file(des_f)),
    thematic_mapping = list(path = th_f, sha256 = gp_sha256_file(th_f)),
    start_map = list(path = sm_f, sha256 = gp_sha256_file(sm_f)),
    targets = list(path = tg_f, sha256 = gp_sha256_file(tg_f)),
    class_map_overrides = list(path = ov_f, sha256 = gp_sha256_file(ov_f), rules = nrow(ov))),
  counts = list(regions = nrow(rg), regions_without_fitted_group = sum(!rg$in_fit),
                regions_labelled_from_start_map = sum(rg$label_source != "design"),
                classes = length(classes), class_rows = nrow(cm),
                by_method = as.list(cm[, .(n = uniqueN(globiom_class)), by = method][, setNames(n, method)])))
writeLines(jsonlite::toJSON(prov, auto_unbox = TRUE, pretty = TRUE), file.path(out_dir, "provenance.json"))
cat("re_groups:\n"); print(rg)
cat("\nclass map by method:\n"); print(cm[, .(classes = uniqueN(globiom_class)), by = method])
cat("\nrows for review (not a direct crosswalk match):\n")
print(cm[!method %in% c("crosswalk", "crosswalk_prefix"), .(members = paste(predictor_class, collapse = "+")), by = .(globiom_class, method)], nrows = 200)
