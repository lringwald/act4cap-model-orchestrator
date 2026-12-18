# ---------------------------------------------------------------
# process_gamble_predictor.R -- prior step for prior_source = "gamble_predictor"
# ---------------------------------------------------------------
# Replaces process_prior_models.R (newest Xmat_FULL_* / beta files by name and mtime) for models whose
# config selects the GAMBLE prediction object. It does not write xmat or betas: the predictor is applied
# inside the solver (transition_utility_adapter). This step checks everything up front, before the
# downscaling starts, and records the provenance in the run manifest:
#   predictor path + SHA-256, chains, C.1 status (a "hard" status stops unless overridden; the override is
#   logged), vendored code commit + file hashes, design + crosswalk hashes, uncertainty mode, every unit
#   without a model utility (by region) and every region without a fitted group.
# process_lu_downscaling.R builds the same adapter again with prepare_gamble_predictor_prior().
# ---------------------------------------------------------------
require(data.table)
if (exists("cli_h2")) cli::cli_h2("GAMBLE predictor: checks and provenance") else message("GAMBLE predictor: checks and provenance")
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
if (!exists("resolve_grid_mapping_file", mode = "function")) source(file.path("scripts", "core", "grid_mapping.R"))

gp_run_domain <- function(cfg, downscale_resolution) {
  sm <- as.data.table(read_intermediate("processed_ds_start_map", downscale_resolution))
  tg <- as.data.table(read_intermediate("LUC_targets_full"))
  if (!is.null(cfg$country_filter)) {
    if ("GLOB_country" %in% names(sm)) {
      sm <- sm[GLOB_country %in% cfg$country_filter]; tg <- tg[GLOB_country %in% cfg$country_filter]
    } else {                                                          # region codes: the core's exact-or-prefix rule
      if (!exists(".filter_regions_by_country", mode = "function")) {   # the one definition, in process_lu_downscaling.R
        src <- readLines(file.path("scripts", "core", "process_lu_downscaling.R"))   # (that script runs the downscaling when sourced)
        i0 <- grep("^[.]filter_regions_by_country <- function", src)[1]
        i1 <- i0 + which(src[i0:length(src)] == "}")[1] - 1
        if (is.na(i0) || is.na(i1)) stop("could not locate .filter_regions_by_country in process_lu_downscaling.R")
        eval(parse(text = paste(src[i0:i1], collapse = "
")), envir = globalenv())
      }
      sm <- .filter_regions_by_country(sm, "Ns_reg", cfg$country_filter, quiet = TRUE)
      tg <- .filter_regions_by_country(tg, "Ns_reg", cfg$country_filter, quiet = TRUE)
    }
    if (!nrow(sm)) stop("country_filter selects no start-map units: ", paste(cfg$country_filter, collapse = ", "))
  }
  if ("GLOB_lu_class" %in% names(sm)) {                              # LAMASUS_GLOBIOM: class from GLOBIOM columns
    for (cc in c("GLOB_CSYS", "GLOB_CTYP")) if (!cc %in% names(sm)) sm[, (cc) := ""]
    sm[, from_class := gsub("_$", "", gsub("_+", "_", paste(GLOB_lu_class, GLOB_CSYS, GLOB_CTYP, sep = "_")))]
    acol <- "LUM_area_km2"
  } else {                                                            # one class column (config lu_class_col, area_col)
    ccol <- cfg$lu_class_col; acol <- cfg$area_col
    if (is.null(ccol) || is.null(acol) || !all(c(ccol, acol) %in% names(sm)))
      stop("processed_ds_start_map lacks the configured lu_class_col / area_col (", ccol, ", ", acol, ")")
    sm[, from_class := as.character(get(ccol))]
  }
  # regions with targets as the downscaling sees them: adapt_targets() drops the targets of zones kept as
  # exogenous _other land (outside_model_zones), the same rule here
  oz <- tryCatch(as.data.table(read_intermediate("outside_model_zones", apply_filters = FALSE)), error = function(e) NULL)
  tr <- unique(as.character(drop_outside_model_targets(tg, oz)$Ns_reg))
  list(domain = sm[get(acol) > 0, .(area_km2 = sum(get(acol))), by = .(ns = as.character(ns), Ns_reg = as.character(Ns_reg))],
       # classes the solver can meet: start-map classes of regions with targets only (zones without targets, e.g.
       # MAGNET CYP/GBR/GRC/MLT kept as `*_other` land, are never solved; 2026-12-14 they stopped the class check)
       classes = unique(c(sm[as.character(Ns_reg) %in% tr]$from_class, tg$from_class, tg$to_class)),
       target_regions = tr)
}

gp_dom <- gp_run_domain(current_model_cfg, downscale_resolution)
gp_prep <- prepare_gamble_predictor_prior(current_model_cfg$gamble_predictor, gp_dom$domain, gp_dom$classes,
                                          resolve_grid_mapping_file(current_model_cfg$grid_mapping_file),
                                          target_regions = gp_dom$target_regions)
if (exists("record_run_manifest", mode = "function")) record_run_manifest("pixel_prior_models", gp_prep$provenance)
if (exists("register_source_file", mode = "function")) {
  register_source_file("Priors", "GAMBLE prediction object", gp_prep$provenance$predictor$path)
  register_source_file("Priors", "GAMBLE design (covariates of the downscaling units)", gp_prep$provenance$design$path)
  register_source_file("Priors", "Predictor class map", file.path(current_model_cfg$gamble_predictor$crosswalk_dir, "class_map.csv"))
  register_source_file("Priors", "Predictor RE group crosswalk", file.path(current_model_cfg$gamble_predictor$crosswalk_dir, "re_groups.csv"))
}
message(sprintf(">>> gamble_predictor %s (SHA %s), C.1 '%s'%s, uncertainty '%s'; %d of %d units with a model utility",
                basename(gp_prep$provenance$predictor$path), substr(gp_prep$provenance$predictor$sha256, 1, 12),
                gp_prep$provenance$c1$status, if (isTRUE(gp_prep$provenance$c1$override)) " (OVERRIDE)" else "",
                gp_prep$provenance$uncertainty$mode, gp_prep$provenance$units$predicted, gp_prep$provenance$units$domain))
if (length(gp_prep$provenance$flat_regions))
  message(">>> regions downscaled WITHOUT MNL priors (no unit with a model utility): ", paste(gp_prep$provenance$flat_regions, collapse = ", "))
message(sprintf(">>> coverage: %.2f%% of the domain area without a model utility",
                100 * gp_prep$provenance$coverage$total$share_without))
if (length(gp_prep$provenance$regions_without_fitted_group))
  message(">>> regions without a fitted RE group: ", paste(gp_prep$provenance$regions_without_fitted_group, collapse = ", "))
rm(gp_dom, gp_prep); gc(verbose = FALSE)
