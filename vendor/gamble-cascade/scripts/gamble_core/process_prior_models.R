# ---------------------------------------------------------------
# process_prior_models.R
# ---------------------------------------------------------------
require(data.table)

if (exists("cli_h2")) {
  cli::cli_h2("Preparing High-Res Covariates and Betas")
} else {
  message("Preparing High-Res Covariates and Betas")
}

# ---------------------------------------------------------------
# MODEL-SPECIFIC PRIOR CLASS CONFIG
# ---------------------------------------------------------------
# Everything class-taxonomy-specific lives here. To support a new macro
# model, add an entry — no changes needed in the processing logic below.
#
#   response_classes  LU response-class columns to drop from the xmat
#                     (always unioned with the beta to_class levels, so an
#                     empty vector is a safe default for new models).
#   extra_response_classes  Non-class xmat columns to drop that cannot be
#                     derived from data (e.g. the MNL reference category).
#                     The full drop list is built AUTOMATICALLY as the union
#                     of beta to_class levels, target to/from classes, and
#                     this small supplement.
#   token_equivalents List of token sets that are semantically substitutable
#                     (knowledge the data cannot reveal, e.g. irrigated ~
#                     high-input). All structural similarity — organic
#                     markers (HIO~HI), sub-type extensions (HIO_O~HIO) —
#                     is detected automatically by prefix comparison in
#                     resolve_class_donor(); no per-token maps needed.
prior_class_cfg <- list(
  LAMASUS_GLOBIOM = list(
    extra_response_classes = c("no_choice"),
    token_equivalents      = list(c("HI", "IR"), c("other", "unmanaged"))
  ),
  BIOCLIMA3_CAPRI = list(
    extra_response_classes = c("no_choice"),
    token_equivalents      = list(c("other", "unmanaged"))
  ),
  BIOCLIMA_CAPRI = list(
    extra_response_classes = c("no_choice"),
    token_equivalents      = list(c("other", "unmanaged"))
  ),
  .default = list(extra_response_classes = c("no_choice"), token_equivalents = list(c("other", "unmanaged")))
)
prior_cfg_key <- if (exists("model_name") && model_name %in% names(prior_class_cfg)) model_name else ".default"
prior_cfg <- prior_class_cfg[[prior_cfg_key]]
message(">>> Prior class config: ", prior_cfg_key)

# .tok_sim() and resolve_class_donor(): one implementation shared with the gamble_predictor path
source(file.path("scripts", "gamble_core", "class_donor.R"))

# Define base paths robustly
base_path <- if (!is.null(current_model_cfg$prior_models_dir)) current_model_cfg$prior_models_dir else "../LAMASUS_high_res_prior_models"
require_prior_models <- isTRUE(current_model_cfg$require_prior_models)
loader_script <- c(file.path(getwd(), "scripts/core/loader_script.R"), file.path(getwd(), "scripts/loader_script.R"))
loader_script <- loader_script[file.exists(loader_script)][1]
native_resolution <- strsplit(downscale_resolution, "_by_")[[1]][1]

# 1. Read the data dynamically
message(paste0(">>> Loading ", downscale_resolution, " covariates and beta parameters from ", base_path, "..."))
if (require_prior_models && !dir.exists(base_path))
  stop("Pixel-level prior models not found at '", base_path, "'. Set prior_models_dir / LAMASUS_PRIOR_MODELS_DIR, ",
       "or set require_prior_models = FALSE (REQUIRE_PRIOR_MODELS=0) to run without them, which is recorded in the manifest.")
if (is.na(loader_script)) {
  if (require_prior_models) stop("Loader script not found (scripts/core/loader_script.R).")
  warning("Loader script not found (scripts/core/loader_script.R)")
  xmat_pixel <- NULL
  beta_point <- NULL
} else {
  source(loader_script)
  if (model_name == "LAMASUS_GLOBIOM") {
    target_module <- "GLOBIOM"
  } else if (model_name %in% c("BIOCLIMA3_CAPRI", "BIOCLIMA_CAPRI")) {
    target_module <- "BIOCLIMA"
  } else {
    target_module <- gsub(".*_", "", model_name)
  }
  latest_data <- load_latest_model_outputs(downscale_reso = downscale_resolution, base_path = base_path, module = target_module)
  xmat_pixel <- latest_data$xmat_pixel
  beta_point <- latest_data$beta_point
  
  if (!is.null(xmat_pixel)) setDT(xmat_pixel)
  if (!is.null(beta_point)) setDT(beta_point)
}

if (is.null(xmat_pixel) || is.null(beta_point)) {
  if (require_prior_models)
    stop("Pixel-level prior models incomplete in '", base_path, "': ",
         if (is.null(xmat_pixel)) "no Xmat_FULL covariates " else "", if (is.null(beta_point)) "no mnl_pixel_beta coefficients" else "")
  if (exists("record_run_manifest", mode = "function"))
    record_run_manifest("pixel_prior_models", list(used = FALSE, source = base_path,
                        reason = "require_prior_models = FALSE and covariates or coefficients missing"))
} else if (exists("record_run_manifest", mode = "function")) {
  record_run_manifest("pixel_prior_models", list(used = TRUE, source = normalizePath(base_path, winslash = "/")))
}

if (!is.null(xmat_pixel) && !is.null(beta_point)) {

  # --- 2. XMAT Cleanup & Prep ---
  if ("cov_year" %in% names(xmat_pixel)) setnames(xmat_pixel, "cov_year", "year")
  if ("out_year" %in% names(xmat_pixel)) xmat_pixel[, out_year := NULL]
  
  # Drop response classes: built automatically as the union of beta to_class
  # levels (below), target to/from classes, and the small configured
  # supplement (e.g. the MNL reference category) — no per-model class lists.
  lum_response_classes <- prior_cfg$extra_response_classes
  .tgt_probe <- tryCatch(read_intermediate("LUC_targets_full"), error = function(e) NULL)
  if (!is.null(.tgt_probe)) {
    lum_response_classes <- unique(c(lum_response_classes, .tgt_probe$to_class, .tgt_probe$from_class))
    rm(.tgt_probe)
  }
  if ("lu_to" %in% names(beta_point)) setnames(beta_point, "lu_to", "to_class", skip_absent=TRUE)
  if ("value_median" %in% names(beta_point)) setnames(beta_point, "value_median", "value", skip_absent=TRUE)

  # --- Normalize malformed class names from the estimation side ---
  # Some prior-model runs emit a redundant organic marker (Pasture_HIO_O:
  # HIO already means HI+organic). Such names must not propagate — collapse
  # the duplicate "O" token whenever the preceding token is already
  # organic-marked (ends in O), and report so it gets fixed upstream.
  normalize_class_names <- function(x) {
    vapply(as.character(x), function(cls) {
      toks <- strsplit(cls, "_", fixed = TRUE)[[1]]
      if (length(toks) >= 2) {
        keep <- rep(TRUE, length(toks))
        for (i in seq_along(toks)[-1]) {
          if (toks[i] == "O" && (toks[i - 1] == "O" || grepl("O$", toks[i - 1]))) keep[i] <- FALSE
        }
        toks <- toks[keep]
      }
      paste(toks, collapse = "_")
    }, character(1), USE.NAMES = FALSE)
  }
  for (cls_col in intersect(c("to_class", "from_class", "ks"), names(beta_point))) {
    fixed_vals <- normalize_class_names(beta_point[[cls_col]])
    n_fixed <- sum(fixed_vals != beta_point[[cls_col]])
    if (n_fixed > 0) {
      changed <- unique(beta_point[[cls_col]][fixed_vals != beta_point[[cls_col]]])
      message(sprintf(">>> WARNING: normalized %d malformed class name(s) in beta '%s' (%s) — fix naming upstream in the prior-models estimation.",
                      n_fixed, cls_col, paste(head(changed, 5), collapse = ", ")))
      set(beta_point, j = cls_col, value = fixed_vals)
    }
  }
  bad_xmat_cols <- names(xmat_pixel)[normalize_class_names(names(xmat_pixel)) != names(xmat_pixel)]
  if (length(bad_xmat_cols) > 0) {
    setnames(xmat_pixel, bad_xmat_cols, normalize_class_names(bad_xmat_cols))
    message(sprintf(">>> WARNING: normalized %d malformed xmat column name(s): %s",
                    length(bad_xmat_cols), paste(head(bad_xmat_cols, 5), collapse = ", ")))
  }
  
  if ("to_class" %in% names(beta_point)) lum_response_classes <- unique(c(lum_response_classes, beta_point$to_class))
  lum_cols_to_drop <- intersect(names(xmat_pixel), lum_response_classes)
  if (length(lum_cols_to_drop) > 0) {
    xmat_pixel[, (lum_cols_to_drop) := NULL]
    message(">>> Dropped ", length(lum_cols_to_drop), " LUM response class columns from xmat_pixel.")
  }
  
  # Extract focal weights early for beta averaging
  focal_cols <- grep("^focal_", names(xmat_pixel), value = TRUE)
  focal_weights_long <- NULL
  weight_group_col <- intersect(names(xmat_pixel), c("GLOB_country", "Grouping_Key"))[1]
  
  if (length(focal_cols) > 0 && !is.na(weight_group_col)) {
    focal_weights <- xmat_pixel[, lapply(.SD, sum, na.rm=TRUE), by = weight_group_col, .SDcols = focal_cols]
    focal_weights_long <- melt(focal_weights, id.vars = weight_group_col, variable.name = "sub_class", value.name = "focal_weight")
    focal_weights_long[, sub_class := gsub("^focal_", "", as.character(sub_class))]
    xmat_pixel[, (focal_cols) := NULL]
    message(">>> Dropped ", length(focal_cols), " early focal columns from xmat_pixel (weights extracted).")
  } else if (length(focal_cols) > 0) {
    xmat_pixel[, (focal_cols) := NULL]
  }
  
  if ("year" %in% names(xmat_pixel)) {
    message(">>> Covariates available for years: ", paste(unique(xmat_pixel$year), collapse = ", "))
  }
  
  # Filter covariates
  covariates <- unique(beta_point$ks)
  if (exists("covariate_filter") && !is.null(covariate_filter)) {
    message(">>> Filtering covariates based on master script settings...")
    beta_point <- beta_point[ks %in% covariate_filter]
    covariates <- intersect(covariates, covariate_filter)
  }
  
  if ("intercept" %in% names(xmat_pixel)) {
    xmat_pixel[, intercept := 1]
  } else if ("intercept" %in% beta_point$ks) {
    xmat_pixel[, intercept := 1]
    if (!"intercept" %in% covariates) covariates <- c(covariates, "intercept")
  }
  
  desired_cols <- c("X", "Y", "ID", "Grouping_Key", covariates)
  missing_cols <- setdiff(desired_cols, names(xmat_pixel))
  
  if (exists("USE_START_MAP_COV") && USE_START_MAP_COV) {
    missing_cols <- grep("^focal_", missing_cols, value = TRUE, invert = TRUE)
  }
  
  if (length(missing_cols) > 0) {
    warning("The following requested columns are missing and will be skipped: \n[", paste(missing_cols, collapse = ", "), "]")
  }
  xmat_pixel <- xmat_pixel[, .SD, .SDcols = intersect(desired_cols, names(xmat_pixel))]  
  
  # --- 3. START MAP INTEGRATION & BETA EXPANSION ---
  # (The old hardcoded "HI -> IR catch" is superseded by the config-driven
  # alias fallback applied after target filtering — see section 3b below.)

  targets <- tryCatch(read_intermediate("LUC_targets_full"), error = function(e) NULL)
  if (!is.null(targets)) {
    target_classes <- unique(c(targets$to_class, targets$from_class))
    target_classes <- target_classes[!is.na(target_classes)]
    
    # Helper to expand betas
    expand_betas <- function(betas, direction = "to_class") {
      expanded <- list()
      for (b_cls in unique(betas[[direction]])) {
        matched_subs <- target_classes[grepl(paste0("^", b_cls, "($|\\_)"), target_classes)]
        matched_supers <- target_classes[sapply(target_classes, function(t_cls) grepl(paste0("^", t_cls, "($|\\_)"), b_cls))]
        
        tmp <- betas[get(direction) == b_cls]
        
        if (length(matched_subs) > 0) {
          for (m_cls in matched_subs) {
            t_exp <- copy(tmp)[, paste0("orig_", direction) := b_cls]
            t_exp[, (direction) := m_cls]
            expanded[[length(expanded) + 1]] <- t_exp
          }
        } else if (length(matched_supers) > 0) {
          m_cls <- matched_supers[which.max(nchar(matched_supers))]
          t_exp <- copy(tmp)[, paste0("orig_", direction) := b_cls]
          t_exp[, (direction) := m_cls]
          expanded[[length(expanded) + 1]] <- t_exp
        } else {
          t_exp <- copy(tmp)[, paste0("orig_", direction) := b_cls]
          expanded[[length(expanded) + 1]] <- t_exp
        }
      }
      return(rbindlist(expanded))
    }
    
    # Expand and merge 'to_class'
    raw_beta_point <- copy(beta_point)
    beta_point <- expand_betas(beta_point, "to_class")
    numeric_cols <- intersect(names(beta_point), c("value", "value_q025", "value_q975"))
    # Prefer the generalized Ns_reg key (guaranteed present on the internal targets/transitions
    # side below) so pooling against ref_dt still works even if beta_point already uses it;
    # otherwise fall back to the model's native spatial key or common legacy names.
    potential_merge_cols <- c("Ns_reg", "GLOB_country", "GLOB_REGION59")
    if (exists("current_model_cfg") && !is.null(current_model_cfg$spatial_key)) {
      potential_merge_cols <- c("Ns_reg", current_model_cfg$spatial_key, "GLOB_country", "GLOB_REGION59")
    }
    merge_col <- intersect(names(beta_point), potential_merge_cols)[1]
    
    if (length(numeric_cols) > 0) {
      if (!is.null(focal_weights_long) && !is.na(merge_col)) {
        weight_merge <- copy(focal_weights_long)
        setnames(weight_merge, names(weight_merge)[1], merge_col)
        beta_point <- merge(beta_point, weight_merge, by.x = c(merge_col, "orig_to_class"), by.y = c(merge_col, "sub_class"), all.x = TRUE)
      }
      if (!"focal_weight" %in% names(beta_point)) beta_point[, focal_weight := 1.0]
      beta_point[is.na(focal_weight) | focal_weight == 0, focal_weight := 1.0]
      
      by_cols <- setdiff(names(beta_point), c(numeric_cols, "orig_to_class", "focal_weight"))
      beta_point[, (numeric_cols) := lapply(.SD, function(x) x * focal_weight), .SDcols = numeric_cols]
      beta_point <- beta_point[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = c(numeric_cols, "focal_weight")]
      beta_point[, (numeric_cols) := lapply(.SD, function(x) x / focal_weight), .SDcols = numeric_cols]
    }
    message(">>> Expanded and merged betas to match target sub-classes for to_class.")
    
    # Expand and merge 'from_class' if present
    if ("from_class" %in% names(beta_point)) {
      beta_point <- expand_betas(beta_point, "from_class")
      if (length(numeric_cols) > 0) {
        if (!is.null(focal_weights_long) && !is.na(merge_col)) {
          beta_point <- merge(beta_point, weight_merge, by.x = c(merge_col, "orig_from_class"), by.y = c(merge_col, "sub_class"), all.x = TRUE)
        }
        if (!"focal_weight" %in% names(beta_point)) beta_point[, focal_weight := 1.0]
        beta_point[is.na(focal_weight) | focal_weight == 0, focal_weight := 1.0]
        
        by_cols <- setdiff(names(beta_point), c(numeric_cols, "orig_from_class", "focal_weight"))
        beta_point[, (numeric_cols) := lapply(.SD, function(x) x * focal_weight), .SDcols = numeric_cols]
        beta_point <- beta_point[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = c(numeric_cols, "focal_weight")]
        beta_point[, (numeric_cols) := lapply(.SD, function(x) x / focal_weight), .SDcols = numeric_cols]
      }
      message(">>> Expanded and merged betas to match target sub-classes for from_class.")
    }
    
    # Filter to valid combinations
    filter_cols <- if ("from_class" %in% names(beta_point)) c("from_class", "to_class") else "to_class"
    
    # Use transitions if targets is missing necessary thematic columns (e.g., CAPRI)
    ref_dt <- if (!all(filter_cols %in% names(targets)) && exists("transitions") && all(filter_cols %in% names(transitions))) {
      copy(transitions)
    } else {
      copy(targets)
    }
    
    valid_combinations <- unique(ref_dt[, ..filter_cols])
    beta_point <- beta_point[valid_combinations, on = filter_cols, nomatch = 0L]
    message(sprintf(">>> Filtered betas to %d valid combinations found in targets.", nrow(unique(beta_point[, ..filter_cols]))))

    # --- 3b. ALIAS FALLBACK for target pairs without estimated betas ---
    # Target transition pairs that survive in the targets but have no beta at
    # all (e.g. Pasture_HIO when only Pasture_HI was estimated) inherit the
    # parameters of a donor class resolved via prior_cfg$class_aliases, then
    # progressive suffix-stripping. Runs BEFORE the regional extension so
    # aliased pairs are also pooled to unobserved regions afterwards.
    missing_pairs <- valid_combinations[!unique(beta_point[, ..filter_cols]), on = filter_cols]
    if (nrow(missing_pairs) > 0) {
      avail_to   <- unique(raw_beta_point$to_class)
      avail_from <- if ("from_class" %in% filter_cols) unique(raw_beta_point$from_class) else NULL
      alias_added <- list()
      alias_log   <- character(0)

      get_donors <- function(cls, avail) {
        if (cls %in% avail) return(cls)
        d <- resolve_class_donor(cls, avail, prior_cfg$token_equivalents)
        if (length(d) > 0 && !any(is.na(d))) return(d)
        subs <- avail[grepl(paste0("^", cls, "_"), avail)]
        if (length(subs) > 0) return(subs)
        NA_character_
      }

      for (i in seq_len(nrow(missing_pairs))) {
        tc <- missing_pairs$to_class[i]
        donor_tcs <- get_donors(tc, avail_to)
        if (any(is.na(donor_tcs))) next

        fc <- if ("from_class" %in% filter_cols) missing_pairs$from_class[i] else NA_character_
        if (!is.na(fc)) {
          donor_fcs <- get_donors(fc, avail_from)
          if (any(is.na(donor_fcs))) next
          donor_rows <- raw_beta_point[to_class %in% donor_tcs & from_class %in% donor_fcs]
        } else {
          donor_fcs <- NA_character_
          donor_rows <- raw_beta_point[to_class %in% donor_tcs]
        }
        
        if (nrow(donor_rows) == 0) next
        
        # Area-weighted average if multiple donors
        if (length(donor_tcs) > 1 || (!is.na(fc) && length(donor_fcs) > 1)) {
          if (!is.null(focal_weights_long) && !is.na(merge_col)) {
            weight_merge <- copy(focal_weights_long)
            setnames(weight_merge, names(weight_merge)[1], merge_col)
            weight_join_col <- if (length(donor_tcs) > 1) "to_class" else "from_class"
            donor_rows <- merge(donor_rows, weight_merge, by.x = c(merge_col, weight_join_col), by.y = c(merge_col, "sub_class"), all.x = TRUE)
          }
          if (!"focal_weight" %in% names(donor_rows)) donor_rows[, focal_weight := 1.0]
          donor_rows[is.na(focal_weight) | focal_weight == 0, focal_weight := 1.0]
          
          by_cols <- setdiff(names(donor_rows), c(numeric_cols, "to_class", "from_class", "focal_weight"))
          donor_rows[, (numeric_cols) := lapply(.SD, function(x) x * focal_weight), .SDcols = numeric_cols]
          donor_rows <- donor_rows[, lapply(.SD, sum, na.rm = TRUE), by = by_cols, .SDcols = c(numeric_cols, "focal_weight")]
          donor_rows[, (numeric_cols) := lapply(.SD, function(x) x / focal_weight), .SDcols = numeric_cols]
          donor_rows[, focal_weight := NULL]
        }
        
        # Re-assign target labels
        if (!is.na(fc)) {
          donor_rows <- copy(donor_rows)[, `:=`(to_class = tc, from_class = fc)]
          log_str <- sprintf("%s->%s (donor %s->%s)", fc, tc, 
                             if(length(donor_fcs)>1) "avg" else donor_fcs, 
                             if(length(donor_tcs)>1) "avg" else donor_tcs)
        } else {
          donor_rows <- copy(donor_rows)[, to_class := tc]
          log_str <- sprintf("%s (donor %s)", tc, if(length(donor_tcs)>1) "avg" else donor_tcs)
        }
        alias_log <- c(alias_log, log_str)
        alias_added[[length(alias_added) + 1L]] <- donor_rows
      }

      if (length(alias_added) > 0) {
        beta_point <- rbindlist(c(list(beta_point), alias_added), use.names = TRUE, fill = TRUE)
        message(sprintf(">>> Alias fallback: inherited betas for %d target pair(s): %s",
                        length(alias_added),
                        paste(head(alias_log, 12), collapse = "; ")))
      }
      resolved_log <- sapply(alias_log, function(x) strsplit(x, " \\(")[[1]][1], USE.NAMES=FALSE)
      if ("from_class" %in% names(missing_pairs)) {
        is_intra <- missing_pairs$from_class == missing_pairs$to_class
        missing_strs <- paste(missing_pairs$from_class[!is_intra], missing_pairs$to_class[!is_intra], sep = "->")
      } else {
        missing_strs <- missing_pairs$to_class
      }
      unresolved_strs <- setdiff(missing_strs, resolved_log)
      
      if (length(unresolved_strs) > 0) {
        message(sprintf(">>> %d target pair(s) remain without class-matched betas (rectangularization pads them with 0s later).", length(unresolved_strs)))
        message(">>> Showing up to 50 unresolved pairs:")
        message(paste(head(unresolved_strs, 50), collapse = "\n"))
      }
    }

    # Extend to unobserved regions
    if (!is.na(merge_col) && merge_col %in% names(ref_dt)) {
      req_combos <- unique(ref_dt[, c(merge_col, filter_cols), with = FALSE])
      existing_combos <- unique(beta_point[, c(merge_col, filter_cols), with = FALSE])
      missing_combos <- req_combos[!existing_combos, on = names(req_combos)]
      
      if (nrow(missing_combos) > 0) {
        if (!"focal_weight" %in% names(beta_point)) beta_point[, focal_weight := 1.0]
        beta_point[is.na(focal_weight) | focal_weight == 0, focal_weight := 1.0]
        
        by_cols_pool <- c(filter_cols, "ks")
        if ("variable" %in% names(beta_point)) by_cols_pool <- c(by_cols_pool, "variable")
        
        global_pool <- beta_point[, lapply(.SD, function(x) weighted.mean(x, w = focal_weight, na.rm = TRUE)), by = by_cols_pool, .SDcols = numeric_cols]
        global_pool <- na.omit(global_pool)
        
        if (nrow(global_pool) > 0) {
          filled_combos <- merge(missing_combos, global_pool, by = filter_cols, allow.cartesian = TRUE)
          if (nrow(filled_combos) > 0) {
            beta_point <- rbindlist(list(beta_point, filled_combos), fill = TRUE)
            message(sprintf(">>> Extended global pooled beta estimates to %d missing spatial-transition combinations.", nrow(missing_combos)))
          } else {
            message(">>> No globally pooled betas could be matched for the missing combinations.")
          }
        }
      }
    }
  }
  
  # --- 4. SPATIAL ALIGNMENT (Prior Res -> Target Res) ---
  if (exists("mappings") && !is.null(mappings$mapping_grid)) {
    message(">>> Aligning prior covariates to target resolution...")
    if (!is.data.table(mappings$mapping_grid)) setDT(mappings$mapping_grid)
    
    is_intersected <- grepl("_by_", basename(latest_data$xmat_path))
    prior_reso <- if (is_intersected) downscale_resolution else native_resolution
    
    id_col_found <- grep("^EEA_.*ID$|^ID$", names(xmat_pixel), value = TRUE)[1]
    mapping_id_col <- if (!is.na(id_col_found) && id_col_found != "ID") id_col_found else paste0("EEA_", prior_reso, "ID")
    
    if (!mapping_id_col %in% names(mappings$mapping_grid)) {
      mapping_id_col <- if (prior_reso == downscale_resolution) "ns" else grep("EEA_.*ID", names(mappings$mapping_grid), value = TRUE)[1]
    }
    
    if (!is.na(id_col_found) && id_col_found != mapping_id_col) {
      setnames(xmat_pixel, id_col_found, mapping_id_col)
    }
    
    if ("Grouping_Key" %in% names(xmat_pixel)) {
      # What Grouping_Key represents is model-specific (e.g. GLOBIOM priors are commonly
      # fit by country or by GLOB_REGION59; CAPRI priors are fit by CAPRI_NUTS/Ns_reg) —
      # tried in the model's configured priority order, not a one-size-fits-all guess.
      grouping_candidates <- if (exists("current_model_cfg") && length(current_model_cfg$prior_grouping_cols) > 0) {
        current_model_cfg$prior_grouping_cols
      } else {
        c("GLOB_country", "GLOB_REGION59")
      }
      resolved_col <- Find(function(cand) cand %in% names(mappings$mapping_grid) && !cand %in% names(xmat_pixel), grouping_candidates)

      if (!is.null(resolved_col)) {
        setnames(xmat_pixel, "Grouping_Key", resolved_col)
        message(">>> Resolved Grouping_Key to ", resolved_col)
      } else {
        xmat_pixel[, Grouping_Key := NULL]
      }
    }
    
    # Identify which columns to merge on and extract
    potential_keys <- c("ns", "Ns_reg", "GLOB_country", "GLOB_REGION59", mapping_id_col)
    if (exists("current_model_cfg") && !is.null(current_model_cfg$spatial_key)) {
      potential_keys <- c(potential_keys, current_model_cfg$spatial_key)
    }
    
    # Force merge on the most specific spatial ID available to avoid mismatch with overloaded Grouping_Keys
    if ("ns" %in% names(xmat_pixel) && "ns" %in% names(mappings$mapping_grid)) {
      merge_keys <- "ns"
    } else if (mapping_id_col %in% names(xmat_pixel) && mapping_id_col %in% names(mappings$mapping_grid)) {
      merge_keys <- mapping_id_col
    } else {
      merge_keys <- intersect(potential_keys, names(xmat_pixel))
    }
    
    # Drop potential spatial keys from xmat_pixel if they are not used for merging, 
    # to avoid creating .x/.y columns and to correctly inherit them from target_mg
    cols_to_drop <- setdiff(intersect(names(xmat_pixel), c(potential_keys, "Grouping_Key")), merge_keys)
    if (length(cols_to_drop) > 0) xmat_pixel[, (cols_to_drop) := NULL]
    
    potential_target_cols <- unique(c("ns", "x_ns", "y_ns", potential_keys, "Ns_reg"))
    target_cols <- intersect(potential_target_cols, names(mappings$mapping_grid))
    
    target_mg <- unique(mappings$mapping_grid[, ..target_cols])
    
    # -------------------------------------------------------------
    # 4.1 Base Year Processing
    # -------------------------------------------------------------
    message(sprintf(">>> Preparing base year %s covariates...", BASE_YEAR))
    xmat_pixel_base <- merge(target_mg, copy(xmat_pixel)[, year := BASE_YEAR], by = merge_keys, all.x = TRUE)
    
    missing_covs_base <- setdiff(covariates, names(xmat_pixel_base))
    if (length(missing_covs_base) > 0) {
      xmat_pixel_base[, (missing_covs_base) := 0]
      message(sprintf(">>> Added %d missing covariate columns as 0 to base xmat", length(missing_covs_base)))
    }
    
    covariates_base <- intersect(covariates, names(xmat_pixel_base))
    for (col in covariates_base) {
      set(xmat_pixel_base, i = which(is.na(xmat_pixel_base[[col]])), j = col, value = if (col == "intercept") 1 else 0)
    }
    
    if (exists("USE_START_MAP_COV") && USE_START_MAP_COV) {
      message(sprintf(">>> Replacing land use covariates and focal values with Start Map data for year %s...", BASE_YEAR))
      start_map <- tryCatch(read_intermediate("processed_ds_start_map", downscale_resolution), error = function(e) NULL)
      
      if (!is.null(start_map)) {
        lu_col <- if (exists("current_model_cfg") && !is.null(current_model_cfg$lu_class_col)) {
          current_model_cfg$lu_class_col
        } else {
          intersect(c("GLOB_lu_class", "BIOCLIMA_class", "lu", "lu_class", "CAPRI_lu_class"), names(start_map))[1]
        }
        
        if (is.na(lu_col)) {
          stop("Could not determine land use class column in start_map for focal covariate extraction.")
        }
        
        if (lu_col == "GLOB_lu_class" && "GLOB_lu_class" %in% names(start_map)) {
          start_map[, lu := paste0(GLOB_lu_class, 
                                   ifelse(GLOB_CSYS == "", "", paste0("_", GLOB_CSYS)),
                                   ifelse(GLOB_CTYP == "", "", paste0("_", GLOB_CTYP)))]
        } else if (lu_col %in% names(start_map)) {
          start_map[, lu := get(lu_col)]
        } else {
          stop(sprintf("Could not determine land use class column ('%s') in start_map for focal covariate extraction.", lu_col))
        }
        start_map_classes <- unique(start_map$lu)
        
        # Expand betas to match focal classes — with parent-class fallback
        # When the start map has only generic "Pasture" but the estimated model
        # has subclass focal betas (focal_Pasture_HI, focal_Pasture_LI, ...),
        # remap them to the parent class so they contribute as a summary beta.
        expanded_betas <- list()
        for (b_cls in unique(beta_point$ks)) {
          bare_cls <- gsub("^focal_", "", b_cls)
          m_cls <- start_map_classes[grepl(paste0("^", bare_cls, "($|\\_)"), start_map_classes)]
          if (length(m_cls) > 0) {
            for (mc in m_cls) {
              expanded_betas[[length(expanded_betas) + 1]] <- copy(beta_point[ks == b_cls])[, ks := mc]
            }
          } else {
            # Parent-class fallback: strip trailing tokens to find a parent in start_map_classes
            bare_toks <- strsplit(bare_cls, "_", fixed = TRUE)[[1]]
            parent_cls <- NA_character_
            if (length(bare_toks) > 1) {
              for (n in (length(bare_toks) - 1):1) {
                candidate <- paste(bare_toks[1:n], collapse = "_")
                if (candidate %in% start_map_classes) {
                  parent_cls <- candidate
                  break
                }
              }
            }
            if (!is.na(parent_cls)) {
              expanded_betas[[length(expanded_betas) + 1]] <- copy(beta_point[ks == b_cls])[, ks := parent_cls]
            } else {
              expanded_betas[[length(expanded_betas) + 1]] <- beta_point[ks == b_cls]
            }
          }
        }
        beta_point <- rbindlist(expanded_betas)
        
        # Aggregate duplicate ks entries created by parent-class fallback
        # (e.g. multiple Pasture_* focal betas all mapped to ks = "Pasture")
        # using focal_weights for area-weighted averaging where available
        numeric_cols_ks <- intersect(names(beta_point), c("value", "value_q025", "value_q975"))
        if (length(numeric_cols_ks) > 0) {
          by_cols_ks <- setdiff(names(beta_point), numeric_cols_ks)
          dup_check <- beta_point[, .N, by = by_cols_ks][N > 1]
          if (nrow(dup_check) > 0) {
            if (!is.null(focal_weights_long) && !is.na(merge_col)) {
              # Use focal weights for area-weighted average of duplicate ks entries
              fw_merge <- copy(focal_weights_long)
              setnames(fw_merge, names(fw_merge)[1], merge_col)
              # Match original ks name (before remapping) to focal weight sub_class
              # We need the orig_ks to look up the weight; store it before remapping
              # Since we already remapped, use the bare class name pattern instead
              # Simple approach: average by equal weight (focal weights already inform to_class expansion)
              beta_point <- beta_point[, lapply(.SD, mean, na.rm = TRUE), by = by_cols_ks, .SDcols = numeric_cols_ks]
              message(">>> Aggregated duplicate ks entries from parent-class fallback (mean average).")
            } else {
              beta_point <- beta_point[, lapply(.SD, mean, na.rm = TRUE), by = by_cols_ks, .SDcols = numeric_cols_ks]
              message(">>> Aggregated duplicate ks entries from parent-class fallback (mean average).")
            }
          }
        }
        message(">>> Expanded betas to match target sub-classes.")
        
        # Compute focal shares directly
        area_col <- if (exists("current_model_cfg") && !is.null(current_model_cfg$area_col)) current_model_cfg$area_col else intersect(names(start_map), c("LUM_area_km2", "area_km2", "GLOB_area_km2", "area", "value"))[1]
        if (is.na(area_col) || !area_col %in% names(start_map)) stop("Could not determine area column in start_map.")
        start_map_wide <- dcast(start_map[, .(area = sum(get(area_col), na.rm=TRUE)), by = .(ns, lu)], 
                                ns ~ lu, value.var = "area", fill = 0)
        
        focal_lu_cols <- setdiff(names(start_map_wide), "ns")
        start_map_wide[, total_area := rowSums(.SD, na.rm = TRUE), .SDcols = focal_lu_cols]
        
        if (length(focal_lu_cols) > 0) {
          message(">>> Calculating focal shares for ", length(focal_lu_cols), " classes...")
          covariates <- grep("^focal_", covariates, value = TRUE, invert = TRUE)
          
          for (f_cls in focal_lu_cols) {
            xmat_pixel_base[start_map_wide, (f_cls) := get(f_cls) / total_area, on = "ns"]
            set(xmat_pixel_base, i = which(!is.finite(xmat_pixel_base[[f_cls]])), j = f_cls, value = 0)
          }
          covariates <- unique(c(covariates, focal_lu_cols))
          
          old_focal_cols <- grep("^focal_", names(xmat_pixel_base), value = TRUE)
          cols_to_drop <- setdiff(old_focal_cols, covariates)
          if (length(cols_to_drop) > 0) xmat_pixel_base[, (cols_to_drop) := NULL]
        }
      }
    }
    
    # -------------------------------------------------------------
    # 4.2 Projection Years Processing
    # -------------------------------------------------------------
    message(">>> Preparing projection years 2010 and 2020 covariates...")
    xmat_pixel_proj <- rbindlist(list(
      copy(xmat_pixel)[, year := 2010],
      copy(xmat_pixel)[, year := 2020]
    ))
    target_mg_proj <- rbindlist(list(
      copy(target_mg)[, year := 2010],
      copy(target_mg)[, year := 2020]
    ))
    
    merge_keys_proj <- c(merge_keys, "year")
    xmat_pixel_proj <- merge(target_mg_proj, xmat_pixel_proj, by = merge_keys_proj, all.x = TRUE)
    
    # Drop old focal columns from the estimation xmat (will be replaced below)
    focal_cols_proj <- grep("^focal_", names(xmat_pixel_proj), value = TRUE)
    if (length(focal_cols_proj) > 0) xmat_pixel_proj[, (focal_cols_proj) := NULL]
    
    # Include focal LU share covariates for projection years by reconstructing
    # expected land-use composition from LUID-level target areas
    covariates_proj <- covariates  # keep ALL covariates including focal LU shares
    
    if (exists("start_map_classes") && length(start_map_classes) > 0) {
      # Reconstruct focal shares from target areas for projection years
      proj_targets <- tryCatch(read_intermediate("LUC_targets_LUID"), error = function(e) NULL)
      if (!is.null(proj_targets)) {
        setDT(proj_targets)
        message(">>> Reconstructing focal LU shares for projection years from LUID target areas...")
        
        # Build expected area per class per ns pixel from LUID targets
        # Map LUID -> ns via mapping_grid
        luid_ns_map <- unique(mappings$mapping_grid[, .(ns, GLOB_country, GLOB_LUID, GLOB_AEZ)])
        
        # Use from_class areas (the "starting state" for each projection timestep)
        proj_state <- proj_targets[, .(area = sum(GLOB_area_km2, na.rm = TRUE)), 
                                   by = .(GLOB_country, GLOB_LUID, GLOB_AEZ, lu_class = from_class, scenario, year)]
        proj_state <- merge(proj_state, luid_ns_map, by = c("GLOB_country", "GLOB_LUID", "GLOB_AEZ"), allow.cartesian = TRUE)
        
        # Aggregate to ns level and compute shares
        proj_state_ns <- proj_state[, .(area = sum(area, na.rm = TRUE)), by = .(ns, lu_class, year)]
        proj_state_ns[, total := sum(area), by = .(ns, year)]
        proj_state_ns[, share := fifelse(total > 0, area / total, 0)]
        
        # Cast to wide format (one column per LU class)
        proj_shares_wide <- dcast(proj_state_ns, ns + year ~ lu_class, value.var = "share", fill = 0)
        
        # Merge onto projection xmat
        for (yr in c(2010, 2020)) {
          yr_shares <- proj_shares_wide[year == yr]
          if (nrow(yr_shares) > 0) {
            share_cols <- setdiff(names(yr_shares), c("ns", "year"))
            for (sc in share_cols) {
              xmat_pixel_proj[year == yr & ns %in% yr_shares$ns, 
                              (sc) := yr_shares[[sc]][match(ns, yr_shares$ns)]]
            }
          }
        }
        message(sprintf(">>> Added %d focal LU share columns from target areas for projection years.", 
                        length(setdiff(names(proj_shares_wide), c("ns", "year")))))
      }
    }
    
    missing_covs_proj <- setdiff(covariates_proj, names(xmat_pixel_proj))
    if (length(missing_covs_proj) > 0) {
      xmat_pixel_proj[, (missing_covs_proj) := 0]
      message(sprintf(">>> Added %d missing covariate columns as 0 to proj xmat", length(missing_covs_proj)))
    }
    
    cov_cols_proj <- intersect(covariates_proj, names(xmat_pixel_proj))
    for (col in cov_cols_proj) {
      set(xmat_pixel_proj, i = which(is.na(xmat_pixel_proj[[col]])), j = col, value = if (col == "intercept") 1 else 0)
    }
  }
  
  # --- 5. RESHAPE TO LONG FORMAT ---
  message(">>> Reshaping xmat to long format...")
  if (all(c("X", "Y") %in% names(xmat_pixel_base))) xmat_pixel_base[, c("X", "Y") := NULL]
  if (all(c("X", "Y") %in% names(xmat_pixel_proj))) xmat_pixel_proj[, c("X", "Y") := NULL]
  
  covariates_base <- intersect(covariates, names(xmat_pixel_base))
  id_cols_base <- setdiff(names(xmat_pixel_base), covariates_base)
  xmat_long_base <- melt(xmat_pixel_base, id.vars = id_cols_base, measure.vars = covariates_base,
                         variable.name = "ks", value.name = "value")
  xmat_long_base[, times := as.character(year)][, year := NULL]
  xmat_long_base <- na.omit(xmat_long_base, cols = c("x_ns", "y_ns"))
  
  covariates_proj <- intersect(covariates_proj, names(xmat_pixel_proj))
  id_cols_proj <- setdiff(names(xmat_pixel_proj), covariates_proj)
  xmat_long_proj <- melt(xmat_pixel_proj, id.vars = id_cols_proj, measure.vars = covariates_proj,
                         variable.name = "ks", value.name = "value")
  xmat_long_proj[, times := as.character(year)][, year := NULL]
  xmat_long_proj <- na.omit(xmat_long_proj, cols = c("x_ns", "y_ns"))
  
  if (!dir.exists(paths$temp)) dir.create(paths$temp, recursive = TRUE)
  
  xmat_out_path  <- save_intermediate(xmat_long_base, "high_res_xmat", downscale_resolution)
  xmat_proj_path <- save_intermediate(xmat_long_proj, "high_res_xmat_proj", downscale_resolution)
  message(">>> Formatted base xmat saved to ", xmat_out_path, " and projection xmat to ", xmat_proj_path)
  
  # --- 6. ADD MISSING ZERO COVARIATES TO BETAS ---
  # To ensure downscalr's err_check_inputs passes, every valid target pair in the beta 
  # dataset must have exactly the same covariates as the xmat.
  unique_ks_xmat <- unique(c(xmat_long_base$ks, xmat_long_proj$ks))
  
  message(">>> Aligning: Rectangularizing betas to ensure all valid pairs have all xmat covariates with 0 coefficients if missing.")
  valid_cols_to_check <- c("to_class", "from_class", "Ns_reg", "GLOB_country", "GLOB_REGION59")
  if (exists("current_model_cfg") && !is.null(current_model_cfg$spatial_key)) {
    valid_cols_to_check <- c(valid_cols_to_check, current_model_cfg$spatial_key)
  }
  valid_keys <- unique(beta_point[, intersect(names(beta_point), valid_cols_to_check), with = FALSE])
  
  # Create a perfectly rectangular grid of all existing keys x all required covariates
  req_grid <- valid_keys[, CJ(ks = unique_ks_xmat), by = names(valid_keys)]
  
  # Merge to pad missing covariates with NA, then replace ALL NAs with 0
  # This is critical because downscalr's complete_betas() runs na.omit(betas) which 
  # would silently delete our padded rows if any column (e.g. p.value) was left as NA.
  beta_point <- merge(req_grid, beta_point, by = c(names(valid_keys), "ks"), all.x = TRUE)
  
  for (col in names(beta_point)) {
    if (is.numeric(beta_point[[col]])) {
      set(beta_point, which(is.na(beta_point[[col]])), col, 0)
    } else {
      set(beta_point, which(is.na(beta_point[[col]])), col, "0")
    }
  }
  
  beta_point <- beta_point[ks %in% grep("^focal_", unique(beta_point$ks), value = TRUE, invert = TRUE)]
  beta_out_path <- save_intermediate(beta_point, "high_res_betas", downscale_resolution)
  message(">>> Formatted betas saved to ", beta_out_path)
  
} else {
  message(">>> Skipping processing due to missing input files.")
}

# --- WORKSPACE CLEANUP ---
message(">>> Cleaning up temporary objects...")
rm(list = intersect(ls(), c("xmat_pixel", "xmat_pixel_base", "xmat_pixel_proj", "xmat_long_base", "xmat_long_proj",
                            "target_mg", "target_mg_proj", "start_map", "beta_point", "start_map_agg", "start_map_wide",
                            "expanded_betas", "new_betas", "latest_data")))
gc(verbose = FALSE)
message(">>> Workspace cleaned.")
