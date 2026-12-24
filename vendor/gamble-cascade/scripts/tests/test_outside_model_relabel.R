# =============================================================================
# Outside-model zones: every class of a zone the model does not cover becomes `_other`
# =============================================================================
#   Rscript scripts/tests/test_outside_model_relabel.R      (from the repo root)
#
# Case 1 is the defect of the MAGNET AgMIP run of 2026-12-23: the UK has no MAGNET targets,
# but its start-map cropland is labelled with the parent classes "CRP|ARA" and "CRP|PRM",
# while MAGNET's targets name only their sub-classes ("CRP|ARA|WHT", "CRP|PRM|FRU", ...).
# An exact class match left that cropland as model land (58,473 km2), so the UK got a
# BII from its cropland alone. The class hierarchy now decides, with no list of classes.
# =============================================================================
suppressMessages(library(data.table))

# Load only the outside-model functions of aux_codes.R (sourcing it whole loads the engine)
exprs <- parse("scripts/core/aux_codes.R", keep.source = FALSE)
want <- c("outside_model_primary", "outside_model_is_endogenous", "relabel_outside_model",
          "keep_outside_model_zones", "outside_model_zone_ids", "check_outside_model_zones")
for (e in exprs) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% want)
    eval(e, envir = globalenv())
}
stopifnot(all(vapply(want, exists, logical(1))))

n_fail <- 0L
ok <- function(lbl, cond) {
  if (!isTRUE(cond)) n_fail <<- n_fail + 1L
  cat(sprintf("  [%s] %s\n", if (isTRUE(cond)) "PASS" else "FAIL", lbl))
}

# MAGNET-like target classes: crops only at sub-class level, the rest at level 1 or 2
magnet_endo <- c("CRP|ARA|WHT", "CRP|ARA|CGR", "CRP|ARA|OSD", "CRP|PRM|FRU", "CRP|PRM|NUT",
                 "FOR|MAN", "FOR|PRIM", "GRS", "OLD", "OLD|FOR", "ONV", "BUI")
coverage <- data.table(Ns_reg = c("DEU", "GBR", "IRL", "SLV"),
                       sm_area = c(357000, 244000, 70000, 50),
                       tg_area = c(357000, NA, 70000, 4000),
                       status  = c("harmonized", "no_target_kept_as_other", "harmonized", "kept_as_other"))

cat("\n1. A zone without targets: parent classes of target classes become _other (UK case)\n")
uk <- data.table(Ns_reg = "GBR", lu_class = c("CRP|ARA", "CRP|PRM", "GRS", "FOR|MAN", "ONV", "OLD", "BUI"),
                 area_km2 = c(58473, 354, 93459, 29177, 26365, 5065, 20026))
r <- keep_outside_model_zones(uk, coverage, "lu_class", endogenous = magnet_endo, handling = "other")
ok("CRP|ARA -> CRP_other", r[area_km2 == 58473, lu_class] == "CRP_other")
ok("CRP|PRM -> CRP_other", r[area_km2 == 354, lu_class] == "CRP_other")
ok("every class of GBR ends in _other", all(endsWith(r$lu_class, "_other")))
ok("area unchanged", isTRUE(all.equal(sum(r$area_km2), sum(uk$area_km2))))
ok("the input table is not modified", !any(endsWith(uk$lu_class, "_other")))
ok("check_outside_model_zones passes", isTRUE(check_outside_model_zones(r, coverage, "lu_class", "other")))

cat("\n2. The old exact match would have failed the check (the check catches the defect)\n")
old <- copy(uk)
old[lu_class %in% magnet_endo, lu_class := paste0(sub("[_|].*$", "", lu_class), "_other")]
msg <- tryCatch({ check_outside_model_zones(old, coverage, "lu_class", "other"); "" }, error = conditionMessage)
ok("stops", nzchar(msg))
ok("names the zone and both classes", grepl("GBR", msg) && grepl("CRP\\|ARA", msg) && grepl("CRP\\|PRM", msg))

cat("\n3. Descendants of a target class are endogenous too; unrelated classes are not\n")
e <- outside_model_is_endogenous(c("CRP", "CRP|ARA", "CRP|ARA|WHT", "CRP|ARA|WHT|DUR", "FOR", "OLD|FOR|X",
                                   "WAT", "CRPX", "CRP|AR", NA, ""), magnet_endo)
ok("ancestors CRP, CRP|ARA, FOR are endogenous", all(e[c(1, 2, 5)]))
ok("exact and descendant classes are endogenous", all(e[c(3, 4, 6)]))
ok("WAT, CRPX and CRP|AR (no path match) are not", !any(e[7:9]))
ok("NA and empty are not", !any(e[10:11]))

cat("\n4. Class names without '|' match exactly, as before (CAPRI pipelines)\n")
capri_endo <- c("Cropland_arable_barley", "Grassland", "Forests_SR")
e2 <- outside_model_is_endogenous(c("Cropland_arable", "Cropland_arable_barley", "Grassland", "Waterbodies"), capri_endo)
ok("only the exact names", identical(e2, c(FALSE, TRUE, TRUE, FALSE)))

cat("\n5. Zones in the model are untouched; skipped zones follow `handling`\n")
mix <- data.table(Ns_reg = c("DEU", "DEU", "SLV", "SLV"), lu_class = c("CRP|ARA", "GRS", "CRP|ARA", "GRS"), area_km2 = 1:4)
k_other <- keep_outside_model_zones(mix, coverage, "lu_class", magnet_endo, handling = "other")
k_keep  <- keep_outside_model_zones(mix, coverage, "lu_class", magnet_endo, handling = "keep")
ok("DEU keeps its classes", identical(k_other[Ns_reg == "DEU", lu_class], c("CRP|ARA", "GRS")))
ok("handling = other: the skipped sliver SLV becomes _other", all(endsWith(k_other[Ns_reg == "SLV", lu_class], "_other")))
ok("handling = keep: SLV keeps its classes", identical(k_keep[Ns_reg == "SLV", lu_class], c("CRP|ARA", "GRS")))
ok("check passes for handling = keep (SLV is in the model then)",
   isTRUE(check_outside_model_zones(k_keep, coverage, "lu_class", "keep")))

cat("\n6. Classes declared exogenous may stay in an outside-model zone\n")
wat <- data.table(Ns_reg = "GBR", lu_class = c("CRP_other", "WAT"), area_km2 = c(1, 2))
ok("WAT not declared: stops", inherits(tryCatch(check_outside_model_zones(wat, coverage, "lu_class", "other"), error = identity), "error"))
ok("WAT declared exogenous: passes", isTRUE(check_outside_model_zones(wat, coverage, "lu_class", "other", exogenous = "WAT")))

cat(sprintf("\n%s\n", if (n_fail == 0L) "ALL PASS" else sprintf("%d FAILED", n_fail)))
if (n_fail > 0L) quit(status = 1L)
