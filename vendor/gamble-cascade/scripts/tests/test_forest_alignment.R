# Regression test: G4M forest grid aligned to main GLOBIOM's existing forest (forest_alignment.R).
# Synthetic fixture. Run from the repository root: Rscript scripts/tests/test_forest_alignment.R
suppressMessages(library(data.table))
source(file.path("pipelines", "LAMASUS_GLOBIOM", "forest_alignment.R"))
n_fail <- 0L
check <- function(what, ok) { cat(if (isTRUE(ok)) "PASS" else "FAIL", what, "\n"); if (!isTRUE(ok)) n_fail <<- n_fail + 1L }

# 1 km mapping: LUID L1 = cells A (60 px) + B (40 px); L2 = cell C (50 px); L3 = cell D (10 px), no G4M data
mg <- rbindlist(list(
  data.table(GLOB_country = "X", GLOB_LUID = "L1", GLOB_ColRow30 = "CR_A", TERRA_GLOBIOM = TRUE, fractional_area = rep(1, 60)),
  data.table(GLOB_country = "X", GLOB_LUID = "L1", GLOB_ColRow30 = "CR_B", TERRA_GLOBIOM = TRUE, fractional_area = rep(1, 40)),
  data.table(GLOB_country = "X", GLOB_LUID = "L2", GLOB_ColRow30 = "CR_C", TERRA_GLOBIOM = TRUE, fractional_area = rep(1, 50)),
  data.table(GLOB_country = "X", GLOB_LUID = "L3", GLOB_ColRow30 = "CR_D", TERRA_GLOBIOM = TRUE, fractional_area = rep(1, 10))))
cm <- g4m_cell_luid_map(mg)
check("cell map: 4 cells with pixel areas", nrow(cm) == 4 && cm[GLOB_ColRow30 == "CR_A", cell_area_km2] == 60)

# base-year land cover: L1 forest 50 (+ SR 5, ignored), L2 forest 80, L3 forest 7
lc <- data.table(GLOB_country = "X", GLOB_LUID = c("L1", "L1", "L1", "L2", "L3"), GLOB_AEZ = "TEMP",
                 GLOB_lu_class = c("Forests", "Forests_primary", "Forests_SR", "Forests", "Forests"), GLOB_area_km2 = c(40, 10, 5, 80, 7))
ref <- forest_reference_luid(lc)
check("reference excludes Forests_SR", ref[GLOB_LUID == "L1", ref_km2] == 50)

# G4M: L1 has 100 (above reference: scale by 0.5), L2 has 60 in 2000 and 50 in 2010 (below: Forests_other 20 / 30)
g4m <- data.table(GLOB_country = "X", GLOB_ColRow30 = c("CR_A", "CR_B", "CR_A", "CR_B", "CR_C", "CR_C"),
                  GLOBFOR_lum_class = c("Forests_MI", "Forests_LI", "Forests_MI", "Forests_LI", "Forests_HIG", "Forests_HIG"),
                  MacroScen = "SSP2", LAMAScen = "CP", year = c(2000L, 2000L, 2010L, 2010L, 2000L, 2010L),
                  GLOB_area_km2 = c(70, 30, 60, 40, 60, 50))
res <- align_g4m_forest_to_reference(g4m, ref, cm)
tg <- res$targets
check("G4M above reference: scaled down, management split kept",
      isTRUE(all.equal(tg[GLOB_ColRow30 == "CR_A" & year == 2000, GLOB_area_km2], 35)) &&
      isTRUE(all.equal(tg[GLOB_ColRow30 == "CR_B" & year == 2010, GLOB_area_km2], 20)) &&
      nrow(tg[GLOB_ColRow30 %in% c("CR_A", "CR_B") & GLOBFOR_lum_class == "Forests_other"]) == 0)
check("G4M below reference: G4M kept, gap is Forests_other (2000: 20, 2010: 30)",
      isTRUE(all.equal(tg[GLOB_ColRow30 == "CR_C" & GLOBFOR_lum_class == "Forests_HIG" & year == 2010, GLOB_area_km2], 50)) &&
      isTRUE(all.equal(tg[GLOB_ColRow30 == "CR_C" & GLOBFOR_lum_class == "Forests_other", GLOB_area_km2], c(20, 30))))
check("LUID without G4M data: whole reference is Forests_other in its cell",
      isTRUE(all.equal(tg[GLOB_ColRow30 == "CR_D" & GLOBFOR_lum_class == "Forests_other", sort(GLOB_area_km2)], c(7, 7))))
tot <- merge(tg, cm[, .(GLOB_country, GLOB_ColRow30, GLOB_LUID)], by = c("GLOB_country", "GLOB_ColRow30"))[, .(a = sum(GLOB_area_km2)), by = .(GLOB_LUID, year)]
check("every LUID carries its reference in every year (closed for the management transitions)",
      isTRUE(all.equal(tot[order(GLOB_LUID, year), a], c(50, 50, 80, 80, 7, 7))))
check("diagnostics: scaled-down and Forests_other areas",
      isTRUE(all.equal(res$diag[year == 2000, c(scaled_down_km2, forests_other_km2)], c(50, 27))))

# Forests_other split by cell land area within a LUID
g4m2 <- data.table(GLOB_country = "X", GLOB_ColRow30 = "CR_A", GLOBFOR_lum_class = "Forests_MI", MacroScen = "SSP2", LAMAScen = "CP", year = 2000L, GLOB_area_km2 = 30)
t2 <- align_g4m_forest_to_reference(g4m2, ref[GLOB_LUID == "L1"], cm)$targets
check("Forests_other split 60:40 over the LUID's cells by land area",
      isTRUE(all.equal(t2[GLOBFOR_lum_class == "Forests_other"][order(GLOB_ColRow30), GLOB_area_km2], c(12, 8))))

# contracts
g4m3 <- copy(g4m2)[, GLOBFOR_lum_class := "Forests_unmanaged"]
check("G4M area in Forests_unmanaged (reserved for afforestation) stops",
      inherits(try(align_g4m_forest_to_reference(g4m3, ref, cm), silent = TRUE), "try-error"))
mg_bad <- rbind(mg, data.table(GLOB_country = "X", GLOB_LUID = "L2", GLOB_ColRow30 = "CR_A", TERRA_GLOBIOM = TRUE, fractional_area = 1))
check("a cell in two LUIDs stops", inherits(try(g4m_cell_luid_map(mg_bad), silent = TRUE), "try-error"))

cat(if (n_fail == 0) "ALL PASS\n" else sprintf("%d FAILED\n", n_fail))
quit(status = if (n_fail == 0) 0 else 1)
