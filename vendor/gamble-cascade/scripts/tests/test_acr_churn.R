# Regression test: gross cropland churn in the crop-system transitions (pipelines/LAMASUS_GLOBIOM/acr_churn.R).
# Synthetic fixture. Run from the repository root: Rscript scripts/tests/test_acr_churn.R
suppressMessages({ library(data.table); devtools::load_all("external/cascade-core", quiet = TRUE) })
source(file.path("pipelines", "LAMASUS_GLOBIOM", "acr_churn.R"))
n_fail <- 0L
check <- function(what, ok) { cat(if (isTRUE(ok)) "PASS" else "FAIL", what, "\n"); if (!isTRUE(ok)) n_fail <<- n_fail + 1L }
grp <- c("GLOB_country", "GLOB_LUID", "GLOB_AEZ", "scenario", "year")

# group G1: wheat 10 -> 12, barley 8 -> 6 (net: crop classes unchanged in total); GLOBIOM: 5 in, 5 out (gross churn)
# group G2: no crop area at all, but GLOBIOM reports 3 in and 3 out (real conflict)
mk <- function(lu, lag, cur, m_in, m_out, luid) {
  d <- data.table(GLOB_country = "X", GLOB_LUID = luid, GLOB_AEZ = "TEMP", scenario = "CP", year = 2020L, lu = lu,
                  area_t_lag = lag, area_t = cur, macro_inflow = m_in, macro_outflow = m_out)
  d[, value := pmin(area_t, area_t_lag)][, `:=`(area_t_lag = area_t_lag - value, area_t = area_t - value)][]
}
dt <- rbind(mk(c("Cropland_HI_Whea", "Cropland_HI_Barl"), c(10, 8), c(12, 6), 5, 5, "G1"),
            mk("Cropland_HI_Whea", 0, 0, 3, 3, "G2"))

fit <- function(d) {
  f <- rbind(d[, .(lu, value = area_t_lag)], data.table(lu = "NODATA", value = d$macro_inflow[1]))[value > 0]
  t <- rbind(d[, .(lu, value = area_t)], data.table(lu = "NODATA", value = d$macro_outflow[1]))[value > 0]
  pr <- CJ(from_class = unique(c(f$lu, t$lu)), to_class = unique(c(f$lu, t$lu)))[, value := 1][from_class == "NODATA" & to_class == "NODATA", value := 0]
  attr(suppressWarnings(solve_gross_transitions(f, t, prior = pr, keep_areas = "both")), "ipf_diagnostics")
}
check("old logic: gross churn with NODATA on both sides is infeasible", !fit(dt[GLOB_LUID == "G1"])$feasible)

res <- acr_release_stays(dt, grp)
g1 <- res$dt[GLOB_LUID == "G1"]
check("excess = gross outflow - net decreases (5 - 2 = 3); 1.5 x excess released from stays", isTRUE(all.equal(res$diag[GLOB_LUID == "G1", c(excess, release, gap)], c(3, 4.5, 0))))
check("stays released in proportion (wheat 10, barley 6 of 16)", isTRUE(all.equal(g1[order(lu), c(6, 10) - value], c(4.5 * 6 / 16, 4.5 * 10 / 16))))
check("area of each crop class conserved (stays + residual = original lag and current)",
      isTRUE(all.equal(g1[order(lu), value + area_t_lag], c(8, 10))) && isTRUE(all.equal(g1[order(lu), value + area_t], c(6, 12))))
d1 <- fit(g1); print(d1)
check("after release: feasible and converged", d1$feasible && d1$converged)

g2 <- res$dt[GLOB_LUID == "G2"]
check("no crop stock: whole excess is a gap, gross flows reduced on both sides", isTRUE(all.equal(res$diag[GLOB_LUID == "G2", c(release, gap, gap_in, gap_out)], c(0, 3, 3, 3))) &&
      g2$macro_inflow[1] == 0 && g2$macro_outflow[1] == 0)
dt3 <- mk("Cropland_HI_Whea", 1, 1, 4, 4, "G3")
r3 <- acr_release_stays(dt3, grp)
check("partial: stays 1 released, gap 3, net kept", isTRUE(all.equal(r3$diag[, c(release, gap)], c(1, 3))) &&
      isTRUE(all.equal(r3$dt[, c(macro_inflow, macro_outflow)], c(1, 1))))
check("partial: feasible after release and gap", fit(r3$dt)$feasible)
dt4 <- mk("Cropland_HI_Whea", 10, 12, 2, 0, "G4")
check("no churn excess (outflow within net decrease): unchanged", nrow(acr_release_stays(dt4, grp)$diag) == 0)

# pass-through: G2 (no crop stock, gap 3): GLOBIOM inflow from Natural (2/3) and Pasture (1/3), outflow to Forests (1/2)
# and Natural (1/2) -> Natural->Forests 1, Pasture->Forests 0.5, Pasture->Natural 0.5; Natural->Natural 1 cancels
src <- data.table(GLOB_country = "X", GLOB_LUID = "G2", GLOB_AEZ = "TEMP", scenario = "CP", year = 2020L,
                  from_class = c("Natural_unmanaged", "Pasture"), share = c(2, 1) / 3)
dst <- data.table(GLOB_country = "X", GLOB_LUID = "G2", GLOB_AEZ = "TEMP", scenario = "CP", year = 2020L,
                  to_class = c("Forests_unmanaged", "Natural_unmanaged"), share = c(0.5, 0.5))
pt <- acr_pass_through(res$diag, src, dst, grp)
fl <- pt$flows[order(from_class, to_class)]
check("pass-through flows source -> destination by GLOBIOM's shares",
      isTRUE(all.equal(fl$value, c(1, 0.5, 0.5))) && identical(fl$to_class, c("Forests_unmanaged", "Forests_unmanaged", "Natural_unmanaged")))
check("pass-through: source = destination cancels, whole gap routed, nothing unrouted",
      isTRUE(all.equal(pt$diag[GLOB_LUID == "G2", c(routed, unrouted)], c(3, 0))) && nrow(fl[from_class == to_class]) == 0)
check("pass-through: group without shares stays unrouted", isTRUE(all.equal(acr_pass_through(r3$diag, src, dst, grp)$diag$unrouted, 3)))

cat(if (n_fail == 0) "ALL PASS\n" else sprintf("%d FAILED\n", n_fail))
quit(status = if (n_fail == 0) 0 else 1)
