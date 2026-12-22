# Regression test: in a 10 km cell shared by two regions, natural land converted in one region must not cancel
# abandonment in the other. SYNTHETIC fixture with hand-computed answers. Run from the package root:
#   Rscript tests/test_get_abdlnd_border_cell.R
# Old code (natlnd_converted summed over the cell, joined to every region's row): AbnCrpLnd in DEU = 5, not 10.
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(stringr) })
pkgload::load_all(".", quiet = TRUE)

# Cell 1 lies in DEU (60 km2) and AUT (40 km2).
# DEU: 2030 CRP|ARA 40, ONV 20; 2040 10 km2 CRP|ARA -> ONV (abandonment), no conversion of natural land.
# AUT: 2030 ONV 30, GRS 10;      2040 5 km2 ONV -> CRP|ARA (conversion of natural land), no abandonment.
d <- tribble(
  ~from_class, ~to_class, ~Ns_reg, ~year, ~ns, ~value,
  "CRP|ARA", "CRP|ARA", "DEU", 2030, 1, 40,
  "ONV",     "ONV",     "DEU", 2030, 1, 20,
  "CRP|ARA", "CRP|ARA", "DEU", 2040, 1, 30,
  "CRP|ARA", "ONV",     "DEU", 2040, 1, 10,
  "ONV",     "ONV",     "DEU", 2040, 1, 20,
  "ONV",     "ONV",     "AUT", 2030, 1, 30,
  "GRS",     "GRS",     "AUT", 2030, 1, 10,
  "ONV",     "ONV",     "AUT", 2040, 1, 25,
  "ONV",     "CRP|ARA", "AUT", 2040, 1,  5,
  "GRS",     "GRS",     "AUT", 2040, 1, 10
)
r <- suppressWarnings(suppressMessages(get_abdlnd(d, LUmapping = "AGMIP")))
v <- function(reg, lc, yr = 2040) sum(r$value[r$REGION == reg & r$LC == lc & r$times == yr])

n_ok <- 0L
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); n_ok <<- n_ok + 1L; cat("  ok -", msg, "\n") }
print(as.data.frame(r %>% filter(times == 2040) %>% arrange(REGION, LC)))
check(isTRUE(all.equal(v("DEU", "AbnCrpLnd"), 10)), "DEU: 10 km2 abandoned cropland, not reduced by AUT's conversion")
check(isTRUE(all.equal(v("DEU", "ONV"), 20)), "DEU: ONV = 30 - 10 abandoned = 20")
check(v("AUT", "AbnCrpLnd") == 0, "AUT: no abandoned cropland")
check(isTRUE(all.equal(v("AUT", "ONV"), 25)), "AUT: ONV 25")
check(all(r$value >= 0), "no negative areas")
for (reg in c("DEU", "AUT")) for (yr in c(2020, 2030, 2040)) {
  tot <- sum(r$value[r$REGION == reg & r$times == yr]); exp <- c(DEU = 60, AUT = 40)[[reg]]
  check(isTRUE(all.equal(tot, exp)), sprintf("%s %d: area conserved (%g)", reg, yr, exp))
}
cat(sprintf("All %d checks passed (synthetic fixture).\n", n_ok))
