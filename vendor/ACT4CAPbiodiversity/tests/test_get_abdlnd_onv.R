# Regression test: abandonment is counted on ONV (the AgMIP transition sink), OLD stays static.
# SYNTHETIC fixture with hand-computed answers. Run from the package root:
#   Rscript tests/test_get_abdlnd_onv.R
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(stringr) })
pkgload::load_all(".", quiet = TRUE)

# One pixel, 100 km2. 2030: CRP|ARA 40, ONV 30, OLD 5, GRS 25. 2040: 10 km2 CRP|ARA -> ONV.
d <- tribble(
  ~from_class, ~to_class, ~Ns_reg, ~year, ~ns, ~value,
  "CRP|ARA", "CRP|ARA", "DEU", 2030, 1, 40,
  "ONV",     "ONV",     "DEU", 2030, 1, 30,
  "OLD",     "OLD",     "DEU", 2030, 1,  5,
  "GRS",     "GRS",     "DEU", 2030, 1, 25,
  "CRP|ARA", "CRP|ARA", "DEU", 2040, 1, 30,
  "CRP|ARA", "ONV",     "DEU", 2040, 1, 10,
  "ONV",     "ONV",     "DEU", 2040, 1, 30,
  "OLD",     "OLD",     "DEU", 2040, 1,  5,
  "GRS",     "GRS",     "DEU", 2040, 1, 25
)
r <- suppressWarnings(suppressMessages(get_abdlnd(d, LUmapping = "AGMIP")))
y <- r %>% filter(times == 2040) %>% group_by(LC) %>% summarise(value = sum(value), n = n(), .groups = "drop")
get_v <- function(lc) { v <- y$value[y$LC == lc]; if (length(v) == 0) 0 else v }

n_ok <- 0L
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg, call. = FALSE); n_ok <<- n_ok + 1L; cat("  ok -", msg, "\n") }
print(as.data.frame(y))
check(isTRUE(all.equal(get_v("AbnCrpLnd"), 10)), "CRP|ARA -> ONV counts as abandoned cropland (10)")
check(isTRUE(all.equal(get_v("ONV"), 30)), "ONV = 40 - 10 abandoned = 30")
check(sum(y$LC == "ONV") == 1 && y$n[y$LC == "ONV"] == 1, "ONV appears once (no second ONV row built from OLD)")
check(isTRUE(all.equal(get_v("OLD"), 5)), "OLD kept as its own static class (5)")
check(isTRUE(all.equal(sum(y$value), 100)), "pixel total conserved (100)")
cat(sprintf("All %d checks passed (synthetic fixture).\n", n_ok))
