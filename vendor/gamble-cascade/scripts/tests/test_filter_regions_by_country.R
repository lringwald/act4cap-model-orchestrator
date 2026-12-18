# =============================================================================
# .filter_regions_by_country: country scoping across both key vocabularies
# =============================================================================
#   Rscript scripts/tests/test_filter_regions_by_country.R      (from the repo root)
#
# Case 2 is the one that must keep passing: a name-keyed model (GLOBIOM/AGMIP) has to resolve on the
# exact-match branch and never reach prefix matching, so this change cannot alter its scoping.
# =============================================================================
suppressMessages(library(data.table))
src <- readLines("scripts/process_lu_downscaling.R")
i0 <- grep("^[.]filter_regions_by_country <- function", src)[1]
i1 <- i0 + which(trimws(src[i0:length(src)]) == "}")[1] - 1
eval(parse(text = paste(src[i0:i1], collapse = "\n")), envir = globalenv())

ok <- function(lbl, cond) cat(sprintf("  [%s] %s\n", if (isTRUE(cond)) "PASS" else "FAIL", lbl))

cat("\n1. CAPRI: region CODES, filter is the country code (BMLEH)\n")
capri <- data.table(Ns_reg = c("DE11","DE12","DE2","FR10","AT12"), v = 1:5)
r <- .filter_regions_by_country(capri, "Ns_reg", "DE", quiet = TRUE)
ok("DE -> the 3 DE regions, nothing else", nrow(r) == 3 && all(startsWith(r$Ns_reg, "DE")))

cat("\n2. GLOBIOM: country NAMES, exact branch -- must be unchanged\n")
glob <- data.table(GLOB_country = c("Germany","France","Austria"), v = 1:3)
r2 <- .filter_regions_by_country(glob, "GLOB_country", "Germany", quiet = TRUE)
ok("Germany -> 1 row, exact match", nrow(r2) == 1 && r2$GLOB_country == "Germany")
ok("no prefix bleed (Austria not caught by 'A')",
   nrow(.filter_regions_by_country(glob, "GLOB_country", c("France"), quiet = TRUE)) == 1)

cat("\n3. several codes at once\n")
r3 <- .filter_regions_by_country(capri, "Ns_reg", c("DE","FR"), quiet = TRUE)
ok("DE+FR -> 4 rows", nrow(r3) == 4)

cat("\n4. NULL / absent column -> untouched\n")
ok("NULL filter", nrow(.filter_regions_by_country(capri, "Ns_reg", NULL)) == 5)
ok("absent column", nrow(.filter_regions_by_country(capri, "nope", "DE")) == 5)

cat("\n5. no match is an ERROR, never an empty table\n")
e <- tryCatch({ .filter_regions_by_country(capri, "Ns_reg", "Germany"); "no error" },
              error = function(e) conditionMessage(e))
ok("'Germany' against CAPRI codes errors loudly", grepl("matches no value", e))
ok("  and says what the column looks like", grepl("DE11", e))
