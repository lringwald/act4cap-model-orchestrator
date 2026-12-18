# =============================================================================
# .resolve_region_betas: which betas apply to which region
# =============================================================================
#   Rscript scripts/tests/test_resolve_region_betas.R      (from the repo root)
#
# Guards the hierarchical beta keying in cascade-core. The cases that MUST keep passing are 3 and 4:
# they assert that a model with a country column or region-level betas never reaches the new
# hierarchical branch, so this change cannot alter GLOBIOM/AGMIP/BIOCLIMA behaviour.
# Case 7 needs the BMLEH betas and is skipped when they are absent.
# =============================================================================
suppressMessages(library(data.table))
src <- readLines("external/cascade-core/R/execute_luc_downscaling.R")
i0 <- grep("^[.]resolve_region_betas <- function", src)[1]
i1 <- grep("^[.]cascade_beta_state <- new[.]env", src)[1]
eval(parse(text = paste(src[i0:i1], collapse = "\n")), envir = globalenv())

ok <- function(lbl, cond) cat(sprintf("  [%s] %s\n", if (isTRUE(cond)) "PASS" else "FAIL", lbl))

cat("\n1. BMLEH: country-keyed betas (group), region is finer CAPRI_NUTS\n")
b <- data.table(group = c("DE","FR","AT"), to_class = "X", ks = "k", value = 1:3)
r <- .resolve_region_betas(b, "DE11")
ok("region DE11 -> group DE only", nrow(r) == 1 && r$group == "DE")
r2 <- .resolve_region_betas(b, "FR10")
ok("region FR10 -> group FR only", nrow(r2) == 1 && r2$group == "FR")

cat("\n2. longest prefix wins over shorter\n")
b2 <- data.table(group = c("DE","DE1","DE11"), to_class = "X", ks = "k", value = 1:3)
ok("DE11 -> DE11", .resolve_region_betas(b2, "DE11")$group == "DE11")
ok("DE12 -> DE1 ", .resolve_region_betas(b2, "DE12")$group == "DE1")
ok("DE21 -> DE  ", .resolve_region_betas(b2, "DE21")$group == "DE")

cat("\n3. GLOBIOM path (country_col present) must be UNCHANGED\n")
bg <- data.table(GLOB_country = c("Austria","Germany"), to_class = "X", ks = "k", value = 1:2)
rg <- .resolve_region_betas(bg, "AT12", country_col = "GLOB_country", temp_country = "Austria")
ok("country_col branch fires, not prefix", nrow(rg) == 1 && rg$GLOB_country == "Austria")

cat("\n4. .REGION_ID. present -> exact region match\n")
br <- data.table(.REGION_ID. = c("DE11","DE12"), to_class = "X", ks = "k", value = 1:2)
ok("exact region", nrow(.resolve_region_betas(br, "DE12")) == 1)

cat("\n5. no key matches -> historical behaviour (all betas)\n")
bn <- data.table(group = c("PL","CZ"), to_class = "X", ks = "k", value = 1:2)
rn <- suppressWarnings(.resolve_region_betas(bn, "DE11"))
ok("returns ALL betas unchanged", nrow(rn) == 2)

cat("\n6. name-based keys, no country_col -> no false prefix match\n")
bx <- data.table(group = c("Austria","Germany"), to_class = "X", ks = "k", value = 1:2)
rx <- suppressWarnings(.resolve_region_betas(bx, "DE11"))
ok("falls through to all (no bogus match)", nrow(rx) == 2)

cat("\n7. real BMLEH betas: 35 country groups vs a CAPRI_NUTS region\n")
.bpath <- sort(Sys.glob("results/gamble_model/BMLEH_Los1_CAPRI/prior_*/beta_rotated.rds"), decreasing = TRUE)
if (!length(.bpath)) {
  cat("  [SKIP] no beta_rotated.rds under results/gamble_model/BMLEH_Los1_CAPRI/\n")
} else {
bb <- readRDS(.bpath[1]); setDT(bb)
sub <- bb[ks == "intercept"]
rr <- .resolve_region_betas(sub, "DE11")
ok(sprintf("DE11 -> %d group(s): %s", uniqueN(rr$group), paste(unique(rr$group), collapse = ",")),
   uniqueN(rr$group) == 1 && unique(rr$group) == "DE")
ok(sprintf("rows %s -> %s (was pooling all 35 groups)", format(nrow(sub), big.mark=","), format(nrow(rr), big.mark=",")),
   nrow(rr) < nrow(sub))
}
