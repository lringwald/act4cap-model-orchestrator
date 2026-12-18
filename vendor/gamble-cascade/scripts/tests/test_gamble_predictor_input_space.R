#!/usr/bin/env Rscript
# =============================================================================
# test_gamble_predictor_input_space.R -- input space for units without a design row (REAL data)
# =============================================================================
#   Rscript scripts/tests/test_gamble_predictor_input_space.R
#
# Uses the configured (LAMASUS_GLOBIOM) predictor, design and input space. Checks:
#  1. the file: hash = provenance, built from this design and predictor, rebuild verified against the design
#     (max relative difference <= 1e-6 on every design unit), no NA, no unit that is also a design unit;
#  2. soil fallback: the zero row is neutral. For filled units, utilities with the soil blocks at 0 equal those
#     with a UNIFORM composition (1/K) per block (zero-sum coding), and differ from those with the design-mean
#     composition (which would inject an "average soil" signal);
#  3. continuous fallback: every filled value equals the design mean over the design rows with data
#     (yield: not 0/0; GDP/Pop: > 0; others: all rows), recomputed here from the design;
#  4. flags: n_filled = number of fill_* flags; Cyprus and Malta units carry fill_OC_TOP/ROO/AWC_TOP/VS.
# =============================================================================
suppressMessages(library(data.table))
source(file.path("scripts", "gamble_core", "gamble_predictor_integration.R"))
source(file.path("pipelines", "LAMASUS_GLOBIOM", "config.R"))
pcfg <- current_model_cfg$gamble_predictor
ok <- TRUE
chk <- function(nm, cond, det = "") { cat(sprintf("  [%s] %-78s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", nm, det)); if (!isTRUE(cond)) ok <<- FALSE }

code <- load_gamble_predictor_code(pcfg$code_dir)
pred <- readRDS(pcfg$path); des <- readRDS(pcfg$design)
ins <- read_predictor_input_space(pcfg$input_space_dir, pcfg$input_space_sha256, gp_sha256_file(pcfg$design), gp_sha256_file(pcfg$path))
S <- ins$data; cols <- pred$input_cols
cat(sprintf("input space: %d units, %s\n", nrow(S), ins$path))

# ---- 1. the file ----
chk("1a. rebuild verified against the design (max rel diff <= 1e-6)", ins$verification$max_rel_diff <= 1e-6,
    sprintf("%.2e over %d design units", ins$verification$max_rel_diff, ins$verification$design_units))
chk("1b. no NA covariates", !S[, anyNA(.SD), .SDcols = cols])
chk("1c. no unit is also a design unit", !any(S$ns %in% des$row_ID))

# ---- 2. soil fallback is neutral ----
soil_blocks <- pred$const_sum_blocks[intersect(c("OC_TOP", "ROO", "AWC_TOP", "VS"), names(pred$const_sum_blocks))]
filled <- S[Reduce(`&`, lapply(paste0("fill_", names(soil_blocks)), function(f) get(f)))]
chk("2a. there are units with every soil block filled", nrow(filled) > 0, sprintf("%d units", nrow(filled)))
nd <- as.data.frame(filled[1:min(50, nrow(filled))])
nd[[pred$groups$col]] <- "TEST_UNSEEN"
for (j in c(pred$nbhd_lag$cols, pred$nbhd_lag$nodata_col)) nd[[j]] <- 0
MM <- mundlak_group_means(pred, nd)
U0 <- predict(pred, nd, stat = "mean", output = "utility", mundlak_means = MM, unseen = "pooled")
nu <- nd; for (b in names(soil_blocks)) for (cc in soil_blocks[[b]]) nu[[cc]] <- 1 / length(soil_blocks[[b]])
Uu <- predict(pred, nu, stat = "mean", output = "utility", mundlak_means = MM, unseen = "pooled")
d_unif <- max(abs((U0 - rowMeans(U0)) - (Uu - rowMeans(Uu))))
chk("2b. zero soil row == uniform composition (class-centred utilities)", d_unif < 1e-8, sprintf("max |d| %.1e", d_unif))
nm <- nd; for (b in names(soil_blocks)) for (cc in soil_blocks[[b]]) nm[[cc]] <- mean(des$X_mat[, cc])
Um <- predict(pred, nm, stat = "mean", output = "utility", mundlak_means = MM, unseen = "pooled")
d_mean <- max(abs((U0 - rowMeans(U0)) - (Um - rowMeans(Um))))
chk("2c. design-mean composition would NOT be neutral (it shifts utilities)", d_mean > 1e-3, sprintf("max |d| %.3f nats", d_mean))

# ---- 3. continuous fallback = design mean over rows with data ----
D <- as.data.table(des$X_mat[, cols])
data_rows <- function(cn) {
  if (cn %in% c("yield_level", "yield_response")) return(!(D$yield_level == 0 & D$yield_response == 0))
  if (cn %in% c("log1p_GDP", "log1p_Pop")) return(D[[cn]] > 0)
  rep(TRUE, nrow(D))
}
cont_fill <- intersect(sub("^fill_", "", grep("^fill_", names(S), value = TRUE)), setdiff(cols, unlist(soil_blocks)))
for (cn in cont_fill) {
  f <- S[[paste0("fill_", cn)]]; want <- mean(D[[cn]][data_rows(cn)])
  chk(sprintf("3. %s: %d filled units = design mean over rows with data", cn, sum(f)), all(abs(S[[cn]][f] - want) < 1e-12),
      sprintf("%.4f", want))
}

# ---- 4. flags ----
fc <- grep("^fill_", names(S), value = TRUE)
chk("4a. n_filled = number of fill flags", all(S$n_filled == rowSums(S[, ..fc])))
cm <- S[sub("^[0-9]+_", "", ns) %like% "^(CY|MT)"]
chk("4b. every Cyprus/Malta unit has the soil blocks filled", nrow(cm) > 0 && cm[, all(fill_OC_TOP & fill_ROO & fill_AWC_TOP & fill_VS)],
    sprintf("%d units", nrow(cm)))
cat(if (ok) "\nALL PASS\n" else "\nSOME CHECKS FAILED\n")
if (!ok) quit(status = 1)
