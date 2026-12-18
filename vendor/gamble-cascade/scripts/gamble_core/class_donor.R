# ---------------------------------------------------------------
# class_donor.R -- donor-class resolution by token similarity
# ---------------------------------------------------------------
# One implementation, used by process_prior_models.R (legacy betas) and by the gamble_predictor
# class map (gamble_predictor_integration.R). Moved here unchanged from process_prior_models.R
# (2026-12-01) so both prior paths resolve donors with the same rule.

#' Token similarity: exact match (1), shared prefix of >= 2 chars covering
#' the shorter token (0.6, catches organic/sub-type markers HIO~HI, IRO~IR),
#' configured semantic equivalence incl. prefix membership (0.5, HI~IR and
#' IRO~HI via the IR prefix).
.tok_sim <- function(a, b, equiv_sets) {
  if (a == b) return(1)
  n <- min(nchar(a), nchar(b))
  if (n >= 2 && substr(a, 1, n) == substr(b, 1, n)) return(0.6)
  for (es in equiv_sets) {
    in_set <- function(x) x %in% es ||
      any(vapply(es, function(e) nchar(e) >= 2 && substr(x, 1, nchar(e)) == e, logical(1)))
    if (in_set(a) && in_set(b)) return(0.5)
  }
  0
}

#' Automatically resolve a donor beta class for a target class with no direct
#' estimate: candidates must share the base LU family (first token); remaining
#' tokens are greedily paired by .tok_sim and unmatched tokens penalized. The
#' donor with highest positive token similarity is selected. If no specific
#' sub-token evidence matches, falls back to the exact family base name or any
#' available family members.
resolve_class_donor <- function(cls, available, equiv_sets = list()) {
  if (cls %in% available) return(cls)
  t_toks <- strsplit(cls, "_", fixed = TRUE)[[1]]
  best <- NA_character_
  best_score <- -Inf
  for (a in setdiff(unique(available), cls)) {
    a_toks <- strsplit(a, "_", fixed = TRUE)[[1]]
    if (a_toks[1] != t_toks[1]) next   # never borrow across LU families
    rt <- t_toks[-1]; ra <- a_toks[-1]
    score <- 1
    while (length(rt) > 0 && length(ra) > 0) {
      sims <- outer(rt, ra, Vectorize(function(x, y) .tok_sim(x, y, equiv_sets)))
      m <- which(sims == max(sims), arr.ind = TRUE)[1, , drop = TRUE]
      if (sims[m[1], m[2]] <= 0) break
      score <- score + sims[m[1], m[2]]
      rt <- rt[-m[1]]; ra <- ra[-m[2]]
    }
    score <- score - 0.15 * (length(rt) + length(ra))
    if (score > best_score + 1e-9 || (abs(score - best_score) < 1e-9 && !is.na(best) && a < best)) {
      best <- a
      best_score <- score
    }
  }
  # Accept only donors with positive token evidence beyond the family match
  if (!is.na(best) && best_score > 1 + 1e-9) return(best)
  if (t_toks[1] %in% available) return(t_toks[1])
  fam_members <- available[grepl(paste0("^", t_toks[1], "_"), available)]
  if (length(fam_members) > 0) return(fam_members)
  NA_character_
}
