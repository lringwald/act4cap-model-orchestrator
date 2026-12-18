# =============================================================================
# scripts/core/expand_prior_betas.R — expand a fitted prior's betas to finer (child) classes
# =============================================================================
# A prior estimated at a COARSE thematic level is used at a macro model's FINER level by letting each child
# class inherit its parent's coefficients (user decision 2026-11-26, AgMIP; the same rule BMLEH applied
# inline for its Natural_unmanaged split). Why that is sound for the downscaler: solve_biascorr_lu calibrates
# a level per region x class against that class's target, so a constant shift between siblings is absorbed;
# what a child inherits is the parent's SPATIAL PATTERN (its slopes), and the macro model's targets decide
# how the parent's area is shared among the children. The assumption, stated: within a parent, all children
# have the same spatial preference pattern.
#
#   expand_prior_betas(b, child_to_parent, sibling_zero = TRUE)
#     b               betas with group?, from_class, to_class, ks, value (+ value_q025, value_q975, pooled)
#     child_to_parent named character: names = child classes, values = the parent class they inherit from
#     Rows are added for transitions TO a child, FROM a child, and child -> child (from both parents).
#     A child -> sibling transition (same parent) inherits the parent's SELF-transition when the fit has
#     one; when it has none, it gets ZERO betas (no spatial preference beyond the targets). Existing rows
#     are never altered. Reproduces BMLEH's former inline block exactly (scripts/tests/test_expand_prior_betas.R).
#
#   parents_by_prefix(classes, coarse, sep = "|")
#     longest-prefix parent lookup for hierarchical codes (AgMIP): "CRP|ARA|CGR|MAI" -> "CRP|ARA" when
#     "CRP|ARA" is in `coarse`. Classes that are themselves coarse are not returned. Unresolvable -> error.
# =============================================================================
expand_prior_betas <- function(b, child_to_parent, sibling_zero = TRUE) {
  stopifnot(data.table::is.data.table(b), all(c("from_class", "to_class", "ks", "value") %in% names(b)),
            !is.null(names(child_to_parent)), !anyNA(child_to_parent))
  key_cols <- intersect(c("group", "from_class", "to_class", "ks"), names(b))
  chunks <- list()
  for (ch in names(child_to_parent)) {
    pa <- child_to_parent[[ch]]
    m <- b[to_class == pa];   if (nrow(m)) chunks[[length(chunks) + 1]] <- data.table::copy(m)[, to_class := ch]
    m <- b[from_class == pa]; if (nrow(m)) chunks[[length(chunks) + 1]] <- data.table::copy(m)[, from_class := ch]
  }
  for (fa in names(child_to_parent)) for (ta in names(child_to_parent)) {
    fp <- child_to_parent[[fa]]; tp <- child_to_parent[[ta]]
    m <- b[from_class == fp & to_class == tp]
    if (nrow(m)) { chunks[[length(chunks) + 1]] <- data.table::copy(m)[, `:=`(from_class = fa, to_class = ta)]
    } else if (sibling_zero && fp == tp && fa != ta) {
      sib <- unique(b[, intersect(c("group", "ks"), names(b)), with = FALSE])
      sib[, `:=`(from_class = fa, to_class = ta, value = 0)]
      for (q in intersect(c("value_q025", "value_q975"), names(b))) sib[, (q) := 0]
      if ("pooled" %in% names(b)) sib[, pooled := FALSE]
      chunks[[length(chunks) + 1]] <- sib
    }
  }
  if (!length(chunks)) return(b)
  out <- data.table::rbindlist(c(list(b), chunks), use.names = TRUE, fill = TRUE)
  out <- unique(out, by = key_cols)                                  # first occurrence wins: existing rows kept
  if (anyNA(out)) stop("expand_prior_betas: NA after expansion in ", paste(names(which(colSums(is.na(out)) > 0)), collapse = ", "))
  out
}

parents_by_prefix <- function(classes, coarse, sep = "|") {
  classes <- setdiff(unique(classes), coarse)
  par <- vapply(classes, function(cl) {
    parts <- strsplit(cl, sep, fixed = TRUE)[[1]]
    for (d in rev(seq_len(length(parts) - 1L))) { p <- paste(parts[seq_len(d)], collapse = sep); if (p %in% coarse) return(p) }
    NA_character_ }, "")
  if (anyNA(par)) stop("parents_by_prefix: no coarse parent for ", paste(names(par)[is.na(par)], collapse = ", "))
  par
}
