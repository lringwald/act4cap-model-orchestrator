#!/usr/bin/env Rscript
# scripts/tests/test_expand_prior_betas.R — expand_prior_betas() reproduces BMLEH's inline expansion
# exactly, and parents_by_prefix() resolves every AgMIP class of the downscaled ACT4CAP27 models.
#   Rscript scripts/tests/test_expand_prior_betas.R
suppressMessages(library(data.table)); source("scripts/core/expand_prior_betas.R")
set.seed(1)
cls <- c("Forests_managed", "Natural_unmanaged", "Cropland_arable_wheat", "Grassland_intensive")
b <- CJ(group = c("AT", "DE"), from_class = cls, to_class = cls, ks = c("Elevation", "Slope", "Pop"))
b[, `:=`(value = rnorm(.N), value_q025 = rnorm(.N) - 1, value_q975 = rnorm(.N) + 1, pooled = group == "DE")]
alias_to_parent <- c(Forests = "Forests_managed", Natural_unmanaged_fallow = "Natural_unmanaged",
                     Natural_unmanaged_set_aside = "Natural_unmanaged", Natural_unmanaged_other = "Natural_unmanaged")

# ---- reference: the inline block of pipelines/BMLEH_Los1_CAPRI/gamble_model/build_downscale_betas.R (2026-11-26) ----
ref <- local({ b <- copy(b); new_chunks <- list()
  for (alias_cls in names(alias_to_parent)) { parent_cls <- alias_to_parent[[alias_cls]]
    m_to <- b[to_class == parent_cls]; if (nrow(m_to) > 0) { c_to <- copy(m_to); c_to[, to_class := alias_cls]; new_chunks[[paste0("to_", alias_cls)]] <- c_to }
    m_from <- b[from_class == parent_cls]; if (nrow(m_from) > 0) { c_from <- copy(m_from); c_from[, from_class := alias_cls]; new_chunks[[paste0("from_", alias_cls)]] <- c_from } }
  for (from_alias in names(alias_to_parent)) { from_parent <- alias_to_parent[[from_alias]]
    for (to_alias in names(alias_to_parent)) { to_parent <- alias_to_parent[[to_alias]]
      m_both <- b[from_class == from_parent & to_class == to_parent]
      if (nrow(m_both) > 0) { c_both <- copy(m_both); c_both[, from_class := from_alias]; c_both[, to_class := to_alias]; new_chunks[[paste0("both_", from_alias, "_", to_alias)]] <- c_both
      } else if (from_parent == to_parent && from_alias != to_alias) {
        sib_dt <- unique(b[, .(group, ks)]); sib_dt[, from_class := from_alias]; sib_dt[, to_class := to_alias]; sib_dt[, value := 0]
        sib_dt[, value_q025 := 0]; sib_dt[, value_q975 := 0]; sib_dt[, pooled := FALSE]
        new_chunks[[paste0("sibling_", from_alias, "_", to_alias)]] <- sib_dt } } }
  b <- rbindlist(c(list(b), new_chunks), use.names = TRUE, fill = TRUE); unique(b, by = c("group", "from_class", "to_class", "ks")) })

new <- expand_prior_betas(copy(b), alias_to_parent)
ok1 <- isTRUE(all.equal(setorderv(copy(ref), names(ref))[], setorderv(copy(new)[, names(ref), with = FALSE], names(ref))[], check.attributes = FALSE))
cat(sprintf("[%s] identical to BMLEH inline expansion (%d rows)\n", if (ok1) "PASS" else "FAIL", nrow(new)))
# sibling transitions: inherit the parent SELF-transition when the fit has one, else zero betas
s_self <- new[from_class == "Natural_unmanaged_fallow" & to_class == "Natural_unmanaged_set_aside", value]
p_self <- b[from_class == "Natural_unmanaged" & to_class == "Natural_unmanaged", value]
b_noself <- b[from_class != to_class]; new2 <- expand_prior_betas(copy(b_noself), alias_to_parent)
ok2 <- isTRUE(all.equal(s_self, p_self)) && all(new2[from_class == "Natural_unmanaged_fallow" & to_class == "Natural_unmanaged_set_aside", value] == 0)
cat(sprintf("[%s] sibling transitions: parent self-transition if fitted, zero otherwise\n", if (ok2) "PASS" else "FAIL"))
ok3 <- isTRUE(all.equal(b, new[seq_len(nrow(b))], check.attributes = FALSE))
cat(sprintf("[%s] existing rows unchanged\n", if (ok3) "PASS" else "FAIL"))

# ---- AgMIP: every class reported by the five downscaled models resolves to a coarse parent ----
coarse <- c("BUI", "CRP|ARA", "CRP|PRM", "FOR|MAN", "FOR|PRIM", "GRS", "OLD", "ONV")
agm <- c("CRP|ARA|CGR", "CRP|ARA|CGR|MAI", "CRP|ARA|CGR|OCG", "CRP|ARA|ECP", "CRP|ARA|OCR", "CRP|ARA|OSD", "CRP|ARA|OSD|OOC",
         "CRP|ARA|OSD|SRS", "CRP|ARA|OTH", "CRP|ARA|PFB", "CRP|ARA|PFB|COT", "CRP|ARA|RIC", "CRP|ARA|SGC", "CRP|ARA|VFN",
         "CRP|ARA|VFN|PULS", "CRP|ARA|VFN|ROOT", "CRP|ARA|VFN|VEG", "CRP|ARA|WHT", "CRP|PRM|FRU", "CRP|PRM|NUT", coarse)
p <- parents_by_prefix(agm, coarse)
ok4 <- all(startsWith(names(p), "CRP|ARA|") == (p == "CRP|ARA")) && all(p[startsWith(names(p), "CRP|PRM|")] == "CRP|PRM") && length(p) == 20
cat(sprintf("[%s] AgMIP prefix parents (%d fine classes -> %s)\n", if (ok4) "PASS" else "FAIL", length(p), paste(unique(p), collapse = ", ")))
bad <- tryCatch({ parents_by_prefix("XYZ|ABC", coarse); FALSE }, error = function(e) TRUE)
cat(sprintf("[%s] an unresolvable class stops\n", if (bad) "PASS" else "FAIL"))
if (!all(ok1, ok2, ok3, ok4, bad)) quit(status = 1)
