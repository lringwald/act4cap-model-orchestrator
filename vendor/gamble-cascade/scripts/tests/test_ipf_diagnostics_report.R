# Test: gross-transition fit diagnostics reach the run directory.
#
# Runs cascade-core's solve_gross_transitions() inside a data.table `by` group with
# ipf_label(), as the transition and harmonization scripts do, and checks that
# write_ipf_diagnostics() writes <output_prefix>_ipf_diagnostics.csv with the labels
# and flags a fit that misses its margins. Needs the cascade-core engine
# (external/cascade-core, or a sibling ../cascade-core checkout); skipped otherwise.
#
# Run from the repository root: Rscript scripts/tests/test_ipf_diagnostics_report.R

suppressPackageStartupMessages({ library(data.table); library(cli) })
repo <- normalizePath(".")
engine <- c(file.path(repo, "external/cascade-core"), file.path(dirname(repo), "cascade-core"))
engine <- engine[file.exists(file.path(engine, "DESCRIPTION"))][1]
if (is.na(engine)) { cat("SKIP: cascade-core engine not found\n"); quit(status = 0) }
suppressMessages(suppressWarnings(devtools::load_all(engine, quiet = TRUE, export_all = FALSE)))
if (!"label" %in% names(formals(solve_gross_transitions))) { cat("SKIP: engine without fit diagnostics\n"); quit(status = 0) }

for (e in parse(file.path(repo, "scripts/core/aux_codes.R"))) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function")))
    eval(e, globalenv())
}
pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}

out_dir <- file.path(tempfile("ipf_"), "DS_TEST_run_5km_20261105"); dir.create(out_dir, recursive = TRUE)
assign("output_prefix", basename(out_dir), envir = globalenv())
assign("paths", list(output_dir = out_dir), envir = globalenv())
invisible(ipf_diagnostics(reset = TRUE))

# two regions: R1 fits, R2 cannot meet its margins (zero prior cell A -> B, B gains area)
dat <- data.table(Ns_reg = c("R1", "R1", "R2", "R2"), year = 2030L, lu = c("A", "B", "A", "B"),
                  from = c(10, 5, 10, 0), to = c(7, 8, 5, 5))
zero_prior <- data.table(from_class = "A", to_class = "B", value = 0)
res <- suppressWarnings(dat[, {
  pr <- if (.BY$Ns_reg == "R2") zero_prior else NULL
  solve_gross_transitions(.SD[, .(lu, value = from)], .SD[, .(lu, value = to)], prior = pr,
                          label = ipf_label("TEST transitions", .BY))
}, by = .(Ns_reg, year)])

check("ipf_label() names the step and the group keys",
      identical(ipf_label("S", list(Ns_reg = "R1", year = 2030L)), "S: Ns_reg=R1, year=2030"))
msg <- capture.output(d <- write_ipf_diagnostics("transition targets"), type = "message")
f <- file.path(out_dir, "DS_TEST_run_5km_20261105_ipf_diagnostics.csv")
check("diagnostics written to <output_prefix>_ipf_diagnostics.csv", file.exists(f))
if (file.exists(f)) {
  x <- fread(f)
  check("one row per fit, labelled with step and group", nrow(x) == 2 &&
          setequal(x$label, c("TEST transitions: Ns_reg=R1, year=2030", "TEST transitions: Ns_reg=R2, year=2030")))
  check("the fit that cannot meet its margins is flagged",
        isTRUE(x[grepl("R2", label), !feasible & !converged]) && isTRUE(x[grepl("R1", label), feasible & converged]))
}
check("summary names the infeasible and missed fits", any(grepl("1 with infeasible margins, 1 missing their margins", msg)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
