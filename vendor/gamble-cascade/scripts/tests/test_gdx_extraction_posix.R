# test_gdx_extraction_posix.R
# Step 1 of LAMASUS_GLOBIOM (compile_GLOBIOM_gdx_data.R) streams the large GDX symbols through
# gdxdump. On Linux (WKUBE) the extraction job is a bash script instead of a Windows .bat file.
# Regression checks, with a fake gdxdump (synthetic rows, no GAMS needed):
#   - the term pre-filter keeps matching rows, and "no matching row" gives an empty CSV, not an error;
#   - without terms every row is kept;
#   - a failing gdxdump stops the run (before: an empty CSV that read as "no data").
# Run from the repository root: Rscript scripts/tests/test_gdx_extraction_posix.R
# Needs bash on the PATH (Git Bash on Windows).

if (!nzchar(Sys.which("bash"))) { cat("SKIP: bash not on PATH\n"); quit(save = "no") }

pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok  ", desc, "\n") } else { fail <<- fail + 1L; cat("  FAIL", desc, "\n") }
}

dir <- normalizePath(tempfile("gdxtest_"), winslash = "/", mustWork = FALSE); dir.create(dir)
fake <- file.path(dir, "gdxdump")
writeLines(c("#!/bin/bash",
             '[ "$1" = "FAIL.gdx" ] && { echo "gdxdump: cannot open" >&2; exit 3; }',
             "printf '\"Austria\",\"CP\",\"x\",1\\n\"Germany\",\"CP\",\"y\",2\\n\"France\",\"EA\",\"z\",3\\n'"),
           fake)
Sys.chmod(fake, "755")

# Load the extraction helpers exactly as written in the pipeline script
src <- readLines("pipelines/LAMASUS_GLOBIOM/compile_GLOBIOM_gdx_data.R")
s <- grep("^gdx_findstr_terms <- function", src); e <- grep("^# Read one extracted CSV", src) - 1L
stopifnot(length(s) == 1, length(e) == 1, e > s)
is_windows <- FALSE; gdxdump_exe <- fake
eval(parse(text = src[s:e]))

run <- function(terms, gdx) {
  keep_country <<- terms
  csv <- file.path(dir, "out.csv"); job <- file.path(dir, "job.sh"); unlink(csv)
  gdx_build_bat("SYM", list(geo = "country"), gdx, csv, job)
  err <- tryCatch({ gdx_run_pool(list(SYM = job), 1L); NULL }, error = function(e) conditionMessage(e))
  list(err = err, rows = if (file.exists(csv)) length(readLines(csv)) else NA_integer_)
}

old <- setwd(dir)
r <- run(c("Austria", "Germany"), "a.gdx"); check("filter keeps the matching rows", is.null(r$err) && r$rows == 2L)
r <- run("Italy", "a.gdx");                 check("no matching row: empty CSV, no error", is.null(r$err) && r$rows == 0L)
r <- run(character(0), "a.gdx");            check("no terms: all rows kept", is.null(r$err) && r$rows == 3L)
r <- run("Austria", "FAIL.gdx");            check("failing gdxdump stops the run", !is.null(r$err) && grepl("exit 3", r$err))
setwd(old)

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
