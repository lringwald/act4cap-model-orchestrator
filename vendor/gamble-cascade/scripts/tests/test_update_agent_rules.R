# ===============================================================
# test_update_agent_rules.R
# ===============================================================
# update_agent_rules() syncs the rulebooks from the .rules-hub submodule. Regression tests:
#   - a run never resets an uncommitted hub update (the old version ran
#     `git submodule update` on every run, because a submodule's .git is a file);
#   - titles skip the YAML frontmatter ("# Claude Code Path Trigger:" is not a title);
#   - index entries go into their section, and damaged titles are corrected;
#   - nothing is cloned or fetched unless update_hub = TRUE.
# Builds throwaway git repositories in tempdir(). Run from the repository root:
#   Rscript scripts/tests/test_update_agent_rules.R
# ===============================================================

suppressPackageStartupMessages(library(testthat))
source("scripts/core/update_agent_rules.R")
stopifnot(nzchar(Sys.which("git")))

sh <- function(dir, ...) {
  out <- suppressWarnings(system2("git", c("-C", shQuote(dir), "-c", "user.name=test", "-c", "user.email=t@t.t",
                                           "-c", "protocol.file.allow=always", ...), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(out, "status"))) stop("git ", paste(c(...), collapse = " "), ": ", paste(out, collapse = "\n"))
  out
}
rulebook <- function(title, body = "Text.") c("---", "# Claude Code Path Trigger:", "paths:", "  - \"R/**/*.R\"",
                                              "trigger: model_decision", "description: \"x\"", "---", "",
                                              paste("#", title), "", body)

# hub repository with two commits; v2 adds a rulebook and changes one
make_world <- function() {
  w <- tempfile("rules_"); dir.create(w)
  hub <- file.path(w, "hub"); dir.create(file.path(hub, "rules"), recursive = TRUE)
  sh(w, "init", "-q", "-b", "main", hub)
  writeLines(rulebook("Data Integrity Rulebook"), file.path(hub, "rules", "data-integrity.md"))
  sh(hub, "add", "."); sh(hub, "commit", "-q", "-m", "v1"); v1 <- sh(hub, "rev-parse", "HEAD")
  writeLines(rulebook("Data Integrity Rulebook", "Text v2."), file.path(hub, "rules", "data-integrity.md"))
  writeLines(rulebook("Reporting & Publication Rulebook"), file.path(hub, "rules", "reporting-publication.md"))
  sh(hub, "add", "."); sh(hub, "commit", "-q", "-m", "v2"); v2 <- sh(hub, "rev-parse", "HEAD")

  proj <- file.path(w, "proj"); dir.create(proj); sh(w, "init", "-q", "-b", "main", proj)
  writeLines(c("# Project Overview & Toolchain", "", "## Core Rules & Invariants",
               "- Data Integrity Rulebook: see `.claude/rules/data-integrity.md`.", "", "## Toolchain", "- R 4.x"),
             file.path(proj, "CLAUDE.md"))
  writeLines(c("# Antigravity Global Context", "", "## Domain Rules",
               "- Claude Code Path Trigger:: see `.agents/rules/data-integrity.md` (activated via model decision)."),
             file.path(proj, "AGENTS.md"))
  sh(proj, "submodule", "add", "-q", hub, ".rules-hub")
  sh(file.path(proj, ".rules-hub"), "checkout", "-q", "--detach", v1)
  sh(proj, "add", "."); sh(proj, "commit", "-q", "-m", "pin_hub_v1")
  list(w = w, hub = hub, proj = proj, v1 = v1, v2 = v2)
}
head_of <- function(dir) sh(dir, "rev-parse", "HEAD")
run <- function(proj, ...) {
  msgs <- character()
  st <- withCallingHandlers(update_agent_rules(proj, ...), message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  list(state = st, msgs = msgs)
}

test_that("a run syncs from the pinned hub and fixes titles and index entries", {
  x <- make_world()
  expect_true(file.exists(file.path(x$proj, ".rules-hub", ".git")))
  expect_false(dir.exists(file.path(x$proj, ".rules-hub", ".git")))   # a submodule's .git is a file
  r <- run(x$proj, check_remote = FALSE)
  expect_identical(head_of(file.path(x$proj, ".rules-hub")), x$v1)
  expect_identical(unname(tools::md5sum(file.path(x$proj, ".claude/rules/data-integrity.md"))),
                   unname(tools::md5sum(file.path(x$proj, ".rules-hub/rules/data-integrity.md"))))
  cl <- readLines(file.path(x$proj, "CLAUDE.md"))
  expect_false(any(grepl("Path Trigger", cl)))
  ag <- readLines(file.path(x$proj, "AGENTS.md"))
  expect_identical(ag[4], "- Data Integrity Rulebook: see `.agents/rules/data-integrity.md` (activated via model decision).")
  expect_identical(r$state$titles_fixed, "`.agents/rules/data-integrity.md`")
})

test_that("an uncommitted hub update is not reset, and the mismatch is reported", {
  x <- make_world()
  hub_co <- file.path(x$proj, ".rules-hub")
  sh(hub_co, "checkout", "-q", "--detach", x$v2)                        # bump, not yet staged
  r <- run(x$proj, check_remote = FALSE)
  expect_identical(head_of(hub_co), x$v2)                              # the old code reset it to v1
  expect_true(any(grepl("differs from the pinned commit", r$msgs)))
  expect_true(file.exists(file.path(x$proj, ".claude/rules/reporting-publication.md")))
  cl <- readLines(file.path(x$proj, "CLAUDE.md"))
  i <- grep("reporting-publication", cl)
  expect_identical(cl[i], "- Reporting & Publication Rulebook: see `.claude/rules/reporting-publication.md`.")
  expect_lt(i, grep("^## Toolchain", cl))                              # inside its section, not at the end
  # staged but not committed
  sh(x$proj, "add", ".rules-hub")
  r2 <- run(x$proj, check_remote = FALSE)
  expect_true(any(grepl("staged but not committed", r2$msgs)))
  expect_identical(head_of(hub_co), x$v2)
})

test_that("the hub's main is reported when ahead, and only update_hub = TRUE moves the hub", {
  x <- make_world()
  hub_co <- file.path(x$proj, ".rules-hub")
  r <- run(x$proj, check_remote = TRUE)
  expect_true(any(grepl("main .* differs from the rulebooks in use", r$msgs)))
  expect_identical(head_of(hub_co), x$v1)
  r2 <- run(x$proj, update_hub = TRUE, check_remote = TRUE)
  expect_identical(head_of(hub_co), x$v2)
  expect_true(any(grepl("differs from the pinned commit", r2$msgs)))  # until the pin is committed
  expect_false(any(grepl("main .* differs", r2$msgs)))
})

test_that("a missing hub checkout is reported; nothing is cloned during a run", {
  x <- make_world()
  sh(x$proj, "submodule", "deinit", "-q", "-f", ".rules-hub")
  expect_false(dir.exists(file.path(x$proj, ".rules-hub", "rules")))
  dir.create(file.path(x$proj, ".claude/rules"), recursive = TRUE)
  writeLines("kept", file.path(x$proj, ".claude/rules/data-integrity.md"))
  expect_warning(run(x$proj), "not checked out")
  expect_false(dir.exists(file.path(x$proj, ".rules-hub", "rules")))
  expect_identical(readLines(file.path(x$proj, ".claude/rules/data-integrity.md")), "kept")
})
