# =============================================================================
# R/check_rules.R — Rulebook pin check
# =============================================================================
# Runs tools/check_rules.sh, which checks read-only that the .rules-hub
# checkout and .agents/rules/ and .claude/rules/ match the hub commit pinned in
# this repository. It never moves the pin or rewrites rulebooks (data-pipelines
# rulebook, Principle 5). The report is shown; drift is reported, not fatal.
# Set SKIP_RULES_CHECK to skip the check.
# =============================================================================

check_agent_rules <- function(repo_dir = ".") {
  if (nzchar(Sys.getenv("SKIP_RULES_CHECK", ""))) return(invisible(NULL))
  sh_script <- file.path(repo_dir, "tools", "check_rules.sh")
  if (!file.exists(sh_script)) {
    message(">>> [rules] ", sh_script, " not found; rulebook pin not checked.")
    return(invisible(NULL))
  }
  bash_cmd <- Sys.which("bash")
  if (!nzchar(bash_cmd)) {
    message(">>> [rules] bash not found; rulebook pin not checked.")
    return(invisible(NULL))
  }
  out <- suppressWarnings(system2(bash_cmd, args = shQuote(sh_script),
                                  stdout = TRUE, stderr = TRUE))
  if (length(out)) message(paste(out, collapse = "\n"))
  invisible(out)
}

# Pinned hub commit as recorded in HEAD, or NA if it cannot be read.
pinned_rules_hub <- function(repo_dir = ".") {
  out <- tryCatch(
    suppressWarnings(system2("git", c("-C", shQuote(repo_dir), "ls-tree", "HEAD", ".rules-hub"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) character(0))
  sha <- sub("^\\S+\\s+commit\\s+(\\S+)\\s.*$", "\\1", out[grepl("\\scommit\\s", out)])
  if (length(sha) == 1L && nzchar(sha)) substr(sha, 1L, 7L) else NA_character_
}
