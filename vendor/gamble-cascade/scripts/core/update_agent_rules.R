#' ==============================================================================
#' update_agent_rules.R
#'
#' Synchronizes the coding-agent rulebooks from the agent-rules-hub checkout in
#' `.rules-hub` (a git submodule) into `.claude/rules` and `.agents/rules`, and keeps
#' the index entries in CLAUDE.md and AGENTS.md complete:
#' https://github.com/lringwald/agent-rules-hub
#'
#' A pipeline run never moves the hub. The rulebooks come from the hub version that is
#' checked out, which is normally the commit the repository pins. Updating the hub is a
#' deliberate change (data-pipelines rulebook, Principle 5: pinned dependencies):
#'
#'   update_agent_rules(update_hub = TRUE)   # check out the hub's main, then sync
#'   git add .rules-hub .claude/rules .agents/rules CLAUDE.md AGENTS.md
#'   git commit -m "Rules hub: update to <sha>"
#'
#' Until the new pin is committed, the run reports that the checkout differs from the
#' pinned commit; it does not reset it. (The previous version ran
#' `git submodule update` on every run, because a submodule's `.git` is a file and the
#' `dir.exists()` test for a clone always failed. That reset any uncommitted hub update.)
#'
#' @param project_root repository root
#' @param update_hub TRUE: fetch the hub and check out its `main` before syncing (submodule:
#'   detached at origin/main; standalone clone: fast-forward pull). Never done by default.
#' @param check_remote report whether the hub's main is ahead of the checkout (one
#'   `git ls-remote`, `remote_timeout` seconds; a failure is only noted)
#' @param quiet suppress the summary messages (warnings are still raised)
#' @return invisibly, a list with the hub state and what was changed
#' ==============================================================================

update_agent_rules <- function(project_root = ".",
                               update_hub = FALSE,
                               check_remote = TRUE,
                               remote_timeout = 5,
                               quiet = FALSE) {
  info <- function(msg) if (!quiet) {
    if (requireNamespace("cli", quietly = TRUE)) cli::cli_alert_info(msg) else message("INFO: ", msg)
  }
  done <- function(msg) if (!quiet) {
    if (requireNamespace("cli", quietly = TRUE)) cli::cli_alert_success(msg) else message("OK: ", msg)
  }
  warn <- function(msg) warning("update_agent_rules: ", msg, call. = FALSE)

  root <- normalizePath(project_root, winslash = "/", mustWork = TRUE)
  hub <- file.path(root, ".rules-hub")
  git_ok <- nzchar(Sys.which("git"))
  git <- function(dir, ...) {
    out <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(dir), ...), stdout = TRUE, stderr = TRUE)),
                    error = function(e) structure(conditionMessage(e), status = 1L))
    st <- attr(out, "status")
    list(ok = is.null(st) || st == 0, out = as.character(out))
  }
  short <- function(sha) if (length(sha) && !is.na(sha) && nzchar(sha)) substr(sha, 1, 7) else "none"

  state <- list(hub = hub, is_submodule = FALSE, checkout = NA_character_, pin_committed = NA_character_,
                pin_staged = NA_character_, remote_main = NA_character_, synced = character(),
                pointers_added = character(), titles_fixed = character(), stale_copies = character())

  # ---------------------------------------------------------------- 1. hub state (read only)
  in_gitmodules <- file.exists(file.path(root, ".gitmodules")) &&
    any(grepl("^\\s*path\\s*=\\s*\\.rules-hub\\s*$", readLines(file.path(root, ".gitmodules"), warn = FALSE)))
  state$is_submodule <- in_gitmodules
  has_checkout <- dir.exists(file.path(hub, "rules")) && file.exists(file.path(hub, ".git"))   # .git: file (submodule) or dir

  if (!has_checkout) {
    warn(sprintf(paste0(".rules-hub is not checked out; the rulebooks already in .claude/rules are used unchanged. ",
                        "To check it out: git submodule update --init .rules-hub")))
    return(invisible(state))
  }
  if (!git_ok) {
    warn("git not found; the rulebooks are synced from the .rules-hub files without version checks.")
  } else {
    if (isTRUE(update_hub)) {
      f <- git(hub, "fetch", "origin", "main")
      if (!f$ok) stop("update_agent_rules: could not fetch the hub: ", paste(f$out, collapse = " "), call. = FALSE)
      m <- if (in_gitmodules) git(hub, "checkout", "--detach", "origin/main") else git(hub, "merge", "--ff-only", "origin/main")
      if (!m$ok) stop("update_agent_rules: could not move the hub to origin/main: ", paste(m$out, collapse = " "), call. = FALSE)
    }
    h <- git(hub, "rev-parse", "HEAD"); if (h$ok) state$checkout <- h$out[1]
    if (in_gitmodules) {
      pc <- git(root, "rev-parse", "HEAD:.rules-hub"); if (pc$ok) state$pin_committed <- pc$out[1]
      ps <- git(root, "ls-files", "-s", "--", ".rules-hub")
      if (ps$ok && length(ps$out) && nzchar(ps$out[1])) state$pin_staged <- strsplit(ps$out[1], "\\s+")[[1]][2]
    }
    if (isTRUE(check_remote)) {
      r <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(hub), "ls-remote", "origin", "refs/heads/main"),
                                             stdout = TRUE, stderr = FALSE, timeout = remote_timeout)),
                    error = function(e) character())
      if (length(r) && is.null(attr(r, "status"))) state$remote_main <- strsplit(r[1], "\\s+")[[1]][1]
    }

    if (in_gitmodules && !is.na(state$checkout)) {
      if (!is.na(state$pin_staged) && state$checkout != state$pin_staged) {
        info(sprintf(paste0("Rules hub checkout (%s) differs from the pinned commit (%s). The rulebooks are synced from ",
                            "the checkout; stage and commit .rules-hub to keep it, or run git submodule update .rules-hub ",
                            "to return to the pin."), short(state$checkout), short(state$pin_staged)))
      } else if (!is.na(state$pin_committed) && !is.na(state$pin_staged) && state$pin_committed != state$pin_staged) {
        info(sprintf("Rules hub update to %s is staged but not committed (committed pin: %s).",
                     short(state$pin_staged), short(state$pin_committed)))
      }
    }
    if (!is.na(state$remote_main) && !is.na(state$checkout) && state$remote_main != state$checkout) {
      info(sprintf(paste0("agent-rules-hub main (%s) differs from the rulebooks in use (%s). To update: ",
                          "update_agent_rules(update_hub = TRUE), then commit .rules-hub with the synced files."),
                   short(state$remote_main), short(state$checkout)))
    } else if (isTRUE(check_remote) && is.na(state$remote_main)) {
      info("agent-rules-hub could not be reached; the check against its main was skipped.")
    }
  }

  # ---------------------------------------------------------------- 2. copy the rulebooks
  src_dir <- file.path(hub, "rules")
  rule_files <- sort(list.files(src_dir, pattern = "\\.md$", full.names = TRUE))
  if (!length(rule_files)) {
    warn(sprintf("no rulebooks in %s; the existing project rulebooks are used unchanged.", src_dir))
    return(invisible(state))
  }
  failed <- character()
  for (dst_dir in file.path(root, c(".claude/rules", ".agents/rules"))) {
    dir.create(dst_dir, recursive = TRUE, showWarnings = FALSE)
    for (rf in rule_files) {
      dst <- file.path(dst_dir, basename(rf))
      if (file.exists(dst) && unname(tools::md5sum(dst)) == unname(tools::md5sum(rf))) next
      if (isTRUE(file.copy(rf, dst, overwrite = TRUE)) && unname(tools::md5sum(dst)) == unname(tools::md5sum(rf))) {
        state$synced <- c(state$synced, sub(paste0("^", root, "/"), "", dst))
      } else failed <- c(failed, dst)
    }
    extra <- setdiff(list.files(dst_dir, pattern = "\\.md$"), basename(rule_files))
    state$stale_copies <- c(state$stale_copies, if (length(extra)) file.path(basename(dirname(dst_dir)), "rules", extra))
  }
  if (length(failed)) warn(sprintf("could not copy %d rulebook(s): %s", length(failed), paste(failed, collapse = ", ")))
  if (length(state$stale_copies))
    info(sprintf("Rulebooks not in the hub (kept, check whether they are still wanted): %s",
                 paste(state$stale_copies, collapse = ", ")))

  # ---------------------------------------------------------------- 3. index entries
  # Title: the first level-1 heading after the YAML frontmatter. The frontmatter holds
  # comment lines such as "# Claude Code Path Trigger:", which are not titles.
  rule_title <- function(path) {
    l <- readLines(path, warn = FALSE)
    if (length(l) && l[1] == "---") {
      end <- which(l == "---")
      l <- if (length(end) >= 2) l[-seq_len(end[2])] else l
    }
    h1 <- grep("^#\\s+", l, value = TRUE)
    if (length(h1)) trimws(sub("^#\\s+", "", h1[1])) else tools::file_path_sans_ext(basename(path))
  }

  # Insert `entry` at the end of `section` (after its last non-blank line), or append the
  # section. An existing entry for the rulebook with another title is rewritten in place.
  upsert <- function(lines, section, link, entry) {
    hit <- grep(link, lines, fixed = TRUE)
    if (length(hit)) {
      if (!identical(lines[hit[1]], entry) && grepl("^- .*: see `", lines[hit[1]])) {
        state$titles_fixed <<- c(state$titles_fixed, link)
        lines[hit[1]] <- entry
      }
      return(lines)
    }
    state$pointers_added <<- c(state$pointers_added, link)
    s <- which(lines == section)
    if (!length(s)) return(c(lines, "", section, entry))
    nxt <- which(seq_along(lines) > s[1] & grepl("^#+\\s", lines))
    end <- if (length(nxt)) nxt[1] - 1 else length(lines)
    body <- seq(s[1], end)
    last <- max(body[nzchar(trimws(lines[body]))])
    append(lines, entry, after = last)
  }

  index <- list(
    list(file = file.path(root, "CLAUDE.md"), header = "# Project Overview & Toolchain", section = "## Core Rules & Invariants",
         entry = function(t, b) sprintf("- %s: see `.claude/rules/%s`.", t, b), link = function(b) sprintf("`.claude/rules/%s`", b)),
    list(file = file.path(root, "AGENTS.md"), header = "# Antigravity Global Context", section = "## Domain Rules",
         entry = function(t, b) sprintf("- %s: see `.agents/rules/%s` (activated via model decision).", t, b),
         link = function(b) sprintf("`.agents/rules/%s`", b))
  )
  for (ix in index) {
    old <- if (file.exists(ix$file)) readLines(ix$file, warn = FALSE) else character()
    lines <- if (length(old)) old else c(ix$header, "", ix$section)
    for (rf in rule_files) lines <- upsert(lines, ix$section, ix$link(basename(rf)), ix$entry(rule_title(rf), basename(rf)))
    if (!identical(lines, old)) {
      tmp <- paste0(ix$file, ".tmp")
      ok <- tryCatch({ writeLines(lines, tmp); file.rename(tmp, ix$file) }, error = function(e) FALSE)
      if (!isTRUE(ok)) { unlink(tmp); warn(sprintf("could not write %s", ix$file)) }
    }
  }

  # ---------------------------------------------------------------- summary
  ver <- if (!is.na(state$checkout)) sprintf(" (hub %s)", short(state$checkout)) else ""
  changes <- c(if (length(state$synced)) sprintf("%d rulebook file(s) synced", length(state$synced)),
               if (length(state$pointers_added)) sprintf("%d index entr(ies) added", length(state$pointers_added)),
               if (length(state$titles_fixed)) sprintf("%d index title(s) corrected", length(state$titles_fixed)))
  done(if (length(changes)) paste0("Agent rulebooks: ", paste(changes, collapse = ", "), ver, ".")
       else paste0("Agent rulebooks are in sync", ver, "."))
  invisible(state)
}

# Run as a script: Rscript scripts/core/update_agent_rules.R [--update-hub]
if (sys.nframe() == 0) {
  update_agent_rules(update_hub = "--update-hub" %in% commandArgs(trailingOnly = TRUE))
}
