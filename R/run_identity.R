# Run identity: which code and which macro-model input a result was made from.
#
# Every stage writes a stamp with the orchestrator code state (one sha256 over every file of the repository, vendored
# packages included) and the sha256 of the macro-model input file. A stage reuses earlier outputs only when their stamp
# is identical to the current run's; anything else stops the run or is recomputed in a fresh folder, never reused.
# The code state also names the run folder, so outputs of other code cannot share a folder with this run's.
#
# In the image the state is computed once at build time (tools/code_state.py -> /app/.code_state.json), before anything
# writes into /app; outside the image it is computed from the git work tree with the same algorithm.

if (!exists('%||%')) `%||%` <- function(a, b) if (is.null(a)) b else a

act4cap_blob_sha1 <- function(path) {
  n <- file.size(path)
  raw <- if (n > 0) readBin(path, 'raw', n) else raw(0)
  digest::digest(c(charToRaw(sprintf('blob %.0f', n)), as.raw(0), raw), algo = 'sha1', serialize = FALSE)
}

act4cap_code_state_from_files <- function(root, files, blob_ids = NULL) {
  files <- files[!files %in% c('.code_state.json', '.build_id') & !grepl('^(\\.git|\\.rules-hub)(/|$)', files)]
  files <- files[file.exists(file.path(root, files)) & !dir.exists(file.path(root, files))]
  if (!length(files)) stop('Code state: no files found under ', root, call. = FALSE)
  files <- files[order(enc2utf8(files), method = 'radix')]  # radix = C-locale byte order, as in tools/code_state.py
  ids <- if (is.null(blob_ids)) vapply(file.path(root, files), act4cap_blob_sha1, '') else blob_ids(files)
  if (length(ids) != length(files) || !all(grepl('^[0-9a-f]{40}$', ids))) stop('Code state: could not hash every file under ', root, call. = FALSE)
  lines <- paste0(files, '\t', ids, '\n', collapse = '')
  list(state = digest::digest(charToRaw(enc2utf8(lines)), algo = 'sha256', serialize = FALSE), n_files = length(files))
}

act4cap_code_state <- function(repo = '.') {
  cache_key <- normalizePath(repo, winslash = '/', mustWork = FALSE)
  cached <- getOption('act4cap.code_state_cache')
  if (!is.null(cached) && identical(cached$repo, cache_key)) return(cached$value)
  sf <- file.path(repo, '.code_state.json')
  value <- if (file.exists(sf)) {
    s <- jsonlite::read_json(sf)
    if (!is.character(s$state) || !grepl('^[0-9a-f]{64}$', s$state))
      stop(sf, ' does not hold a sha256 code state: the image build did not finish tools/code_state.py.', call. = FALSE)
    list(state = s$state, commit = if (is.null(s$commit)) NA_character_ else s$commit, dirty = NA, n_files = s$n_files,
         source = 'image build (.code_state.json)')
  } else {
    git <- Sys.which('git')
    inside <- nzchar(git) && identical(tryCatch(suppressWarnings(system2(git, c('-C', shQuote(repo), 'rev-parse', '--is-inside-work-tree'),
                                                                  stdout = TRUE, stderr = FALSE)), error = function(e) ''), 'true')
    if (!inside)
      stop('Cannot tell which code runs: no .code_state.json (written by the image build) and ', repo,
           ' is not a git work tree. Results cannot be versioned, so the run stops.', call. = FALSE)
    g <- function(...) suppressWarnings(system2(git, c('-C', shQuote(repo), '-c', 'core.quotepath=off', ...), stdout = TRUE, stderr = FALSE))
    files <- g('ls-files', '-co', '--exclude-standard')
    # Blob ids as git computes them (after its line-ending normalisation), so a checkout on Windows gets the same state
    # as the image built from the same commit on Linux
    st <- act4cap_code_state_from_files(repo, files, blob_ids = function(paths)
      suppressWarnings(system2(git, c('-C', shQuote(repo), 'hash-object', '--stdin-paths'), input = paths, stdout = TRUE, stderr = FALSE)))
    c(st, list(commit = g('rev-parse', 'HEAD')[1], dirty = length(g('status', '--porcelain', '--ignore-submodules')) > 0,
               source = 'git work tree'))
  }
  options(act4cap.code_state_cache = list(repo = cache_key, value = value))
  value
}

# Short labels for folder names: code state and input file
act4cap_state_label <- function(code_state, input_sha256) {
  if (!grepl('^[0-9a-f]{64}$', code_state %||% '') || !grepl('^[0-9a-f]{64}$', input_sha256 %||% ''))
    stop('Run identity needs a 64-hex code state and input sha256.', call. = FALSE)
  sprintf('c%s_i%s', substr(code_state, 1, 10), substr(input_sha256, 1, 8))
}

# Set once per run (R/orchestrator.R): the code state and each model's input sha256 go into every run folder name.
set_act4cap_run_identity <- function(code_state, input_sha256_by_model) {
  stopifnot(is.character(input_sha256_by_model), length(names(input_sha256_by_model)) == length(input_sha256_by_model))
  options(act4cap.run_identity = list(code_state = code_state, input = setNames(input_sha256_by_model, tolower(names(input_sha256_by_model)))))
  invisible(TRUE)
}
act4cap_run_identity_label <- function(model) {
  id <- getOption('act4cap.run_identity')
  if (is.null(id)) return(NULL)
  sha <- id$input[tolower(model)]
  if (is.na(sha)) stop(sprintf('No macro-model input sha256 registered for %s in this run.', toupper(model)), call. = FALSE)
  act4cap_state_label(id$code_state, unname(sha))
}

# A stage folder that is about to be computed must be empty: leftovers of another attempt (a failed run, or outputs this
# run may not reuse) would mix with this run's outputs. They are moved aside to <dir>_superseded_<UTC time>, never
# deleted and never read again.
prepare_fresh_stage_dir <- function(dir, label) {
  left <- if (dir.exists(dir)) list.files(dir, all.files = TRUE, no.. = TRUE) else character(0)
  if (length(left)) {
    aside <- sprintf('%s_superseded_%s', sub('/+$', '', dir), format(Sys.time(), '%Y%m%dT%H%M%S', tz = 'UTC'))
    if (file.exists(aside) || !file.rename(dir, aside)) stop(sprintf('Could not move %s aside to %s.', dir, aside), call. = FALSE)
    warning(sprintf('%s: %d earlier file(s) in %s were not reusable; moved to %s.', label, length(left), dir, aside), call. = FALSE)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  invisible(dir)
}

stamp_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, null = 'null'))
stamps_identical <- function(a, b) identical(stamp_json(a), stamp_json(b))
