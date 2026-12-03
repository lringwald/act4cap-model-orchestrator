# =============================================================================
# scripts/core/legend_table.R — the ONE LUM legend table: path, read, column resolution
# =============================================================================
# data/aux_files/LUM_thematic_mapping_<YYYY-MM-DD>[letter].csv is the single source of every project's
# thematic legend (one row per LUM code, one column per project named after its pipeline folder, companions
# as <PROJECT>__<attribute>). Every reader goes through here, so the path, its SHA-256 and the columns used
# are logged once and identically (data-pipelines P2/P9; spatial P2.5: one crosswalk version for
# estimation, start map and targets). There is NO fallback copy: a missing table stops the run.
# gamble-core's codes/legend_table.R is the engine-side twin with the same contract.
#
# VINTAGES (user decision 2026-12-02): the file name carries the date of its last edit, and the NEWEST
# vintage by name is used -- the same convention as the 1 km grid mapping (scripts/core/grid_mapping.R).
# File names are never hard-coded in scripts; an edit writes a NEW vintage (next_legend_vintage_path) and
# never overwrites an older one. Until 2026-12-02 the table was data/aux_files/LAMASUS_LUM_thematic_mapping.csv;
# its content is LUM_thematic_mapping_2026-11-26.csv (last edit 2026-11-26).
#
#   legend_table_path()            newest vintage (env LUM_LEGEND_FILE overrides, e.g. a test fixture or a pin)
#   latest_legend_file(dir)        newest vintage by name in dir (NA when there is none)
#   next_legend_vintage_path(dir)  where an edit writes: today's date, plus the next letter if taken
#   read_legend_table()            data.table; logs path + sha256; registers it as a run source if possible
#   legend_col(tbl, name)          column name, resolving old names via data/aux_files/legend_column_aliases.csv
#   legend_map(tbl, name)          named character LUM_Code -> class for one column (errors on blanks/NA)
# =============================================================================
LEGEND_PATTERN <- "^LUM_thematic_mapping_[0-9]{4}-[0-9]{2}-[0-9]{2}[a-z]?\\.csv$"

.legend_aux_dir <- function() if (exists("paths") && !is.null(paths$aux_files)) paths$aux_files else "data/aux_files"

latest_legend_file <- function(dir = .legend_aux_dir()) {
  cands <- list.files(dir, pattern = LEGEND_PATTERN, full.names = TRUE)
  if (!length(cands)) return(NA_character_)
  sort(cands, decreasing = TRUE, method = "radix")[1]   # name order = vintage order (2026-11-26 < 2026-11-26b)
}

legend_table_path <- function(dir = .legend_aux_dir()) {
  p <- Sys.getenv("LUM_LEGEND_FILE", "")
  if (nzchar(p)) {
    if (!file.exists(p)) stop("LUM_LEGEND_FILE='", p, "' does not exist; no other vintage is substituted", call. = FALSE)
  } else {
    p <- latest_legend_file(dir)
    if (is.na(p)) stop(sprintf("no LUM legend table matching %s in %s (set LUM_LEGEND_FILE, or run from the repo root)%s",
                               LEGEND_PATTERN, dir,
                               if (file.exists(file.path(dir, "LAMASUS_LUM_thematic_mapping.csv")))
                                 " -- found the pre-2026-12-02 name LAMASUS_LUM_thematic_mapping.csv; rename it to its vintage" else ""),
                       call. = FALSE)
  }
  normalizePath(p, winslash = "/")
}

next_legend_vintage_path <- function(dir = .legend_aux_dir(), date = Sys.Date()) {
  base <- sprintf("LUM_thematic_mapping_%s", format(as.Date(date), "%Y-%m-%d"))
  # same suffix sequence as the grid mapping vintages: <date>, <date>b, <date>c, ... (no "a")
  for (suf in c("", letters[-1])) { f <- file.path(dir, paste0(base, suf, ".csv")); if (!file.exists(f)) return(f) }
  stop("next_legend_vintage_path: all 26 vintage names for ", date, " are taken in ", dir, call. = FALSE)
}

read_legend_table <- function(path = legend_table_path()) {
  tbl <- data.table::fread(path, colClasses = list(character = "LUM_label"))
  sha <- tryCatch(digest::digest(file = path, algo = "sha256"), error = function(e) NA_character_)
  message(sprintf(">>> LUM legend table: %s (sha256 %s, %d codes, %d columns)", path, substr(sha, 1, 12), nrow(tbl), ncol(tbl)))
  if (exists("register_source_file", mode = "function"))
    try(register_source_file("Mapping", "LUM legend table", path), silent = TRUE)
  attr(tbl, "legend_path") <- path; attr(tbl, "legend_sha256") <- sha
  tbl
}

.legend_aliases <- function(tbl) {
  lp <- attr(tbl, "legend_path"); if (is.null(lp)) lp <- legend_table_path()
  f <- file.path(dirname(lp), "legend_column_aliases.csv")
  if (file.exists(f)) data.table::fread(f) else data.table::data.table(old = character(), new = character())
}

legend_col <- function(tbl, name) {
  if (name %in% names(tbl)) return(name)
  a <- .legend_aliases(tbl); hit <- a$new[a$old == name]
  if (length(hit) == 1L && hit %in% names(tbl)) {
    message(sprintf(">>> legend column '%s' is now '%s' (alias since %s); update the caller", name, hit, a$since[a$old == name]))
    return(hit)
  }
  stop(sprintf("legend column '%s' not in %s; columns: %s", name, attr(tbl, "legend_path"), paste(names(tbl), collapse = ", ")))
}

legend_map <- function(tbl, name) {
  col <- legend_col(tbl, name); v <- as.character(tbl[[col]])
  bad <- tbl$LUM_Code[is.na(v) | !nzchar(v)]
  if (length(bad)) stop(sprintf("legend column '%s' is blank for LUM codes %s", col, paste(head(bad, 10), collapse = " ")))
  stats::setNames(v, tbl$LUM_Code)
}
