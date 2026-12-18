# =============================================================================
# scripts/core/project_spec.R — read and validate a project's spec (pipelines/<PROJECT>/project_spec.yaml)
# =============================================================================
# One declaration per project of: the legend column (and covariate level) in the ONE LUM legend table, the
# ordered refinement steps, the downscaling expansion rule, the RE group column, the land-use source, and the
# two input spaces (estimation, downscaling). Decisions 2026-11-26.
#
#   read_project_spec(project)       list; validated against the legend table
#   spec_get(spec, path)             a value by "a.b.c" path; STOPS on TBD / missing (data-integrity P1.4:
#                                    a placeholder must fail if used, never flow into a run)
#   spec_unresolved(spec)            paths still TBD or carrying a TODO note -- for reports and reviews
# =============================================================================
read_project_spec <- function(project, root = ".") {
  f <- file.path(root, "pipelines", project, "project_spec.yaml")
  if (!file.exists(f)) stop("no project spec at ", f)
  s <- yaml::read_yaml(f); attr(s, "file") <- normalizePath(f, winslash = "/")
  if (!identical(s$project, project)) stop(sprintf("%s declares project '%s'", f, s$project))
  if (!exists("read_legend_table", mode = "function")) source(file.path(root, "scripts/core/legend_table.R"))
  # legend.table: "newest" (the convention since 2026-12-02: newest LUM_thematic_mapping_<date>.csv by name) or a
  # path relative to the repo root that pins one vintage
  lt <- s$legend$table
  tbl <- read_legend_table(if (is.null(lt) || identical(lt, "newest")) legend_table_path(file.path(root, "data/aux_files"))
                           else file.path(root, lt))
  for (k in setdiff(names(s$legend), c("table", "target_legend"))) {
    col <- s$legend[[k]]
    if (!col %in% names(tbl)) stop(sprintf("%s: legend.%s = '%s' is not a column of %s", f, k, col, attr(tbl, "legend_path")))
    if (k %in% c("column", "covariate_level")) {
      # complete for every code the declared land-use source contains; legacy-only rows (organic *999,
      # 3200, ...) may stay blank because no map in use carries them
      uf <- file.path(root, s$land_use_source$code_universe %||% stop(f, ": land_use_source.code_universe not set"))
      codes <- unique(data.table::fread(uf)$lum_class)
      miss <- setdiff(codes, tbl$LUM_Code)
      v <- as.character(tbl[[col]])[match(codes, tbl$LUM_Code)]
      blank <- codes[!is.na(match(codes, tbl$LUM_Code)) & (is.na(v) | !nzchar(v))]
      if (length(miss) || length(blank))
        stop(sprintf("%s: legend column '%s' incomplete for the land-use source -- unmapped codes: %s; blank: %s",
                     f, col, paste(miss, collapse = " "), paste(blank, collapse = " ")))
    }
  }
  for (sp in c("estimation", "downscaling")) {
    r <- s[[sp]]$pixel_res_km
    if (!is.numeric(r) || length(r) != 1L || r <= 0) stop(sprintf("%s: %s.pixel_res_km must be one positive number", f, sp))
  }
  s
}

spec_get <- function(spec, path) {
  v <- spec; for (k in strsplit(path, ".", fixed = TRUE)[[1]]) v <- v[[k]]
  if (is.null(v)) stop(sprintf("project spec %s: '%s' is not set", attr(spec, "file"), path))
  if (is.character(v) && any(toupper(v) == "TBD"))
    stop(sprintf("project spec %s: '%s' is still TBD -- decide it before using it", attr(spec, "file"), path))
  v
}

spec_unresolved <- function(spec) {
  out <- character(0)
  walk <- function(x, p) {
    if (is.list(x)) { for (n in names(x)) walk(x[[n]], if (nzchar(p)) paste(p, n, sep = ".") else n)
      if (is.null(names(x))) for (i in seq_along(x)) walk(x[[i]], sprintf("%s[%d]", p, i)) }
    else if (is.character(x) && any(toupper(x) == "TBD")) out <<- c(out, p)
  }
  walk(spec, "")
  todo <- grep("TODO", readLines(attr(spec, "file")), value = TRUE)
  list(tbd = out, todo = trimws(todo))
}
