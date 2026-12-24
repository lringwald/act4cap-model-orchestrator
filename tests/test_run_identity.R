#!/usr/bin/env Rscript
# Tests of R/run_identity.R and the stamp checks that keep stages from reusing results of other code or inputs.
# Synthetic fixtures in a temporary folder; run from the repository root: Rscript tests/test_run_identity.R
suppressPackageStartupMessages({ library(cli); library(jsonlite); library(data.table) })
source('R/run_identity.R')
source('R/version_labels.R')
source('R/cascade_interface.R')
source('R/biodiversity_interface.R')

n_ok <- 0L
check <- function(desc, cond) {
  if (!isTRUE(cond)) stop('FAILED: ', desc, call. = FALSE)
  n_ok <<- n_ok + 1L
  cat('  ok -', desc, '\n')
}
stops_with <- function(expr, pattern) {
  msg <- tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
  !is.na(msg) && grepl(pattern, msg)
}
tmp <- tempfile('run_identity_'); dir.create(tmp)
repo_root <- normalizePath('.', winslash = '/')

cat('1. Code state\n')
fx <- file.path(tmp, 'tree'); dir.create(file.path(fx, 'R'), recursive = TRUE); dir.create(file.path(fx, '.git'))
writeLines(c('a <- 1', 'b <- 2'), file.path(fx, 'R', 'a.R'))
writeBin(as.raw(c(0, 255, 10, 13)), file.path(fx, 'data.bin'))
writeLines('ignored', file.path(fx, '.git', 'HEAD')); writeLines('{}', file.path(fx, '.code_state.json'))
r_state <- act4cap_code_state_from_files(fx, c('R/a.R', 'data.bin', '.code_state.json', '.git/HEAD'))$state
py <- Filter(function(x) nzchar(x) && identical(suppressWarnings(system2(x, '--version', stdout = FALSE, stderr = FALSE)), 0L),
             unname(Sys.which(c('python3', 'python'))))[1]  # the Windows Store stub python3 is skipped
if (is.null(py)) py <- NA
if (!is.na(py)) {
  file.remove(file.path(fx, '.code_state.json'))
  py_out <- jsonlite::fromJSON(paste(system2(py, c('-I', shQuote(file.path(repo_root, 'tools', 'code_state.py')), shQuote(fx)), stdout = TRUE), collapse = '\n'))
  check('tools/code_state.py (image) and R give the same state for the same files', identical(py_out$state, r_state))
  check('.git and .code_state.json are left out', py_out$n_files == 2L)
}
check('blob id equals git\'s (empty file)', identical(act4cap_blob_sha1({ f <- file.path(tmp, 'e'); file.create(f); f }), 'e69de29bb2d1d6434b8b29ae775ad8c2e48c5391'))
writeLines(c('a <- 1', 'b <- 3'), file.path(fx, 'R', 'a.R'))
check('a one-character change gives another state', !identical(act4cap_code_state_from_files(fx, c('R/a.R', 'data.bin'))$state, r_state))
st_img <- file.path(tmp, 'img'); dir.create(st_img)
writeLines('{"state": "abc"}', file.path(st_img, '.code_state.json'))
options(act4cap.code_state_cache = NULL)
check('a malformed image state stops the run', stops_with(act4cap_code_state(st_img), 'does not hold a sha256'))
no_git <- file.path(tmp, 'nogit'); dir.create(no_git)
options(act4cap.code_state_cache = NULL)
check('no image state and no git work tree stops the run', stops_with(act4cap_code_state(no_git), 'Cannot tell which code runs'))

# From here on: a fixed code state for the current folder
S1 <- strrep('a', 64); S2 <- strrep('b', 64); IN1 <- strrep('1', 64); IN2 <- strrep('2', 64)
use_state <- function(s) options(act4cap.code_state_cache = list(repo = repo_root, value = list(state = s, commit = 'test', dirty = FALSE, source = 'test')))
use_state(S1)

cat('2. Run folder names\n')
options(act4cap.run_identity = NULL)
plain <- construct_run_folder_name('globiom', 'base', '10km', '20261222', FALSE, 'prod')
set_act4cap_run_identity(S1, c(globiom = IN1))
named <- construct_run_folder_name('globiom', 'base', '10km', '20261222', FALSE, 'prod')
check('run folder carries code state and input sha', identical(named, paste0(plain, '_caaaaaaaaaa_i11111111')))
set_act4cap_run_identity(S2, c(globiom = IN1))
check('another code state gives another folder', !identical(construct_run_folder_name('globiom', 'base', '10km', '20261222', FALSE, 'prod'), named))
set_act4cap_run_identity(S1, c(globiom = IN2))
check('another input gives another folder', !identical(construct_run_folder_name('globiom', 'base', '10km', '20261222', FALSE, 'prod'), named))
check('a model without registered input stops', stops_with(construct_run_folder_name('capri', 'base'), 'No macro-model input sha256'))
options(act4cap.run_identity = NULL)

cat('3. Downscaling stamp\n')
gd <- file.path(tmp, 'gc'); dir.create(gd)
P1 <- strrep('a', 64); D1 <- strrep('b', 64)
prior1 <- list(source = 'gamble_predictor', predictor = 'data/p.rds', predictor_sha256 = P1, design = 'data/d.rds', design_sha256 = D1, allow_c1_hard = TRUE)
write_vp <- function(prior) jsonlite::write_json(c(list(gamble_cascade_commit = 'g1', cascade_core_commit = 'c1', grid_mapping = 'map.parquet'),
                                                   if (!is.null(prior)) list(prior = prior)),
                                                 file.path(gd, 'VENDOR_PROVENANCE.json'), auto_unbox = TRUE)
write_vp(prior1)
vint <- list(name = 'in.csv', sha256 = IN1)
exp1 <- expected_downscale_stamp('globiom', 'base', vint, gd, '2020, 2030')$stamp
check('stamp holds code state and input sha256', identical(exp1$orchestrator_code_state, S1) && identical(exp1$input_sha256, IN1) && identical(exp1$years, '2020,2030'))
check('an input without sha256 stops', stops_with(expected_downscale_stamp('globiom', 'base', list(name = 'in.csv'), gd, 'all'), 'has no sha256'))
ds <- file.path(tmp, 'job', 'gamble-cascade'); dir.create(ds, recursive = TRUE)
lu <- file.path(ds, "DS_x_lu_base.parquet"); invisible(file.create(lu))
check('output without stamp stops', stops_with(check_downscale_stamp(lu, exp1), 'has no act4cap_downscale_stamp.json'))
jsonlite::write_json(c(exp1, list(finished_at = 'x', lu_file = basename(lu))), downscale_stamp_path(ds), auto_unbox = TRUE, pretty = TRUE)
check('identical stamp passes', !is.null(check_downscale_stamp(lu, exp1)))
use_state(S2)
exp2 <- expected_downscale_stamp('globiom', 'base', vint, gd, '2020,2030')$stamp
check('stamp of other code stops and names the field', stops_with(check_downscale_stamp(lu, exp2), 'differs in: orchestrator_code_state'))
use_state(S1)
check('stamp of another input stops and names the field',
      stops_with(check_downscale_stamp(lu, expected_downscale_stamp('globiom', 'base', list(name = 'in.csv', sha256 = IN2), gd, '2020,2030')$stamp), 'differs in: input_sha256'))
check('other years stop', stops_with(check_downscale_stamp(lu, expected_downscale_stamp('globiom', 'base', vint, gd, 'all')$stamp), 'differs in: years'))
check('stamp records the pinned prior', identical(exp1$prior_source, 'gamble_predictor') && identical(exp1$prior_predictor_sha256, P1) && isTRUE(exp1$prior_allow_c1_hard))
write_vp(NULL)
check('no pinned prior stops', stops_with(expected_downscale_stamp('globiom', 'base', vint, gd, 'all'), 'pins no gamble_predictor prior'))
write_vp(modifyList(prior1, list(source = 'none')))
check('a prior source other than gamble_predictor stops', stops_with(expected_downscale_stamp('globiom', 'base', vint, gd, 'all'), 'pins no gamble_predictor prior'))
write_vp(modifyList(prior1, list(design_sha256 = 'x')))
check('a prior file without sha256 stops', stops_with(expected_downscale_stamp('globiom', 'base', vint, gd, 'all'), "'design' needs a path and a sha256"))
write_vp(modifyList(prior1, list(predictor_sha256 = strrep('c', 64))))
check('output made with another predictor stops', stops_with(check_downscale_stamp(lu, expected_downscale_stamp('globiom', 'base', vint, gd, '2020,2030')$stamp), 'differs in: prior_predictor_sha256'))
write_vp(modifyList(prior1, list(allow_c1_hard = FALSE)))
check('output made under another C.1 decision stops', stops_with(check_downscale_stamp(lu, expected_downscale_stamp('globiom', 'base', vint, gd, '2020,2030')$stamp), 'differs in: prior_allow_c1_hard'))
write_vp(prior1)
mfd <- file.path(tmp, 'mf'); dir.create(mfd)
write_mf <- function(pm) jsonlite::write_json(list(run = list(id = 1), pixel_prior_models = pm), file.path(mfd, 'DS_x_run_manifest.json'), auto_unbox = TRUE)
pm_ok <- list(prior_source = 'gamble_predictor', predictor = list(sha256 = P1), design = list(sha256 = D1), c1 = list(status = 'hard', override = TRUE))
write_mf(pm_ok)
check('the pinned prior recorded in the run manifest passes', !is.null(check_prior_applied(mfd, prior1)))
write_mf(NULL)
check('a run without prior stops', stops_with(check_prior_applied(mfd, prior1), 'did not apply the pinned prior \\(source'))
write_mf(modifyList(pm_ok, list(design = list(sha256 = strrep('e', 64)))))
check('a run with another design stops', stops_with(check_prior_applied(mfd, prior1), 'did not apply the pinned prior \\(design'))
write_mf(modifyList(pm_ok, list(c1 = list(status = 'hard', override = FALSE))))
check('a hard C.1 status without the recorded override stops', stops_with(check_prior_applied(mfd, prior1), 'c1_override'))
unlink(file.path(mfd, 'DS_x_run_manifest.json'))
check('no run manifest stops', stops_with(check_prior_applied(mfd, prior1), 'found 0'))

cat('4. Biodiversity stamp\n')
fp <- list(fingerprint = 'f1')
b1 <- bio_stage_stamp('globiom', 'base', list(lu_file = lu), fp, 0.02, FALSE)
check('bio stamp carries code state, input and the downscaling stamp hash',
      identical(b1$orchestrator_code_state, S1) && identical(b1$input_sha256, IN1) && grepl('^[0-9a-f]{64}$', b1$downscale_stamp_sha256))
check('another threshold gives another stamp', !stamps_identical(b1, bio_stage_stamp('globiom', 'base', list(lu_file = lu), fp, 0.05, FALSE)))
check('downscaling for another scenario stops', stops_with(bio_stage_stamp('globiom', 'ghg_pricing', list(lu_file = lu), fp, 0.02, FALSE), 'is for globiom/base'))
use_state(S2)
check('downscaling of other code stops biodiversity', stops_with(bio_stage_stamp('globiom', 'base', list(lu_file = lu), fp, 0.02, FALSE), 'made by code state'))
use_state(S1)
lu2 <- file.path(tmp, 'nostamp', 'DS_x_lu_base.parquet'); dir.create(dirname(lu2)); invisible(file.create(lu2))
check('unstamped downscaling stops biodiversity', stops_with(bio_stage_stamp('globiom', 'base', list(lu_file = lu2), fp, 0.02, FALSE), 'has no act4cap_downscale_stamp.json'))
jsonlite::write_json(c(exp1, list(finished_at = 'y', lu_file = basename(lu))), downscale_stamp_path(ds), auto_unbox = TRUE, pretty = TRUE)
check('a recomputed downscaling (new stamp file) changes the bio stamp', !stamps_identical(b1, bio_stage_stamp('globiom', 'base', list(lu_file = lu), fp, 0.02, FALSE)))

cat('5. Fresh stage folders\n')
sd <- file.path(tmp, 'stage')
prepare_fresh_stage_dir(sd, 'Test')
check('missing folder is created', dir.exists(sd))
writeLines('old', file.path(sd, 'old.csv'))
w <- NULL; withCallingHandlers(prepare_fresh_stage_dir(sd, 'Test'), warning = function(e) { w <<- conditionMessage(e); invokeRestart('muffleWarning') })
aside <- list.files(tmp, pattern = '^stage_superseded_', full.names = TRUE)
check('leftovers are moved aside, not deleted, with a warning', length(aside) == 1 && file.exists(file.path(aside, 'old.csv')) && grepl('moved to', w))
check('the stage folder is empty afterwards', dir.exists(sd) && !length(list.files(sd, all.files = TRUE, no.. = TRUE)))

unlink(tmp, recursive = TRUE)
cat(sprintf('All %d checks passed (synthetic fixtures).\n', n_ok))
