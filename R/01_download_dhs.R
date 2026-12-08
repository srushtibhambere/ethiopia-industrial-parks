# =============================================================================
# R/01_download_dhs.R — download the Ethiopia DHS files we need
# -----------------------------------------------------------------------------
# Downloads, for each survey year in cfg$survey_years:
#   - IR  = Individual (women's) Recode, Stata format  -> birth histories
#   - GE  = GPS cluster file (shapefile)                -> cluster coordinates
#
# Where things go
#   data/raw/dhs/            rdhs download cache (git-ignored)
#   S3: <bucket>/ethiopia-industrial-parks/data/raw/dhs/   permanent copy
#   output/tables/dhs_manifest.csv   list of files (no microdata; safe to push)
#
# Re-running
#   If the files are already on S3 they are pulled from there instead of
#   re-downloaded (fast, and works after an Onyxia restart).
#
# Password: read from DHS_PASSWORD (in .Renviron / Onyxia secrets) and passed
# to rdhs through the RDHS_USER_PASS variable it looks for, so no prompt is
# needed and the script can run with Rscript. rdhs stores the password in
# rdhs.json (git-ignored, blocked by the pre-commit hook).
#
#   cd ~/work/ethiopia-industrial-parks
#   Rscript R/01_download_dhs.R
# =============================================================================

source("R/00_setup.R")
log_msg("01_download_dhs: start")

s3_rel_raw <- cfg$dir_dhs_raw   # same relative path on S3 as locally

# ---- 1. Restore from S3 if we downloaded before ------------------------------
# Also restores a partial download (e.g. survey files but no GPS yet), so a
# re-run after an Onyxia restart only downloads what is still missing.
local_empty <- length(list.files(cfg$dir_dhs_raw, recursive = TRUE)) == 0
if (local_empty && s3_exists(s3_rel_raw)) {
  log_msg("Files found on S3: pulling them before checking what is missing")
  s3_pull(s3_rel_raw, cfg$dir_dhs_raw)
}
# The marker records which survey years were downloaded. If cfg$survey_years
# has changed since (e.g. a new wave added), we download again: files already
# in the cache are reused, only the new ones are fetched.
done_file  <- file.path(cfg$dir_dhs_raw, "rdhs_done.txt")
years_key  <- paste(sort(cfg$survey_years), collapse = ",")
done_years <- if (file.exists(done_file)) readLines(done_file, warn = FALSE)[1] else ""
if (identical(done_years, years_key)) {
  log_msg("DHS files for years ", years_key, " already present locally. Nothing to download.")
  print(readr::read_csv("output/tables/dhs_manifest.csv", show_col_types = FALSE))
  log_msg("01_download_dhs: done (cached)")
  quit_early <- TRUE
} else {
  quit_early <- FALSE
}

if (!quit_early) {

  # ---- 2. Connect to the DHS Program ----------------------------------------
  # global = FALSE keeps the config in this repo (rdhs.json, git-ignored).
  # rdhs reads the password from RDHS_USER_PASS when prompt = TRUE and
  # password_prompt = FALSE, so we hand it DHS_PASSWORD and it never prompts.
  Sys.setenv(RDHS_USER_PASS = Sys.getenv("DHS_PASSWORD"))
  rdhs::set_rdhs_config(
    email            = Sys.getenv("DHS_EMAIL"),
    project          = Sys.getenv("DHS_PROJECT"),
    cache_path       = cfg$dir_dhs_raw,
    config_path      = "rdhs.json",
    global           = FALSE,
    verbose_download = TRUE,
    timeout          = 120,
    prompt           = TRUE,     # needed for rdhs to pick up RDHS_USER_PASS
    password_prompt  = FALSE     # ...but don't type it: use the env variable
  )

  # ---- 3. Find the datasets via the DHS API ---------------------------------
  all_ds <- rdhs::dhs_datasets(countryIds = cfg$country_code, surveyType = "DHS")

  ir <- all_ds |>
    dplyr::filter(FileType == "Individual Recode",
                  FileFormat == "Stata dataset (.dta)",
                  SurveyYear %in% cfg$survey_years)
  ge <- all_ds |>
    dplyr::filter(FileType == "Geographic Data",
                  SurveyYear %in% cfg$survey_years)

  wanted <- dplyr::bind_rows(ir, ge) |>
    dplyr::select(SurveyId, SurveyYear, FileType, FileFormat, FileName,
                  FileDateLastModified) |>
    dplyr::arrange(SurveyYear, FileType)

  log_msg("API lists ", nrow(ir), " IR and ", nrow(ge), " GE files for years ",
          paste(cfg$survey_years, collapse = ", "))
  missing_years <- setdiff(cfg$survey_years, ir$SurveyYear)
  if (length(missing_years)) {
    warning("No DHS IR file listed for: ", paste(missing_years, collapse = ", "),
            ". Check the survey type/year on dhsprogram.com.")
  }

  # ---- 4. Download, one file at a time --------------------------------------
  # One at a time so a file your project can't access yet (typically GPS)
  # doesn't stop the others. download_option = "both" keeps the original zip
  # AND an .rds copy. Already-downloaded files come from the rdhs cache.
  download_one <- function(fname) {
    out <- tryCatch(rdhs::get_datasets(fname, download_option = "both"),
                    error = function(e) conditionMessage(e))
    p <- if (is.list(out)) as.character(out[[1]])[1] else as.character(out)[1]
    if (!is.na(p) && file.exists(p)) "downloaded" else paste("FAILED:", p)
  }
  wanted$status <- vapply(wanted$FileName, download_one, character(1), USE.NAMES = FALSE)

  # ---- 5. Manifest (file list only: safe for GitHub) -------------------------
  readr::write_csv(wanted, "output/tables/dhs_manifest.csv")
  print(tibble::as_tibble(wanted[, c("SurveyYear", "FileType", "FileName", "status")]), n = Inf)

  n_ok <- sum(wanted$status == "downloaded")

  # ---- 6. Back up to S3 --------------------------------------------------------
  # Whatever downloaded is copied to S3 now, so it survives an Onyxia restart.
  # The "done" marker is only written once every file is in, so re-running
  # after GPS approval downloads just the missing files.
  if (n_ok > 0) s3_push(cfg$dir_dhs_raw, s3_rel_raw)
  if (n_ok < nrow(wanted)) {
    log_msg("WARNING: ", nrow(wanted) - n_ok, " of ", nrow(wanted),
            " files not downloaded (see 'status'). If they are GPS files, your ",
            "GPS request is not approved yet: re-run this script once it is.")
  } else {
    writeLines(c(years_key, format(Sys.time())), done_file)
    s3_push(file.path(cfg$dir_dhs_raw, "rdhs_done.txt"),
            file.path(s3_rel_raw, "rdhs_done.txt"))
    log_msg("All ", n_ok, " files downloaded and backed up to S3")
  }
  log_msg("01_download_dhs: done")
}