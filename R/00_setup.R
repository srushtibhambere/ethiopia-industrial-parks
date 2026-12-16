# =============================================================================
# R/00_setup.R — project set-up, run at the start of every session
# -----------------------------------------------------------------------------
# Every later script starts with:   source("R/00_setup.R")
#
# What it does
#   1. Checks you are in the repo root and defines all paths and settings (cfg).
#   2. Installs missing packages, then loads them.
#   3. Loads your DHS credentials (from .Renviron or Onyxia secrets) and
#      checks they are there, without printing them.
#   4. Checks the connection to your Onyxia S3 storage (where DHS files live).
#   5. Defines helper functions used by every script:
#        log_msg()   – timestamped message to console + logs/pipeline.log
#        s3_push()   – copy a local file/folder to S3
#        s3_pull()   – copy a file/folder from S3 to local
#        git_save()  – commit code + outputs and push to GitHub (never data)
#
# Run it on its own the first time:   source("R/00_setup.R")
# and paste the console output back.
# =============================================================================

# ---- 1. Location and settings -----------------------------------------------
if (!file.exists("config/parks.csv") || !dir.exists(".git")) {
  stop("Run this from the repo root, e.g. setwd('~/work/ethiopia-industrial-parks')")
}

cfg <- list(
  # Folders (data/ is git-ignored)
  dir_dhs_raw  = "data/raw/dhs",          # rdhs download cache
  dir_interim  = "data/interim",          # cleaned intermediate files
  dir_tables   = "output/tables",
  dir_figures  = "output/figures",
  dir_logs     = "logs",
  parks_file   = "config/parks.csv",

  # Analysis settings
  country_code = "ET",                    # DHS code for Ethiopia
  survey_years = c(2000, 2005, 2011, 2016, 2019, 2024),  # 2024 = 2024-25 EDHS (fieldwork Aug 2024-Apr 2025)
  band_breaks  = c(0, 50, 100, 150, 200, Inf),          # km
  band_labels  = c("0-50 km", "50-100 km", "100-150 km",
                   "150-200 km", "200+ km"),
  tfr_period   = 60,                      # months before interview (5-year TFR)
  ages         = c(15, 49),

  # S3 storage on Onyxia.
  # Set S3_BUCKET in .Renviron or as an Onyxia secret; on SSP Cloud your
  # personal bucket is normally your Onyxia username.
  s3_bucket    = Sys.getenv("S3_BUCKET", unset = ""),
  s3_prefix    = "ethiopia-industrial-parks"          # folder inside the bucket
)

for (d in c(cfg$dir_dhs_raw, cfg$dir_interim, cfg$dir_tables,
            cfg$dir_figures, cfg$dir_logs)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ---- 2. Packages -------------------------------------------------------------
pkgs <- c(
  "rdhs",       # DHS API + dataset download
  "haven",      # read Stata .DTA files
  "dplyr", "tidyr", "purrr", "readr", "stringr",
  "sf",         # spatial: distances from clusters to parks
  "DHS.rates",  # fertility rates (ASFR/TFR) the DHS way
  "ggplot2",
  "jsonlite",
  "aws.s3"     # read/write your Onyxia S3 storage
)
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))

# ---- 3. Helper: logging ------------------------------------------------------
log_msg <- function(...) {
  line <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", ...)
  message(line)
  cat(line, "\n", file = file.path(cfg$dir_logs, "pipeline.log"), append = TRUE)
}

# ---- 4. DHS credentials ------------------------------------------------------
# Either a .Renviron file in the repo root (git-ignored), or Onyxia secrets
# injected as environment variables. Required names:
#   DHS_EMAIL, DHS_PASSWORD, DHS_PROJECT  (exact project title on dhsprogram.com)
if (file.exists(".Renviron")) readRenviron(".Renviron")

creds_needed <- c("DHS_EMAIL", "DHS_PASSWORD", "DHS_PROJECT")
creds_ok <- nzchar(Sys.getenv(creds_needed))
names(creds_ok) <- creds_needed

# ---- 5. S3 storage -----------------------------------------------------------
# Uses the aws.s3 R package. Onyxia injects the S3 credentials into every
# service as environment variables (AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY,
# AWS_SESSION_TOKEN, AWS_S3_ENDPOINT). They expire after some days: if S3 calls
# start failing with 403, restart the service (or refresh them from your
# Onyxia account page) and re-source this file.
# Objects are stored as:  <bucket>/ethiopia-industrial-parks/<relative path>
s3_env_ok <- all(nzchar(Sys.getenv(c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY",
                                     "AWS_S3_ENDPOINT"))))
s3_ready  <- function() s3_env_ok && nzchar(cfg$s3_bucket)

s3_key <- function(rel) paste(cfg$s3_prefix, sub("^\\./", "", rel), sep = "/")

# Copy a local file, or every file in a local folder, to S3.
s3_push <- function(local, remote_rel = local) {
  if (!s3_ready()) stop("S3 not configured (see setup report).")
  files <- if (dir.exists(local)) list.files(local, recursive = TRUE, full.names = TRUE) else local
  # A failed backup (usually expired Onyxia credentials) only warns: the
  # script carries on and its local outputs are still written.
  for (f in files) {
    rel <- if (dir.exists(local)) file.path(remote_rel, sub(paste0("^", local, "/?"), "", f)) else remote_rel
    ok <- tryCatch(
      suppressMessages(aws.s3::put_object(file = f, object = s3_key(rel), bucket = cfg$s3_bucket,
                                          region = "", multipart = file.size(f) > 50e6,
                                          show_progress = FALSE)),
      error = function(e) FALSE)
    if (!isTRUE(ok)) {
      warning("S3 backup failed for ", f, ". Credentials have probably expired: ",
              "restart the Onyxia service (or refresh them from your account page) and re-run to back up. Local files are fine.",
              call. = FALSE)
      log_msg("S3 push FAILED: ", f)
      return(invisible(FALSE))
    }
  }
  log_msg("S3 push: ", length(files), " file(s) from ", local)
  invisible(TRUE)
}

# Copy a file, or everything under a folder, from S3 to local.
s3_pull <- function(remote_rel, local = remote_rel) {
  if (!s3_ready()) stop("S3 not configured (see setup report).")
  objs <- aws.s3::get_bucket_df(bucket = cfg$s3_bucket, prefix = s3_key(remote_rel),
                                region = "", max = Inf)
  if (nrow(objs) == 0) stop("Nothing on S3 under: ", s3_key(remote_rel))
  for (k in objs$Key) {
    rel  <- sub(paste0("^", s3_key(remote_rel), "/?"), "", k)
    dest <- if (nzchar(rel)) file.path(local, rel) else local
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    aws.s3::save_object(object = k, bucket = cfg$s3_bucket, file = dest, region = "")
  }
  log_msg("S3 pull: ", nrow(objs), " file(s) into ", local)
  invisible(TRUE)
}

# TRUE if anything exists on S3 under this relative path.
s3_exists <- function(remote_rel) {
  if (!s3_ready()) return(FALSE)
  objs <- tryCatch(aws.s3::get_bucket_df(bucket = cfg$s3_bucket, prefix = s3_key(remote_rel),
                                         region = "", max = 1),
                   error = function(e) data.frame())
  nrow(objs) > 0
}

# ---- 6. Helper: save work to GitHub -----------------------------------------
# Stages ONLY code, config, docs and outputs. data/ is never staged, and the
# pre-commit hook blocks data files as a second safety net.
git_save <- function(message_text) {
  paths <- c("R", "config", "output", "README.md", ".gitignore")
  paths <- paths[file.exists(paths)]
  system2("git", c("add", paths))
  staged <- system2("git", c("diff", "--cached", "--name-only"), stdout = TRUE)
  if (length(staged) == 0) {
    log_msg("git_save: nothing to commit")
    return(invisible(FALSE))
  }
  if (system2("git", c("commit", "-m", shQuote(message_text))) != 0)
    stop("git commit failed (pre-commit hook may have blocked a data file).")
  if (system2("git", "push") != 0) stop("git push failed: check your GitHub token.")
  log_msg("git_save: pushed ", length(staged), " file(s): ", message_text)
  invisible(TRUE)
}

# ---- 7. Report ---------------------------------------------------------------
cat("\n================ SETUP REPORT ================\n")
cat("R version        :", R.version.string, "\n")
cat("Working directory:", getwd(), "\n")
cat("Packages loaded  :", paste(pkgs, collapse = ", "), "\n")
cat("Parks file       :", nrow(readr::read_csv(cfg$parks_file, show_col_types = FALSE)),
    "parks in", cfg$parks_file, "\n")
cat("DHS credentials  :", paste(sprintf("%s=%s", names(creds_ok),
                                        ifelse(creds_ok, "set", "MISSING")),
                                collapse = "  "), "\n")
cat("S3 credentials   :", if (s3_env_ok) paste0("set (endpoint ", Sys.getenv("AWS_S3_ENDPOINT"), ")")
                          else "MISSING (AWS_* env vars)", "\n")
cat("S3 bucket        :", if (nzchar(cfg$s3_bucket)) cfg$s3_bucket else "NOT SET (S3_BUCKET)", "\n")
if (s3_ready()) {
  # Round-trip test: write a tiny file to S3, read it back, delete it.
  test_key <- s3_key("_setup_test.txt")
  s3_test <- tryCatch({
    tmp <- tempfile(); writeLines("ok", tmp)
    aws.s3::put_object(file = tmp, object = test_key, bucket = cfg$s3_bucket,
                       region = "", show_progress = FALSE)
    back <- tempfile()
    aws.s3::save_object(object = test_key, bucket = cfg$s3_bucket, file = back, region = "")
    aws.s3::delete_object(object = test_key, bucket = cfg$s3_bucket, region = "")
    if (identical(readLines(back), "ok")) "OK (write/read/delete)" else "FAILED (read-back mismatch)"
  }, error = function(e) paste("FAILED:", conditionMessage(e)))
  cat("S3 round-trip    :", s3_test, "\n")
}
cat("Git remote       :", system2("git", c("remote", "get-url", "origin"), stdout = TRUE), "\n")
cat("==============================================\n\n")

if (!all(creds_ok)) {
  message("DHS credentials missing. Copy .Renviron.example to .Renviron and fill it in, ",
          "or add them as Onyxia secrets, then re-run.")
}
log_msg("setup complete")