#!/usr/bin/env Rscript
# =============================================================================
# main.R
# Purpose: Orchestrate the full uEMA vs EMA longitudinal analysis pipeline.
#          Runs scripts 01–05 in sequence, passing outputs of earlier stages
#          as inputs to later ones.
#
# Usage:
#   Rscript main.R \
#     --daily_report       <path/to/daily_report.csv> \
#     --participant_status <path/to/participant_status_tracking_v2.csv> \
#     --missing_notes      <path/to/missing_data_notes.csv> \
#     --burden_file        <path/to/perceived_burden.csv> \
#     --ema_file           <path/to/EMA_data.csv> \
#     --uema_dir           <path/to/uema_response_csvs/> \
#     --output_dir         <path/to/output/> \
#     [--min_months        6] \
#     [--demo_file         <path/to/demo_data_v1.csv>] \
#     [--skip              "01,03"]   # comma-separated script numbers to skip
#
# Individual stages can also be run standalone. See scripts/0N_*.R for usage.
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(optparse, logger)

# --- CLI arguments -----------------------------------------------------------
opt_list <- list(
  make_option("--daily_report",
              type = "character", help = "Path to combined daily report CSV"),
  make_option("--participant_status",
              type = "character", help = "Path to participant status tracking CSV"),
  make_option("--missing_notes",
              type = "character", help = "Path to missing data notes CSV"),
  make_option("--burden_file",
              type = "character", help = "Path to perceived_burden.csv"),
  make_option("--ema_file",
              type = "character", help = "Path to EMA_data.csv (response level)"),
  make_option("--uema_dir",
              type = "character",
              help = "Folder of watch_promptresponse_*@timestudy_com.csv files"),
  make_option("--output_dir",
              type = "character", help = "Root output directory"),
  make_option("--min_months",
              type = "integer", default = 6,
              help = "Minimum months of data per participant [default: 6]"),
  make_option("--demo_file",
              type = "character", default = NULL,
              help = "Optional: path to demographic data CSV (enables covariate models)"),
  make_option("--skip",
              type = "character", default = "",
              help = "Comma-separated script numbers to skip, e.g. '03,04'")
)
opt <- parse_args(OptionParser(option_list = opt_list))

required_args <- c("daily_report", "participant_status", "missing_notes",
                   "burden_file", "ema_file", "uema_dir", "output_dir")
if (any(sapply(opt[required_args], is.null))) {
  stop(paste("Required arguments missing:",
             paste(required_args[sapply(opt[required_args], is.null)],
                   collapse = ", ")))
}

skip_stages <- trimws(strsplit(opt$skip, ",")[[1]])
log_threshold(INFO)
log_info("Starting full pipeline. Output root: {opt$output_dir}")
log_info("Skipping stages: {if (length(skip_stages) == 0) 'none' else paste(skip_stages, collapse=', ')}")

# --- Stage output directories ------------------------------------------------
dir_01 <- file.path(opt$output_dir, "01_clean")
dir_02 <- file.path(opt$output_dir, "02_compliance")
dir_03 <- file.path(opt$output_dir, "03_day_trends")
dir_04 <- file.path(opt$output_dir, "04_burden")
dir_05 <- file.path(opt$output_dir, "05_correlation")

# --- Helper: build and run a script command ----------------------------------
run_stage <- function(stage_num, script, args_vec) {
  if (stage_num %in% skip_stages) {
    log_info("Skipping stage {stage_num}")
    return(invisible(NULL))
  }
  args_str <- paste(args_vec, collapse = " ")
  cmd      <- sprintf("Rscript %s %s", script, args_str)
  log_info("=== Stage {stage_num}: {script} ===")
  log_info("Command: {cmd}")
  exit_code <- system(cmd)
  if (exit_code != 0) {
    stop(sprintf("Stage %s failed with exit code %d. See output above.", stage_num, exit_code))
  }
  log_info("Stage {stage_num} complete.")
}

# --- Stage 01: Load and clean -----------------------------------------------
run_stage("01", "scripts/01_load_and_clean.R", c(
  "--daily_report",       shQuote(opt$daily_report),
  "--participant_status", shQuote(opt$participant_status),
  "--missing_notes",      shQuote(opt$missing_notes),
  "--output_dir",         shQuote(dir_01),
  "--min_months",         opt$min_months
))

# --- Stage 02: Compliance analysis ------------------------------------------
demo_arg <- if (!is.null(opt$demo_file)) {
  paste("--demo_file", shQuote(opt$demo_file))
} else ""

run_stage("02", "scripts/02_compliance_analysis.R", c(
  "--time_df",    shQuote(file.path(dir_01, "time_df_clean.csv")),
  "--burst_df",   shQuote(file.path(dir_01, "burst_df_clean.csv")),
  "--output_dir", shQuote(dir_02),
  demo_arg
))

# --- Stage 03: Day-level trends and seasonality plots -----------------------
run_stage("03", "scripts/03_day_trends_plots.R", c(
  "--time_df",            shQuote(file.path(dir_01, "time_df_clean.csv")),
  "--burst_df",           shQuote(file.path(dir_01, "burst_df_clean.csv")),
  "--participant_status", shQuote(file.path(dir_01, "participant_status.csv")),
  "--output_dir",         shQuote(dir_03)
))

# --- Stage 04: Perceived burden analysis ------------------------------------
run_stage("04", "scripts/04_burden_analysis.R", c(
  "--burden_file", shQuote(opt$burden_file),
  "--output_dir",  shQuote(dir_04)
))

# --- Stage 05: uEMA–EMA construct correlation --------------------------------
run_stage("05", "scripts/05_uema_ema_correlation.R", c(
  "--ema_file",          shQuote(opt$ema_file),
  "--uema_dir",          shQuote(opt$uema_dir),
  "--participant_list",  shQuote(file.path(dir_01, "time_df_clean.csv")),
  "--participant_status", shQuote(opt$participant_status),
  "--output_dir",        shQuote(dir_05)
))

log_info("Full pipeline complete. All outputs written under {opt$output_dir}")
