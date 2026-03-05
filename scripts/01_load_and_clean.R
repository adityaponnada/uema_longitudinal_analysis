#!/usr/bin/env Rscript
# =============================================================================
# scripts/01_load_and_clean.R
# Purpose: Load raw daily report data, apply all participant and date
#          filtering, compute expected prompt counts, cap rates, and export
#          cleaned uEMA (TIME-mode) and EMA (BURST-mode) day-level CSVs.
#
# Usage:
#   Rscript scripts/01_load_and_clean.R \
#     --daily_report       <path/to/daily_report.csv> \
#     --participant_status <path/to/participant_status_tracking_v2.csv> \
#     --missing_notes      <path/to/missing_data_notes.csv> \
#     --output_dir         <path/to/output/> \
#     [--min_months        6]
#
# Inputs:
#   daily_report.csv                — combined daily report for all participants
#   participant_status_tracking_v2.csv — participant metadata + watch dates
#   missing_data_notes.csv          — technical exclusion windows
#
# Outputs:
#   <output_dir>/time_df_clean.csv      — cleaned uEMA (TIME) day-level data
#   <output_dir>/burst_df_clean.csv     — cleaned EMA  (BURST) day-level data
#   <output_dir>/participant_status.csv — participant status lookup table
#   <output_dir>/watch_users.csv        — watch-assigned participants + dates
#   <output_dir>/cleaning_summary.txt   — row counts at each pipeline step
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(optparse, dplyr, plyr, logger)

source("R/utils.R")

# --- CLI arguments -----------------------------------------------------------
opt_list <- list(
  make_option("--daily_report",
              type = "character", help = "Path to combined daily report CSV"),
  make_option("--participant_status",
              type = "character", help = "Path to participant status tracking CSV"),
  make_option("--missing_notes",
              type = "character", help = "Path to missing data notes CSV"),
  make_option("--output_dir",
              type = "character", help = "Directory to write output files"),
  make_option("--min_months",
              type = "integer", default = 6,
              help = "Minimum months of data per participant [default: 6]")
)
opt <- parse_args(OptionParser(option_list = opt_list))

if (any(sapply(opt[c("daily_report", "participant_status",
                     "missing_notes", "output_dir")], is.null))) {
  stop("--daily_report, --participant_status, --missing_notes, and --output_dir are all required.")
}

dir.create(opt$output_dir, showWarnings = FALSE, recursive = TRUE)
log_threshold(INFO)

# Accumulate a plain-text cleaning summary
summary_lines <- c()
record <- function(msg) {
  log_info(msg)
  summary_lines <<- c(summary_lines, msg)
}

# --- Load raw data -----------------------------------------------------------
daily_report_df       <- load_daily_report(opt$daily_report)
participant_status_df <- load_participant_status(opt$participant_status)
record(sprintf("Raw daily report rows: %d", nrow(daily_report_df)))

# --- Fix participant IDs -----------------------------------------------------
daily_report_df <- fix_participant_ids(daily_report_df)
record(sprintf("After ID fix: %d rows", nrow(daily_report_df)))

# --- Derive watch-user sets --------------------------------------------------
no_watch_users <- get_no_watch_users(participant_status_df)
watch_users_df <- get_watch_users(participant_status_df)

# --- Filter: participants never assigned a watch ----------------------------
daily_report_subset <- subset(daily_report_df,
                              !daily_report_df$participant_ID %in% no_watch_users)
record(sprintf("After no-watch filter: %d rows", nrow(daily_report_subset)))

# --- Filter: participants with >= min_months data ----------------------------
daily_report_subset <- keep_n_months_completed(daily_report_subset, opt$min_months)
record(sprintf("After %d-month filter: %d rows", opt$min_months,
               nrow(daily_report_subset)))

# --- Convert sleep/wake timestamps ------------------------------------------
daily_report_subset$current_wake_timestamp <- as.POSIXct(
  daily_report_subset$current_wake_time, format = "%Y-%m-%d %H:%M:%OS")
daily_report_subset$current_sleep_timestamp <- as.POSIXct(
  daily_report_subset$current_sleep_time, format = "%Y-%m-%d %H:%M:%OS")
daily_report_subset$sleep_time_reported_hr <- as.numeric(
  daily_report_subset$sleep_time_reported_hr)

# --- Remove implausible sleep durations -------------------------------------
daily_report_subset <- subset(daily_report_subset,
  daily_report_subset$sleep_time_reported_hr >= 0 &
  daily_report_subset$sleep_time_reported_hr <= 24)
record(sprintf("After sleep-duration filter: %d rows", nrow(daily_report_subset)))

# --- Split into TIME (uEMA) and BURST (EMA) modes ---------------------------
time_df  <- subset(daily_report_subset, daily_report_subset$study_mode == "TIME")
burst_df <- subset(daily_report_subset, daily_report_subset$study_mode == "BURST")
record(sprintf("Split — TIME rows: %d | BURST rows: %d",
               nrow(time_df), nrow(burst_df)))

# --- uEMA: keep only watch-assigned days ------------------------------------
time_df <- subset(time_df, time_df$watch_assigned == "True")
record(sprintf("TIME after watch_assigned==True filter: %d rows", nrow(time_df)))

# --- uEMA: remove days before watch training date ---------------------------
time_df <- filter_watch_training_dates(time_df, watch_users_df)
record(sprintf("TIME after watch-training-date filter: %d rows", nrow(time_df)))

# --- Assign sequential day number per participant × study_mode --------------
time_df  <- time_df  %>%
  dplyr::group_by(participant_ID, study_mode) %>%
  dplyr::mutate(day_num = dplyr::row_number()) %>%
  dplyr::ungroup()
burst_df <- burst_df %>%
  dplyr::group_by(participant_ID, study_mode) %>%
  dplyr::mutate(day_num = dplyr::row_number()) %>%
  dplyr::ungroup()

# --- Convert numeric columns ------------------------------------------------
time_num_cols <- c(
  "uema_prompted_num", "uema_completed_num", "uema_cs_completed",
  "uema_partial_completed_num", "uema_trivia_completed",
  "uema_validation_perc", "uema_undo_num", "uema_resp_time_mean",
  "uema_completion_rate", "uema_compliance_rate"
)
burst_num_cols <- c(
  "burst_ema_completed_num", "burst_ema_original_prompted_num",
  "burst_ema_completion_rate", "burst_ema_compliance_rate"
)
for (col in time_num_cols)  if (col %in% names(time_df))  time_df[[col]]  <- as.numeric(time_df[[col]])
for (col in burst_num_cols) if (col %in% names(burst_df)) burst_df[[col]] <- as.numeric(burst_df[[col]])

# --- Add date stamps ---------------------------------------------------------
time_df$date_stamp   <- as.POSIXct(time_df$date,  format = "%Y-%m-%d")
burst_df$date_stamp  <- as.POSIXct(burst_df$date, format = "%Y-%m-%d")
time_df$date_object  <- time_df$date_stamp
burst_df$date_object <- burst_df$date_stamp

# --- Compute expected prompt counts -----------------------------------------
prompts  <- compute_expected_prompts(time_df, burst_df)
time_df  <- prompts$time_df
burst_df <- prompts$burst_df
burst_df$burst_ema_expected_num          <- as.numeric(burst_df$burst_ema_expected_num)
burst_df$burst_ema_original_prompted_num <- as.numeric(burst_df$burst_ema_original_prompted_num)

# --- Load and apply exclusion date filters ----------------------------------
missing_df <- load_missing_notes(opt$missing_notes)

burst_df <- filter_global_exclusion(burst_df, missing_df)
burst_df <- filter_exclusion_dates(burst_df, missing_df, "PHONE")
time_df  <- filter_exclusion_dates(time_df,  missing_df, "WATCH")
record(sprintf("After exclusion filters — TIME: %d | BURST: %d",
               nrow(time_df), nrow(burst_df)))

# --- Remove outlier participants --------------------------------------------
time_df  <- remove_outliers_from_df(time_df)
burst_df <- remove_outliers_from_df(burst_df)
record(sprintf("After outlier removal — TIME: %d | BURST: %d",
               nrow(time_df), nrow(burst_df)))

# --- Cap rates at 1.0 -------------------------------------------------------
capped   <- cap_rates(time_df, burst_df)
time_df  <- capped$time_df
burst_df <- capped$burst_df

# --- Compute comprehensive uEMA completion rate -----------------------------
# Includes: standard completions + context-sensitive + trivia completions
time_df$uema_all_completion_rate <-
  (time_df$uema_completed_num +
     time_df$uema_cs_completed +
     time_df$uema_trivia_completed) / time_df$uema_prompted_num

# --- Add participant status to day-level frames ----------------------------
status_lookup <- participant_status_df
names(status_lookup)[names(status_lookup) == "participant_id"] <- "participant_ID"

time_df  <- merge(time_df,  status_lookup[, c("participant_ID", "participant_status")],
                  by = "participant_ID", all.x = TRUE)
burst_df <- merge(burst_df, status_lookup[, c("participant_ID", "participant_status")],
                  by = "participant_ID", all.x = TRUE)

record(sprintf("Final unique participants — TIME: %d | BURST: %d",
               length(unique(time_df$participant_ID)),
               length(unique(burst_df$participant_ID))))

# --- Write outputs ----------------------------------------------------------
write.csv(time_df,  file.path(opt$output_dir, "time_df_clean.csv"),
          row.names = FALSE)
write.csv(burst_df, file.path(opt$output_dir, "burst_df_clean.csv"),
          row.names = FALSE)
write.csv(status_lookup,   file.path(opt$output_dir, "participant_status.csv"),
          row.names = FALSE)
write.csv(watch_users_df,  file.path(opt$output_dir, "watch_users.csv"),
          row.names = FALSE)
writeLines(summary_lines,  file.path(opt$output_dir, "cleaning_summary.txt"))

log_info("Script 01 complete. Outputs written to {opt$output_dir}")
