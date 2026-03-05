# =============================================================================
# R/utils.R
# Purpose: Shared data loading and cleaning utilities for the uEMA vs EMA
#          longitudinal analysis pipeline.
#
# All functions here were deduplicated from three notebooks that each contained
# identical copies:
#   - exploration_and_data_cleaning.Rmd
#   - tochi_uema_ema_compliance.Rmd
#   - day_trends_plotting.Rmd
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(dplyr, plyr, readr, logger)

# --- Operator ----------------------------------------------------------------
`%!in%` <- Negate(`%in%`)

# --- Constants (prompt rate rubric) ------------------------------------------
# uEMA: (24 - sleep - 0.5) * 4 prompts/hr
# EMA:  (24 - sleep - 1.0) * 1 prompt/hr
UEMA_PER_HOUR    <- 4.0
EMA_PER_HOUR     <- 1.0
UEMA_BUFFER_HOUR <- 0.5
EMA_BUFFER_HOUR  <- 1.0
DAY_HOUR         <- 24.0

# --- Known data corrections --------------------------------------------------
# Participant whose ID was changed mid-study
CHANGED_ID_OLD <- "upliftedsulfatedreamboat@timestudy_com"
CHANGED_ID_NEW <- "startlingrevengevillage@timestudy_com"
# Internal test accounts to exclude
INTERNAL_IDS   <- c("stephen4_internal@timestudy_com",
                    "stephen6_internal@timestudy_com")
# Outlier participants (confirmed data anomalies)
OUTLIER_IDS    <- c("uniformlyharmfulbush@timestudy_com",
                    "penpalsandbanklifting@timstudy_com")


#' Load daily report CSV.
#' @param path Path to combined daily report CSV.
#' @return data.frame
load_daily_report <- function(path) {
  log_info("Loading daily report from {path}")
  df <- read.csv(path, header = TRUE, stringsAsFactors = FALSE)
  log_info("Loaded {nrow(df)} rows x {ncol(df)} cols")
  df
}


#' Fix known participant ID changes and remove internal test accounts.
#' Canonical version — was copy-pasted identically in 3 notebooks.
#' @param df data.frame with column participant_ID
#' @return data.frame
fix_participant_ids <- function(df) {
  df$participant_ID[df$participant_ID == CHANGED_ID_OLD] <- CHANGED_ID_NEW
  df <- subset(df, !df$participant_ID %in% INTERNAL_IDS)
  log_info("Fixed participant IDs. Rows remaining: {nrow(df)}")
  df
}


#' Load and standardise the participant status tracking file.
#' Adds @timestudy_com suffix and assigns consistent column names.
#' @param path Path to participant_status_tracking CSV.
#' @return data.frame with standard column names
load_participant_status <- function(path) {
  log_info("Loading participant status from {path}")
  df <- read.csv(path, sep = ",", header = TRUE, stringsAsFactors = FALSE)
  names(df) <- c(
    "record_id", "participant_id", "participant_status",
    "consent_date", "date_completed", "date_withdrew",
    "date_unenrolled", "date_device_mailed", "device_id",
    "watch_assign_date", "exit_interview_date"
  )
  df$participant_id <- paste0(df$participant_id, "@timestudy_com")
  log_info("Loaded status for {nrow(df)} participants")
  df
}


#' Return participant IDs that were never assigned a watch.
#' @param status_df Output of load_participant_status()
#' @return character vector
get_no_watch_users <- function(status_df) {
  no_watch_df <- subset(status_df, status_df$watch_assign_date == "")
  unique(no_watch_df$participant_id)
}


#' Return watch-assigned participants with training date as POSIXct.
#' @param status_df Output of load_participant_status()
#' @return data.frame
get_watch_users <- function(status_df) {
  df <- subset(status_df, status_df$watch_assign_date != "")
  df$watch_training_day <- as.POSIXct(df$watch_assign_date, format = "%m/%d/%Y")
  df
}


#' Keep only participants with at least num_months * 30 daily report rows.
#' Canonical version — was copy-pasted identically in 3 notebooks.
#' @param df data.frame with column participant_ID
#' @param num_months integer minimum months of data required
#' @return filtered data.frame
keep_n_months_completed <- function(df, num_months) {
  num_days <- num_months * 30
  tt <- table(df$participant_ID)
  result <- subset(df, df$participant_ID %in% names(tt[tt >= num_days]))
  log_info("Kept {length(unique(result$participant_ID))} participants with >= {num_months} months of data")
  result
}


#' Filter uEMA rows to only those after the participant's watch training date.
#' Canonical version — was a for-loop copy-pasted identically in 3 notebooks.
#' @param time_df data.frame of TIME-mode rows; must have participant_ID and date columns
#' @param watch_users_df Output of get_watch_users()
#' @return filtered time_df
filter_watch_training_dates <- function(time_df, watch_users_df) {
  if (!"date_stamp" %in% names(time_df)) {
    time_df$date_stamp <- as.POSIXct(time_df$date, format = "%Y-%m-%d")
  }
  p_ids <- unique(time_df$participant_ID)
  for (p_id in p_ids) {
    start_date <- watch_users_df$watch_training_day[watch_users_df$participant_id == p_id]
    if (length(start_date) == 0) next
    time_df <- time_df[!(time_df$participant_ID == p_id &
                           time_df$date_stamp <= start_date), ]
  }
  log_info("After watch-training filter: {nrow(time_df)} rows")
  time_df
}


#' Compute expected number of daily prompts from reported sleep hours.
#' Rubric: uEMA = (24 - sleep - 0.5) * 4; EMA = (24 - sleep - 1) * 1
#' Canonical version — constants and formula copy-pasted in 3 notebooks.
#' @param time_df uEMA daily rows (must have sleep_time_reported_hr)
#' @param burst_df EMA daily rows (must have sleep_time_reported_hr)
#' @return list(time_df, burst_df) with expected prompt count columns added
compute_expected_prompts <- function(time_df, burst_df) {
  time_df$uema_expected_num <- as.integer(
    (DAY_HOUR - time_df$sleep_time_reported_hr - UEMA_BUFFER_HOUR) * UEMA_PER_HOUR
  )
  burst_df$burst_ema_expected_num <- as.integer(
    (DAY_HOUR - burst_df$sleep_time_reported_hr - EMA_BUFFER_HOUR) * EMA_PER_HOUR
  )
  list(time_df = time_df, burst_df = burst_df)
}


#' Cap compliance and completion rates at 1.0.
#' Canonical version — copy-pasted identically in 3 notebooks.
#' @param time_df uEMA daily rows
#' @param burst_df EMA daily rows
#' @return list(time_df, burst_df)
cap_rates <- function(time_df, burst_df) {
  time_df$uema_completion_rate[time_df$uema_completion_rate > 1.0]         <- 1.0
  time_df$uema_compliance_rate[time_df$uema_compliance_rate > 1.0]         <- 1.0
  burst_df$burst_ema_completion_rate[burst_df$burst_ema_completion_rate > 1.0] <- 1.0
  burst_df$burst_ema_compliance_rate[burst_df$burst_ema_compliance_rate > 1.0] <- 1.0
  list(time_df = time_df, burst_df = burst_df)
}


#' Load missing-data exclusion notes and parse date columns.
#' @param path Path to missing_data_notes CSV.
#' @return data.frame of EXCLUDE rows with POSIXct date columns
load_missing_notes <- function(path) {
  log_info("Loading missing data notes from {path}")
  df <- read.csv(path, sep = ",", header = TRUE, stringsAsFactors = FALSE)
  df <- subset(df, df$ACTION == "EXCLUDE")
  df$START_DATE <- ifelse(df$START_DATE == "", df$END_DATE,   df$START_DATE)
  df$END_DATE   <- ifelse(df$END_DATE   == "", df$START_DATE, df$END_DATE)
  df$START_DATE <- as.POSIXct(df$START_DATE, format = "%Y-%m-%d")
  df$END_DATE   <- as.POSIXct(df$END_DATE,   format = "%Y-%m-%d")
  df$P_ID <- paste0(df$P_ID, "@timestudy_com")
  df
}


#' Remove the global exclusion window (ALL_PARTICIPANTS rows) from a report df.
#' @param report_df data.frame with date_stamp column
#' @param missing_df Output of load_missing_notes()
#' @return filtered report_df
filter_global_exclusion <- function(report_df, missing_df) {
  all_row <- subset(missing_df,
                    missing_df$P_ID == "ALL_PARTICIPANTS@timestudy_com")
  if (nrow(all_row) == 0) return(report_df)
  start  <- all_row$START_DATE
  end    <- all_row$END_DATE
  result <- report_df[(report_df$date_stamp <= start |
                         report_df$date_stamp >= end), ]
  log_info("After global exclusion filter: {nrow(result)} rows")
  result
}


#' Filter per-participant, per-device exclusion date ranges.
#' Canonical version — was copy-pasted identically in 3 notebooks as
#' filter_exclusion_dates().
#' @param report_df data.frame with participant_ID and date_stamp columns
#' @param missing_df Output of load_missing_notes()
#' @param device "PHONE", "WATCH", or "BOTH"
#' @return filtered report_df
filter_exclusion_dates <- function(report_df, missing_df, device) {
  missing_df <- subset(missing_df,
                       missing_df$DEVICE == device | missing_df$DEVICE == "BOTH")
  missing_df <- subset(missing_df,
                       missing_df$P_ID != "ALL_PARTICIPANTS@timestudy_com")
  pid_list <- unique(missing_df$P_ID)
  for (pid in pid_list) {
    pid_subset <- subset(missing_df, missing_df$P_ID == pid)
    for (i in seq_len(nrow(pid_subset))) {
      start_date <- pid_subset$START_DATE[i]
      end_date   <- pid_subset$END_DATE[i]
      to_remove  <- subset(report_df, report_df$participant_ID == pid)
      to_remove  <- to_remove[to_remove$date_stamp >= start_date &
                                 to_remove$date_stamp <= end_date, ]
      report_df  <- dplyr::setdiff(report_df, to_remove)
    }
  }
  log_info("After {device} exclusion filter: {nrow(report_df)} rows")
  report_df
}


#' Remove known outlier participants.
#' Canonical version — was copy-pasted identically in 3 notebooks.
#' @param df data.frame with participant_ID column
#' @return filtered data.frame
remove_outliers_from_df <- function(df) {
  result <- subset(df, !df$participant_ID %in% OUTLIER_IDS)
  log_info("Removed outliers. Rows remaining: {nrow(result)}")
  result
}


#' Aggregate uEMA daily rows to participant level with rates.
#' Canonical version — was duplicated in exploration_and_data_cleaning.Rmd
#' and tochi_uema_ema_compliance.Rmd.
#' @param df time_df subset with uema columns
#' @return participant-level data.frame
aggregate_time_df <- function(df) {
  df1        <- df[, c("participant_ID", "uema_completed_num",
                       "uema_prompted_num", "uema_expected_num")]
  num_days   <- df %>% dplyr::count(participant_ID)
  df2        <- aggregate(. ~ participant_ID, df1, sum)
  df3        <- aggregate(uema_validation_perc ~ participant_ID, df,
                          mean, na.rm = TRUE, na.action = na.pass)
  df2$num_time_days <- num_days$n
  df2 <- plyr::join(df2, df3, by = "participant_ID")
  df2$uema_completion_rate <- df2$uema_completed_num / df2$uema_prompted_num
  df2$uema_compliance_rate <- df2$uema_completed_num / df2$uema_expected_num
  df2
}


#' Aggregate EMA daily rows to participant level with rates.
#' Canonical version — was duplicated in exploration_and_data_cleaning.Rmd
#' and tochi_uema_ema_compliance.Rmd.
#' @param df burst_df subset with burst_ema columns
#' @return participant-level data.frame
aggregate_burst_df <- function(df) {
  num_cols <- c("burst_ema_completed_num",
                "burst_ema_original_prompted_num",
                "burst_ema_expected_num")
  df[num_cols] <- lapply(df[num_cols], as.numeric)
  df1        <- df[, c("participant_ID", num_cols)]
  num_days   <- df %>% dplyr::count(participant_ID)
  df2        <- aggregate(. ~ participant_ID, df1, sum)
  df2$num_burst_days     <- num_days$n
  df2$burst_completion_rate <- df2$burst_ema_completed_num /
    df2$burst_ema_original_prompted_num
  df2$burst_compliance_rate <- df2$burst_ema_completed_num /
    df2$burst_ema_expected_num
  df2
}


#' Replace email-style participant IDs with anonymous labels P1, P2, ...
#' @param df data.frame with participant_ID column
#' @return df with anonymised participant_ID
anonymise_participant_ids <- function(df) {
  df$participant_ID <- as.character(df$participant_ID)
  df$participant_ID <- as.numeric(as.factor(df$participant_ID))
  df$participant_ID <- paste0("P", df$participant_ID)
  df
}
