#!/usr/bin/env Rscript
# =============================================================================
# scripts/03_day_trends_plots.R
# Purpose: Generate seasonality plots (compliance/completion over days),
#          participant-count-per-day plots, and device data-loss-source plots
#          for uEMA and EMA, faceted by participant status.
#
# Usage:
#   Rscript scripts/03_day_trends_plots.R \
#     --time_df            <output_01>/time_df_clean.csv \
#     --burst_df           <output_01>/burst_df_clean.csv \
#     --participant_status <output_01>/participant_status.csv \
#     --output_dir         <path/to/output/>
#
# Inputs:
#   time_df_clean.csv      — cleaned uEMA day-level data (from script 01)
#   burst_df_clean.csv     — cleaned EMA day-level data (from script 01)
#   participant_status.csv — participant status lookup (from script 01)
#
# Outputs:
#   <output_dir>/day_trends_summary.txt          — earliest-day descriptives
#   <output_dir>/plots/uema_seasonality_grid.png — 3×2 grid: rates + counts
#   <output_dir>/plots/ema_seasonality_grid.png  — 3×2 grid: rates + counts
#   <output_dir>/plots/uema_data_loss.png        — watch off + DnD over time
#   <output_dir>/plots/ema_data_loss.png         — phone off + DnD over time
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(optparse, dplyr, reshape2, ggplot2, ggpubr, psych, logger)

source("R/utils.R")
source("R/plotting.R")

# --- CLI arguments -----------------------------------------------------------
opt_list <- list(
  make_option("--time_df",
              type = "character", help = "Path to time_df_clean.csv"),
  make_option("--burst_df",
              type = "character", help = "Path to burst_df_clean.csv"),
  make_option("--participant_status",
              type = "character", help = "Path to participant_status.csv"),
  make_option("--output_dir",
              type = "character", help = "Directory for outputs")
)
opt <- parse_args(OptionParser(option_list = opt_list))

if (any(sapply(opt[c("time_df", "burst_df",
                     "participant_status", "output_dir")], is.null))) {
  stop("All four arguments are required.")
}

dir.create(opt$output_dir, recursive = TRUE, showWarnings = FALSE)
plots_dir <- file.path(opt$output_dir, "plots")
dir.create(plots_dir, showWarnings = FALSE, recursive = TRUE)
log_threshold(INFO)

# --- Load data ---------------------------------------------------------------
log_info("Loading cleaned data")
time_df  <- read.csv(opt$time_df,  stringsAsFactors = FALSE)
burst_df <- read.csv(opt$burst_df, stringsAsFactors = FALSE)

# --- Ensure numeric rate columns --------------------------------------------
time_df$uema_completion_rate  <- as.numeric(time_df$uema_completion_rate)
time_df$uema_compliance_rate  <- as.numeric(time_df$uema_compliance_rate)
burst_df$burst_ema_completion_rate <- as.numeric(burst_df$burst_ema_completion_rate)
burst_df$burst_ema_compliance_rate <- as.numeric(burst_df$burst_ema_compliance_rate)

# Unified column names so plot_seasonality() works for both data frames
time_df$compliance_rate  <- time_df$uema_compliance_rate
time_df$completion_rate  <- time_df$uema_completion_rate
burst_df$compliance_rate <- burst_df$burst_ema_compliance_rate
burst_df$completion_rate <- burst_df$burst_ema_completion_rate

# --- Earliest-day descriptives ----------------------------------------------
log_info("Computing earliest-day descriptives")
time_earliest <- time_df %>%
  dplyr::group_by(participant_ID) %>%
  dplyr::filter(day_num == min(day_num)) %>%
  dplyr::ungroup()

sink(file.path(opt$output_dir, "day_trends_summary.txt"))
cat("=== Days until uEMA data collection started (per participant) ===\n")
print(describe(time_earliest$day_num))
cat(sprintf("\nIQR: %.1f\n", IQR(time_earliest$day_num)))
print(quantile(time_earliest$day_num, c(0.25, 0.75)))
cat("\n=== By participant status ===\n")
print(describeBy(time_earliest$day_num,
                 group = time_earliest$participant_status))
sink()

# --- Seasonality + participant-count plots ----------------------------------
log_info("Generating seasonality and participant count plots")
statuses <- c("Completed", "Withdrew", "Unenrolled")

make_plots <- function(df, type, statuses) {
  max_days <- if (type == "uema") 260 else 100
  season_plots <- lapply(statuses, function(s) {
    df_s <- subset(df, df$participant_status == s)
    plot_seasonality(df_s, day_col = "day_num",
                     status_type = s, max_days = max_days)
  })
  count_plots <- lapply(statuses, function(s) {
    df_s <- subset(df, df$participant_status == s)
    plot_num_participants_by_day(df_s, day_col = "day_num",
                                 type = type, smooth = TRUE)
  })
  list(season = season_plots, count = count_plots)
}

uema_plots <- make_plots(time_df,  "uema", statuses)
ema_plots  <- make_plots(burst_df, "ema",  statuses)

uema_grid <- ggpubr::ggarrange(
  plotlist = c(uema_plots$season, uema_plots$count),
  ncol = 3, nrow = 2)
ema_grid <- ggpubr::ggarrange(
  plotlist = c(ema_plots$season, ema_plots$count),
  ncol = 3, nrow = 2)

save_plot(uema_grid, "uema_seasonality_grid.png", plots_dir,
          width = 15, height = 10)
save_plot(ema_grid,  "ema_seasonality_grid.png",  plots_dir,
          width = 15, height = 10)

# --- Data loss source plots -------------------------------------------------
log_info("Generating data loss plots")

# uEMA: watch off + DnD
if (all(c("watch_off_dur_shut", "watch_dnd_mode_min") %in% names(time_df))) {
  uema_loss <- plot_data_loss_sources(
    time_df, day_col = "day_num",
    off_col = "watch_off_dur_shut", dnd_col = "watch_dnd_mode_min",
    device_label = "Watch", max_days = 260)
  uema_count_all <- plot_num_participants_by_day(
    time_df, day_col = "day_num", type = "uema")
  uema_loss_grid <- ggpubr::ggarrange(uema_loss, uema_count_all,
                                      ncol = 1, nrow = 2)
  save_plot(uema_loss_grid, "uema_data_loss.png", plots_dir,
            width = 5, height = 10)
} else {
  log_warn("Watch loss columns not found in time_df — skipping uEMA data loss plot")
}

# EMA: phone off + DnD
if (all(c("phone_off_min", "phone_dnd_mode_min") %in% names(burst_df))) {
  ema_loss <- plot_data_loss_sources(
    burst_df, day_col = "day_num",
    off_col = "phone_off_min", dnd_col = "phone_dnd_mode_min",
    device_label = "Phone", max_days = 106)
  ema_count_all <- plot_num_participants_by_day(
    burst_df, day_col = "day_num", type = "ema")
  ema_loss_grid <- ggpubr::ggarrange(ema_loss, ema_count_all,
                                     ncol = 1, nrow = 2)
  save_plot(ema_loss_grid, "ema_data_loss.png", plots_dir,
            width = 5, height = 10)
} else {
  log_warn("Phone loss columns not found in burst_df — skipping EMA data loss plot")
}

log_info("Script 03 complete. Plots in {plots_dir}")
