#!/usr/bin/env Rscript
# =============================================================================
# scripts/05_uema_ema_correlation.R
# Purpose: Load response-level uEMA and EMA data, compute per-participant
#          variance for 11 psychological constructs, correlate uEMA vs EMA
#          variance (Pearson), perform residual analysis, and produce
#          scatter plot grids, correlation heatmap, and residual heatmap.
#
# Source notebook: uema_ema_corr.Rmd
#
# Usage:
#   Rscript scripts/05_uema_ema_correlation.R \
#     --ema_file          <path/to/EMA_data.csv> \
#     --uema_dir          <path/to/uema_response_csvs/> \
#     --participant_list  <output_01>/time_df_clean.csv \
#     --participant_status <path/to/participant_status_tracking_v2.csv> \
#     --output_dir        <path/to/output/>
#
# Inputs:
#   EMA_data.csv                      — response-level EMA data (5-point scales)
#   uema_dir/                         — folder of watch_promptresponse_*@timestudy_com.csv
#   time_df_clean.csv                 — from script 01; provides final participant list
#   participant_status_tracking_v2.csv — participant status metadata
#
# Outputs:
#   <output_dir>/correlation_results.txt         — Pearson r, p per construct (all)
#   <output_dir>/correlation_by_status.txt       — Pearson r, p per construct × status
#   <output_dir>/variance_summary.txt            — mean/SD variance per construct
#   <output_dir>/residual_summary.txt            — mean/SD residuals per construct
#   <output_dir>/plots/uema_variance_hist.png    — uEMA construct variance histograms
#   <output_dir>/plots/ema_variance_hist.png     — EMA construct variance histograms
#   <output_dir>/plots/construct_scatter_grid.png       — 3×4 scatter grid (all)
#   <output_dir>/plots/construct_scatter_status_grid.png — 3×4 scatter (by status)
#   <output_dir>/plots/correlation_heatmap.png   — pairwise uEMA×EMA heatmap
#   <output_dir>/plots/residual_heatmap.png      — residual heatmap by participant
#   <output_dir>/plots/mean_residual_hist.png    — histogram of mean residuals
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(optparse, dplyr, reshape2, ggplot2, psych, readr, purrr,
               tidyr, ggrepel, cowplot, logger)

source("R/utils.R")
source("R/plotting.R")

# --- CLI arguments -----------------------------------------------------------
opt_list <- list(
  make_option("--ema_file",
              type = "character", help = "Path to EMA_data.csv"),
  make_option("--uema_dir",
              type = "character",
              help = "Folder containing watch_promptresponse_*@timestudy_com.csv files"),
  make_option("--participant_list",
              type = "character",
              help = "Path to time_df_clean.csv (provides final participant list)"),
  make_option("--participant_status",
              type = "character",
              help = "Path to participant_status_tracking_v2.csv"),
  make_option("--output_dir",
              type = "character", help = "Directory for outputs")
)
opt <- parse_args(OptionParser(option_list = opt_list))

required_args <- c("ema_file", "uema_dir", "participant_list",
                   "participant_status", "output_dir")
if (any(sapply(opt[required_args], is.null))) {
  stop("All five arguments are required.")
}

dir.create(opt$output_dir, recursive = TRUE, showWarnings = FALSE)
plots_dir <- file.path(opt$output_dir, "plots")
dir.create(plots_dir, showWarnings = FALSE, recursive = TRUE)
log_threshold(INFO)

# --- Construct list and rename map ------------------------------------------
CONSTRUCTS <- c("sad", "happy", "fatigue", "relax", "tense", "stress",
                "frust", "nervous", "focus", "control", "routine")

CONSTRUCT_LABELS <- c(
  sad      = "Sadness",    happy   = "Happiness",  fatigue  = "Fatigue",
  relax    = "Relaxation", tense   = "Tension",    stress   = "Stress",
  frust    = "Frustration", nervous = "Nervousness", focus  = "Focus",
  control  = "Control",   routine  = "Routine"
)

# --- Load final participant list --------------------------------------------
log_info("Loading participant list from {opt$participant_list}")
time_df_ref <- read.csv(opt$participant_list, stringsAsFactors = FALSE)
final_participant_list <- unique(time_df_ref$participant_ID)
log_info("Final participant list: {length(final_participant_list)} participants")

# --- Load participant status ------------------------------------------------
log_info("Loading participant status from {opt$participant_status}")
status_raw <- read.csv(opt$participant_status, stringsAsFactors = FALSE)
status_raw$Participant_ID <- paste0(status_raw$Visualizer.ID, "@timestudy_com")
status_df <- subset(status_raw,
                    status_raw$Participant_ID %in% final_participant_list)
status_df <- status_df[, c("Participant_ID", "Participant.Status")]

# --- Load and prepare uEMA response data ------------------------------------
log_info("Loading uEMA response CSVs from {opt$uema_dir}")
uema_files <- list.files(
  path    = opt$uema_dir,
  pattern = "watch_promptresponse_.*@timestudy_com\\.csv$",
  full.names = TRUE
)
if (length(uema_files) == 0) stop("No uEMA CSV files found in --uema_dir")

uema_raw <- purrr::map_df(uema_files, readr::read_csv, show_col_types = FALSE)

keep_uema <- c("Participant_ID", "Question_X_ID", "Answer_Status",
               "Question_X_Text", "Question_X_Answer_Text")
uema_raw <- uema_raw[, keep_uema]

# Keep only answered responses
uema_raw <- subset(uema_raw,
                   Answer_Status %in% c("Completed", "CompletedThenDismissed",
                                        "PartiallyCompleted"))

# Normalise question ID (strip suffix after first underscore)
uema_raw$Question_X_ID <- sub("_.*", "", uema_raw$Question_X_ID)

# Keep only the 11 target constructs
uema_raw <- subset(uema_raw, Question_X_ID %in% CONSTRUCTS)

# Score 3-point responses
uema_raw <- uema_raw %>%
  dplyr::mutate(Answer_Score = dplyr::case_when(
    Question_X_Answer_Text == "Yes"     ~ 3,
    Question_X_Answer_Text == "Sort of" ~ 2,
    Question_X_Answer_Text == "No"      ~ 1,
    TRUE                                ~ NA_real_
  ))
uema_raw <- subset(uema_raw, !is.na(uema_raw$Answer_Score))

# Filter to final participant list
uema_raw <- subset(uema_raw, uema_raw$Participant_ID %in% final_participant_list)
log_info("uEMA responses after filtering: {nrow(uema_raw)} rows, {n_distinct(uema_raw$Participant_ID)} participants")

# --- Load and prepare EMA response data -------------------------------------
log_info("Loading EMA data from {opt$ema_file}")
ema_raw <- read.csv(opt$ema_file, sep = ",", header = TRUE,
                    stringsAsFactors = FALSE)

ema_raw <- subset(ema_raw,
                  Answer_Status %in% c("Completed", "PartiallyCompleted"))

ema_keep <- c("participant_id", "Answer_Status",
              "x01_sad", "x02_happy", "x03_fatigued", "x05_relaxed",
              "x06_tense", "x07_stressed", "x08_frustrated", "x09_nervous",
              "x10_focused", "x11_control", "x14_routine")
ema_raw <- ema_raw[, ema_keep]
colnames(ema_raw) <- c("Participant_ID", "Answer_Status",
                       "sad", "happy", "fatigue", "relax", "tense", "stress",
                       "frust", "nervous", "focus", "control", "routine")

# Add @timestudy_com suffix to match uEMA IDs
ema_raw$Participant_ID <- paste0(ema_raw$Participant_ID, "@timestudy_com")
ema_raw <- subset(ema_raw, ema_raw$Participant_ID %in% final_participant_list)
log_info("EMA responses after filtering: {nrow(ema_raw)} rows, {n_distinct(ema_raw$Participant_ID)} participants")

# --- Compute per-participant variances --------------------------------------
log_info("Computing per-participant variances")

# uEMA: variance per participant × construct (already 3-point scale)
uema_wide_df <- uema_raw %>%
  dplyr::group_by(Participant_ID, Question_X_ID) %>%
  dplyr::summarise(Answer_Score_Var = var(Answer_Score, na.rm = TRUE),
                   .groups = "drop") %>%
  tidyr::pivot_wider(names_from  = Question_X_ID,
                     values_from = Answer_Score_Var)

# EMA: remap 5-point to 3-point before computing variance
ema_3p_df <- ema_raw %>%
  dplyr::mutate(dplyr::across(
    dplyr::all_of(CONSTRUCTS),
    ~ dplyr::case_when(
      . %in% c(4, 5) ~ 3,
      . %in% c(2, 3) ~ 2,
      . == 1          ~ 1,
      TRUE            ~ NA_real_
    )
  ))

ema_3p_wide_df <- ema_3p_df %>%
  dplyr::group_by(Participant_ID) %>%
  dplyr::summarise(
    dplyr::across(dplyr::all_of(CONSTRUCTS), ~ var(., na.rm = TRUE)),
    .groups = "drop"
  )

# Prefix columns
rename_with_prefix <- function(df, prefix) {
  colnames(df)[-1] <- paste0(prefix, "_", colnames(df)[-1])
  df
}

uema_wide_df   <- rename_with_prefix(uema_wide_df,   "uema")
ema_3p_wide_df <- rename_with_prefix(ema_3p_wide_df, "ema")

# --- Observation counts per construct ---------------------------------------
log_info("Computing observation count summaries")

uema_count_df <- uema_raw %>%
  dplyr::group_by(Participant_ID, Question_X_ID) %>%
  dplyr::summarise(Count = dplyr::n(), .groups = "drop")

uema_obs_summary <- uema_count_df %>%
  dplyr::group_by(Question_X_ID) %>%
  dplyr::summarise(
    Median_Count    = median(Count, na.rm = TRUE),
    Percentile_25   = quantile(Count, 0.25, na.rm = TRUE),
    Percentile_75   = quantile(Count, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

ema_count_df <- ema_raw %>%
  dplyr::group_by(Participant_ID) %>%
  dplyr::summarise(
    dplyr::across(dplyr::all_of(CONSTRUCTS),
                  ~ sum(!is.na(.)), .names = "count_{col}"),
    .groups = "drop"
  )
ema_obs_long <- tidyr::pivot_longer(
  ema_count_df, -Participant_ID,
  names_to  = "construct", names_prefix = "count_",
  values_to = "Count"
)
ema_obs_summary <- ema_obs_long %>%
  dplyr::group_by(construct) %>%
  dplyr::summarise(
    Median_Count  = median(Count, na.rm = TRUE),
    Percentile_25 = quantile(Count, 0.25, na.rm = TRUE),
    Percentile_75 = quantile(Count, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

# --- Merge and add participant status ---------------------------------------
# Inner join: keep participants present in both uEMA and EMA
combined_df <- merge(uema_wide_df, ema_3p_wide_df, by = "Participant_ID")
combined_df1 <- merge(combined_df, status_df, by = "Participant_ID")
log_info("Combined participants (uEMA ∩ EMA): {nrow(combined_df1)}")

uema_not_in_ema <- setdiff(uema_wide_df$Participant_ID,
                            ema_3p_wide_df$Participant_ID)
log_info("Participants in uEMA but not EMA: {length(uema_not_in_ema)}")

# --- Variance summary tables ------------------------------------------------
log_info("Writing variance and correlation summaries")

compute_var_summary <- function(wide_df, prefix) {
  constructs_prefixed <- paste0(prefix, "_", CONSTRUCTS)
  purrr::map_dfr(CONSTRUCTS, function(c) {
    col  <- paste0(prefix, "_", c)
    vals <- wide_df[[col]]
    data.frame(construct    = c,
               mean_variance = mean(vals, na.rm = TRUE),
               sd_variance   = sd(vals,   na.rm = TRUE))
  })
}

uema_var_summary  <- compute_var_summary(uema_wide_df,   "uema")
ema_3p_var_summary <- compute_var_summary(ema_3p_wide_df, "ema")

sink(file.path(opt$output_dir, "variance_summary.txt"))
cat("=== uEMA per-participant variance summary (3-point scale) ===\n")
print(uema_var_summary)
cat("\n=== EMA per-participant variance summary (remapped to 3-point) ===\n")
print(ema_3p_var_summary)
cat("\n=== uEMA observation counts per construct (median, IQR) ===\n")
print(uema_obs_summary)
cat("\n=== EMA observation counts per construct (median, IQR) ===\n")
print(ema_obs_summary)
sink()

# --- Pearson correlations ---------------------------------------------------
corr_for_group <- function(df) {
  purrr::map_dfr(CONSTRUCTS, function(c) {
    x <- df[[paste0("uema_", c)]]
    y <- df[[paste0("ema_",  c)]]
    complete_idx <- complete.cases(x, y)
    if (sum(complete_idx) < 3) {
      return(data.frame(construct = c, r = NA_real_, p_value = NA_real_, n = sum(complete_idx)))
    }
    ct <- cor.test(x[complete_idx], y[complete_idx], method = "pearson")
    data.frame(construct = c,
               r         = ct$estimate,
               p_value   = ct$p.value,
               n         = sum(complete_idx))
  })
}

correlation_df           <- corr_for_group(combined_df1)
correlation_df_completed <- corr_for_group(subset(combined_df1, Participant.Status == "Completed"))
correlation_df_withdrew  <- corr_for_group(subset(combined_df1, Participant.Status == "Withdrew"))
correlation_df_unenrolled <- corr_for_group(subset(combined_df1, Participant.Status == "Unenrolled"))

sink(file.path(opt$output_dir, "correlation_results.txt"))
cat("=== Pearson correlation: uEMA vs EMA variance (all participants) ===\n")
print(correlation_df)
sink()

sink(file.path(opt$output_dir, "correlation_by_status.txt"))
cat("=== Pearson correlation by participant status ===\n\n")
cat("--- Completed ---\n");   print(correlation_df_completed)
cat("\n--- Withdrew ---\n");  print(correlation_df_withdrew)
cat("\n--- Unenrolled ---\n"); print(correlation_df_unenrolled)
sink()

# --- Residual analysis ------------------------------------------------------
log_info("Running residual analysis")

residual_df <- data.frame(Participant_ID = combined_df1$Participant_ID)

for (c in CONSTRUCTS) {
  formula    <- as.formula(paste0("ema_", c, " ~ uema_", c))
  lm_model   <- lm(formula, data = combined_df1, na.action = na.exclude)
  resids     <- residuals(lm_model)
  if (length(resids) < nrow(residual_df)) {
    resids <- c(resids, rep(NA_real_, nrow(residual_df) - length(resids)))
  }
  residual_df[[paste0("residual_", c)]] <- resids
}

residual_summary <- purrr::map_dfr(CONSTRUCTS, function(c) {
  vals <- residual_df[[paste0("residual_", c)]]
  data.frame(construct     = c,
             mean_residual = mean(vals, na.rm = TRUE),
             sd_residual   = sd(vals,   na.rm = TRUE))
})

residual_df$mean_residual <- rowMeans(
  residual_df[, paste0("residual_", CONSTRUCTS)], na.rm = TRUE)

sink(file.path(opt$output_dir, "residual_summary.txt"))
cat("=== Residual summary (lm: ema ~ uema per construct) ===\n")
print(residual_summary)
cat("\nOverall mean residual across all constructs:\n")
cat(sprintf("  Mean: %.4f  SD: %.4f\n",
            mean(residual_df$mean_residual, na.rm = TRUE),
            sd(residual_df$mean_residual,   na.rm = TRUE)))
sink()

# --- Plots ------------------------------------------------------------------
log_info("Generating plots")

# Helper: single-construct scatter plot
make_scatter_plot <- function(df, construct, color_var = NULL) {
  label    <- CONSTRUCT_LABELS[[construct]]
  uema_col <- paste0("uema_", construct)
  ema_col  <- paste0("ema_",  construct)
  plot_df  <- df[, c(uema_col, ema_col, if (!is.null(color_var)) color_var)]
  plot_df  <- plot_df[complete.cases(plot_df), ]
  ct       <- cor.test(plot_df[[uema_col]], plot_df[[ema_col]], method = "pearson")

  aes_base <- if (is.null(color_var)) {
    ggplot2::aes_string(x = uema_col, y = ema_col)
  } else {
    ggplot2::aes_string(x = uema_col, y = ema_col, color = color_var)
  }

  ggplot2::ggplot(plot_df, aes_base) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth(method = "lm", se = FALSE) +
    ggplot2::labs(
      title = paste0(label, " (r=", round(ct$estimate, 2), ")"),
      x     = "\u03BCEMA Variance",
      y     = "EMA Variance"
    ) +
    ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "none")
}

# uEMA variance histograms
uema_hist_df <- uema_wide_df %>%
  tidyr::pivot_longer(-Participant_ID,
                      names_to  = "variable",
                      values_to = "value")

uema_var_hist <- ggplot2::ggplot(uema_hist_df,
                                  ggplot2::aes(x = value)) +
  ggplot2::geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  ggplot2::facet_wrap(~ variable, scales = "free", ncol = 4) +
  ggplot2::theme_minimal() +
  ggplot2::xlim(0, 4) +
  ggplot2::labs(title = "uEMA construct variances",
                x = "Variance", y = "Count")
save_plot(uema_var_hist, "uema_variance_hist.png", plots_dir,
          width = 12, height = 8)

# EMA variance histograms
ema_hist_df <- ema_3p_wide_df %>%
  tidyr::pivot_longer(-Participant_ID,
                      names_to  = "variable",
                      values_to = "value")

ema_var_hist <- ggplot2::ggplot(ema_hist_df,
                                 ggplot2::aes(x = value)) +
  ggplot2::geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  ggplot2::facet_wrap(~ variable, scales = "free", ncol = 4) +
  ggplot2::theme_minimal() +
  ggplot2::xlim(0, 4) +
  ggplot2::labs(title = "EMA construct variances (3-point)",
                x = "Variance", y = "Count")
save_plot(ema_var_hist, "ema_variance_hist.png", plots_dir,
          width = 12, height = 8)

# 3×4 scatter grid (all participants, no color)
scatter_plots <- lapply(CONSTRUCTS,
                        function(c) make_scatter_plot(combined_df1, c))
scatter_grid <- cowplot::plot_grid(plotlist = scatter_plots,
                                   ncol = 4, nrow = 3)
save_plot(scatter_grid, "construct_scatter_grid.png", plots_dir,
          width = 16, height = 12)

# 3×4 scatter grid colored by participant status
scatter_status_plots <- lapply(CONSTRUCTS,
                                function(c) make_scatter_plot(
                                  combined_df1, c, color_var = "Participant.Status"))
scatter_status_grid <- cowplot::plot_grid(plotlist = scatter_status_plots,
                                           ncol = 4, nrow = 3)
save_plot(scatter_status_grid, "construct_scatter_status_grid.png", plots_dir,
          width = 16, height = 12)

# Pairwise correlation heatmap (uEMA cols × EMA cols)
corr_matrix  <- cor(combined_df[, -1], use = "complete.obs", method = "pearson")
melted_corr  <- reshape2::melt(corr_matrix)
corr_heatmap <- ggplot2::ggplot(melted_corr,
                                 ggplot2::aes(x = Var1, y = Var2, fill = value)) +
  ggplot2::geom_tile() +
  ggplot2::scale_fill_gradient2(
    low = "blue", high = "red", midpoint = 0,
    limit = c(-1, 1), name = "Pearson\nCorrelation"
  ) +
  ggplot2::theme_bw() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45,
                                                      vjust = 1, hjust = 1)) +
  ggplot2::coord_fixed() +
  ggplot2::labs(x = "", y = "") +
  ggplot2::geom_text(ggplot2::aes(label = round(value, 2)), size = 2)
save_plot(corr_heatmap, "correlation_heatmap.png", plots_dir,
          width = 12, height = 10)

# Residual heatmap (participant × construct)
melted_resid <- reshape2::melt(
  residual_df[, c("Participant_ID", paste0("residual_", CONSTRUCTS))],
  id.vars = "Participant_ID"
)
melted_resid$Participant_ID <- as.numeric(
  factor(melted_resid$Participant_ID))

resid_heatmap <- ggplot2::ggplot(
  melted_resid,
  ggplot2::aes(x = variable, y = Participant_ID, fill = value)
) +
  ggplot2::geom_tile() +
  ggplot2::scale_fill_gradient2(
    low = "blue", mid = "white", high = "red", midpoint = 0) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    axis.text.x  = ggplot2::element_text(angle = 45, hjust = 1),
    axis.title.x = ggplot2::element_blank(),
    axis.title.y = ggplot2::element_blank()
  ) +
  ggplot2::labs(title = "Residuals by participant and construct",
                fill  = "Residual")
save_plot(resid_heatmap, "residual_heatmap.png", plots_dir,
          width = 10, height = 14)

# Mean residual histogram
mean_resid_hist <- ggplot2::ggplot(
  residual_df, ggplot2::aes(x = mean_residual)
) +
  ggplot2::geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  ggplot2::geom_vline(xintercept = 0, color = "red", linetype = "dashed") +
  ggplot2::theme_minimal() +
  ggplot2::labs(title = "Mean residuals across all constructs",
                x = "Mean Residual", y = "Count")
save_plot(mean_resid_hist, "mean_residual_hist.png", plots_dir,
          width = 8, height = 5)

log_info("Script 05 complete. Outputs in {opt$output_dir}")
