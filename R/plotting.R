# =============================================================================
# R/plotting.R
# Purpose: Shared plotting utilities for the uEMA vs EMA longitudinal analysis.
#
# All functions here were deduplicated from notebooks that each contained
# near-identical or identical copies:
#   - day_trends_plotting.Rmd        (plot_seasonality_ema/uema, plot_num_part_days)
#   - tochi_uema_ema_compliance.Rmd  (plot_seasonality_ema/uema, plot_num_part_days)
#   - exploration_and_data_cleaning.Rmd (plot_data_loss_sources_watch/phone)
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(ggplot2, reshape2, ggpubr, logger)


#' Save a ggplot to a PNG file.
#' @param plot ggplot object
#' @param filename Filename only (no path)
#' @param output_dir Directory to save into
#' @param width Width in inches
#' @param height Height in inches
save_plot <- function(plot, filename, output_dir, width = 10, height = 6) {
  path <- file.path(output_dir, filename)
  ggsave(path, plot = plot, device = "png",
         width = width, height = height, units = "in",
         dpi = 300, limitsize = FALSE)
  log_info("Saved plot: {path}")
}


#' Plot compliance and completion rates over study days (GAM smoothed).
#'
#' Replaces plot_seasonality_ema() and plot_seasonality_uema(), which were
#' near-identical copies in day_trends_plotting.Rmd and
#' tochi_uema_ema_compliance.Rmd. Unified by parameterising max_days.
#'
#' @param df data.frame with day_num (or equivalent), compliance_rate,
#'   completion_rate columns
#' @param day_col Name of the day-number column in df
#' @param status_type Character label used as plot title
#' @param max_days Maximum x-axis limit (260 for uEMA, 100 for EMA)
#' @return ggplot object
plot_seasonality <- function(df, day_col = "day_num",
                             status_type = "All", max_days = 260) {
  to_keep <- c(day_col, "compliance_rate", "completion_rate")
  df      <- df[, to_keep]
  names(df)[1] <- "day_num"
  df_long <- reshape2::melt(df, id.var = "day_num")

  ggplot(data = df_long, aes(x = day_num, y = value, color = variable)) +
    theme_bw() +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.5)) +
    scale_x_continuous(limits = c(0, max_days),
                       breaks = seq(0, max_days, by = max_days / 2)) +
    geom_smooth(method = "gam", formula = y ~ s(x)) +
    labs(x = "Days in study", y = "Rate", color = "Rate type") +
    scale_color_manual(
      labels = c("Compliance rate", "Completion rate"),
      values = c("red", "blue")
    ) +
    theme(
      axis.title      = element_text(size = 15),
      axis.text.x     = element_text(size = 15, colour = "black"),
      axis.text.y     = element_text(size = 15, colour = "black"),
      title           = element_text(size = 15),
      axis.title.x    = element_blank(),
      legend.text     = element_text(size = 15),
      legend.position = c(0.25, 0.15)
    ) +
    ggtitle(status_type) +
    guides(colour = guide_legend(nrow = 2))
}


#' Plot number of participants still in study by day number.
#'
#' Replaces plot_num_part_days(), which appeared as near-identical copies in
#' day_trends_plotting.Rmd and tochi_uema_ema_compliance.Rmd.
#'
#' @param df data.frame with participant_ID and a day-number column
#' @param day_col Name of the day-number column
#' @param type "uema" or "ema" — controls axis limits and x-axis label
#' @param smooth Logical; TRUE uses geom_smooth(gam), FALSE uses geom_line
#' @return ggplot object
plot_num_participants_by_day <- function(df, day_col = "day_num",
                                         type = "uema", smooth = FALSE) {
  max_limit <- if (type == "uema") 260 else 100
  day_label <- if (type == "uema") "\u03BCEMA days" else "EMA days"
  split_val <- max_limit / 2

  df <- df[, c("participant_ID", day_col)]
  names(df)[2] <- "day_num"
  agg_df <- aggregate(df$day_num, by = list(df$day_num), FUN = length)
  names(agg_df) <- c("Days", "Num_Ps")
  agg_df$Days <- as.numeric(agg_df$Days)

  p <- ggplot(data = agg_df, aes(x = Days, y = Num_Ps)) +
    theme_bw() +
    scale_y_continuous(limits = c(0, 150), breaks = seq(0, 150, by = 50)) +
    scale_x_continuous(limits = c(0, max_limit),
                       breaks = seq(0, max_limit, by = split_val)) +
    labs(x = day_label, y = "No. participants") +
    theme(
      axis.title  = element_text(size = 15),
      axis.text.x = element_text(size = 15, colour = "black"),
      axis.text.y = element_text(size = 15, colour = "black"),
      title       = element_text(size = 15)
    )

  if (smooth) {
    p <- p + geom_smooth(method = "gam", formula = y ~ s(x), color = "black")
  } else {
    p <- p + geom_line(linewidth = 1)
  }
  p
}


#' Plot data loss sources (device off + Do Not Disturb) over study days.
#'
#' Consolidates plot_data_loss_sources_watch() and
#' plot_data_loss_sources_phone() from exploration_and_data_cleaning.Rmd,
#' which differed only in the column names and device label.
#'
#' @param df data.frame with participant_ID, a day column, and the two loss
#'   metric columns
#' @param day_col Name of the day-number column
#' @param off_col Column name for device-off minutes
#' @param dnd_col Column name for Do Not Disturb minutes
#' @param device_label "Watch" or "Phone" — used in legend and title
#' @param max_days X-axis maximum (260 for uEMA, 106 for EMA)
#' @return ggplot object
plot_data_loss_sources <- function(df, day_col, off_col, dnd_col,
                                   device_label = "Watch", max_days = 260) {
  split_val <- max_days / 2
  df        <- df[, c(day_col, off_col, dnd_col)]
  names(df)[1] <- "day_num"
  df_long      <- reshape2::melt(df, id.var = "day_num")
  df_long$value <- as.numeric(df_long$value)

  ggplot(data = df_long, aes(x = day_num, y = value, color = variable)) +
    theme_bw() +
    scale_y_continuous(limits = c(0, 1500),
                       breaks = seq(0, 1500, by = 300)) +
    scale_x_continuous(limits = c(0, max_days),
                       breaks = seq(0, max_days, by = split_val)) +
    stat_summary(fun = mean, geom = "line",
                 aes(ymax = after_stat(y), ymin = after_stat(y)),
                 linewidth = 1) +
    labs(x = "Days in study", y = "Minutes per day",
         color = paste(device_label, "is")) +
    scale_color_manual(labels = c("off", "in DnD"),
                       values = c("red", "blue")) +
    theme(
      axis.title      = element_text(size = 15),
      axis.text.x     = element_text(size = 15, colour = "black"),
      axis.text.y     = element_text(size = 15, colour = "black"),
      title           = element_text(size = 15),
      axis.title.x    = element_blank(),
      legend.text     = element_text(size = 15),
      legend.position = c(0.25, 0.85)
    ) +
    ggtitle(paste(device_label, "data loss sources")) +
    guides(colour = guide_legend(nrow = 1))
}


#' Violin plot of daily response rates (compliance/completion) by method,
#' faceted by participant status.
#' @param df Long-format data.frame with columns: METHOD, STATUS, variable, value
#' @return ggplot object
plot_rate_violin <- function(df) {
  ggplot(df, aes(x = variable, y = value, fill = METHOD)) +
    geom_violin() +
    facet_wrap(~STATUS) +
    scale_fill_manual("Method", values = c("coral", "cadetblue3")) +
    theme_bw() +
    xlab("") + ylab("Daily response rate") +
    theme(
      text            = element_text(size = 15),
      axis.text.x     = element_text(size = 10),
      title           = element_text(size = 15),
      legend.position = "top"
    ) +
    stat_summary(
      fun.data = mean_sdl, fun.args = list(mult = 1),
      geom = "pointrange", color = "black",
      shape = 18, size = 0.75,
      position = position_dodge(width = 0.9)
    )
}
