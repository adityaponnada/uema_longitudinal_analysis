#!/usr/bin/env Rscript
# =============================================================================
# scripts/04_burden_analysis.R
# Purpose: Load and score perceived burden and engagement surveys (6-month and
#          12-month exit), compute subscale scores, run statistical comparisons
#          (paired t-test, two-way ANOVA, Cohen's D), and produce violin plots
#          and interaction plots.
#
# Source notebooks:
#   - perceived_burden_parsing.Rmd
#   - tochi_perceived_burden.Rmd
#
# Usage:
#   Rscript scripts/04_burden_analysis.R \
#     --burden_file <path/to/perceived_burden.csv> \
#     --output_dir  <path/to/output/>
#
# Inputs:
#   perceived_burden.csv — wide-format survey data with 6m and 12m columns
#
# Outputs:
#   <output_dir>/burden_descriptives.txt        — psych::describe summaries
#   <output_dir>/burden_statistics.txt          — t-tests, ANOVA, Cohen's D
#   <output_dir>/plots/burden_12m_violin.png    — violin: 12m completed only
#   <output_dir>/plots/burden_6m_by_status.png  — violin: 6m by status
#   <output_dir>/plots/burden_6m_interaction.png — interaction plot
#   <output_dir>/plots/burden_change.png        — change 12m − 6m boxplot
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(optparse, dplyr, reshape2, ggplot2, psych, lsr, car, logger)

source("R/utils.R")
source("R/plotting.R")

# --- CLI arguments -----------------------------------------------------------
opt_list <- list(
  make_option("--burden_file",
              type = "character", help = "Path to perceived_burden.csv"),
  make_option("--output_dir",
              type = "character", help = "Directory for outputs")
)
opt <- parse_args(OptionParser(option_list = opt_list))

if (any(sapply(opt[c("burden_file", "output_dir")], is.null))) {
  stop("--burden_file and --output_dir are required.")
}

dir.create(opt$output_dir, recursive = TRUE, showWarnings = FALSE)
plots_dir <- file.path(opt$output_dir, "plots")
dir.create(plots_dir, showWarnings = FALSE, recursive = TRUE)
log_threshold(INFO)

# --- Load burden data --------------------------------------------------------
log_info("Loading burden data from {opt$burden_file}")
burden_data <- read.csv(opt$burden_file, sep = ",", header = TRUE,
                        stringsAsFactors = FALSE)

# Column index ranges (matched to the perceived_burden.csv column layout)
common_cols    <- 1:3
phone_6m_cols  <- c(4:20, 23, 24)
watch_6m_cols  <- c(28:44, 47, 48)
phone_12m_cols <- c(53:69, 72, 73)
watch_12m_cols <- c(83:99, 102, 103)

# --- ID and status frame ----------------------------------------------------
id_df <- burden_data[, common_cols]
colnames(id_df) <- c("index", "participant_ID", "participant_status_code")
id_df$status_type[id_df$participant_status_code == 3] <- "Withdrew"
id_df$status_type[id_df$participant_status_code == 4] <- "Unenrolled"
id_df$status_type[id_df$participant_status_code == 5] <- "Completed"

# --- Build 6m and 12m data frames -------------------------------------------
# Sum phone and watch burden columns (19 items each)
compute_total_burden <- function(df) {
  df$phone_total_burden <- rowSums(df[, 1:19], na.rm = TRUE)
  df$watch_total_burden <- rowSums(df[, 20:38], na.rm = TRUE)
  df
}

burden_6m_df  <- compute_total_burden(burden_data[, c(phone_6m_cols, watch_6m_cols)])
burden_12m_df <- compute_total_burden(burden_data[, c(phone_12m_cols, watch_12m_cols)])

burden_6m_df  <- cbind(id_df, burden_6m_df)
burden_12m_df <- cbind(id_df, burden_12m_df)

# Keep only rows where both total burden columns are non-NA
burden_6m_no_na  <- burden_6m_df[
  !is.na(burden_6m_df$phone_total_burden) &
    !is.na(burden_6m_df$watch_total_burden), ]
burden_12m_no_na <- burden_12m_df[
  !is.na(burden_12m_df$phone_total_burden) &
    !is.na(burden_12m_df$watch_total_burden), ]

# 12-month analysis: completed participants only
burden_12m_no_na <- subset(burden_12m_no_na,
                            burden_12m_no_na$status_type == "Completed")

log_info("6m respondents: {nrow(burden_6m_no_na)} | 12m (completed): {nrow(burden_12m_no_na)}")

# --- Descriptive statistics --------------------------------------------------
log_info("Writing burden descriptives")
sink(file.path(opt$output_dir, "burden_descriptives.txt"))

cat("=== Perceived Burden Descriptives: 6-month survey ===\n")
cat("Phone (EMA):\n");  print(describe(burden_6m_no_na$phone_total_burden))
cat("Watch (uEMA):\n"); print(describe(burden_6m_no_na$watch_total_burden))
cat("\n=== By participant status (6-month) ===\n")
cat("Phone:\n")
print(describeBy(burden_6m_no_na$phone_total_burden,
                 burden_6m_no_na$status_type))
cat("Watch:\n")
print(describeBy(burden_6m_no_na$watch_total_burden,
                 burden_6m_no_na$status_type))
cat("\n=== Perceived Burden Descriptives: 12-month survey (completed only) ===\n")
cat("Phone:\n");  print(describe(burden_12m_no_na$phone_total_burden))
cat("Watch:\n");  print(describe(burden_12m_no_na$watch_total_burden))
cat("\nPhone summary:\n"); print(summary(burden_12m_no_na$phone_total_burden))
cat("Watch summary:\n");  print(summary(burden_12m_no_na$watch_total_burden))
sink()

# --- Statistical tests -------------------------------------------------------
log_info("Running statistical tests")

# Long-format frames needed for several tests
long_12m <- reshape2::melt(burden_12m_no_na,
                           id.vars = "participant_ID",
                           measure.vars = c("phone_total_burden",
                                            "watch_total_burden"))
long_6m  <- reshape2::melt(burden_6m_no_na,
                           id.vars = c("participant_ID", "status_type"),
                           measure.vars = c("phone_total_burden",
                                            "watch_total_burden"))

sink(file.path(opt$output_dir, "burden_statistics.txt"))

cat("=== Paired t-test: phone vs watch burden (12-month, completed) ===\n")
print(t.test(burden_12m_no_na$phone_total_burden,
             burden_12m_no_na$watch_total_burden,
             paired = TRUE, alternative = "two.sided"))

cat("\n=== Cohen's D (12-month) ===\n")
cat(sprintf("Cohen's D: %.4f\n", cohensD(value ~ variable, data = long_12m)))

cat("\n=== Two-way ANOVA: burden ~ method * status (6-month) ===\n")
res.aov2 <- aov(value ~ variable + status_type + variable:status_type,
                data = long_6m)
print(car::Anova(res.aov2, type = "III"))
cat("\nEta-squared effect sizes:\n")
print(etaSquared(res.aov2))

cat("\n=== Tukey HSD: method (phone vs watch) ===\n")
print(TukeyHSD(res.aov2, conf.level = 0.95, which = "variable"))
cat("\n=== Tukey HSD: participant status ===\n")
print(TukeyHSD(res.aov2, conf.level = 0.95, which = "status_type"))

cat("\n=== Burden change: 12m minus 6m (matched participants) ===\n")
b12 <- burden_12m_no_na[, c("participant_ID", "phone_total_burden",
                              "watch_total_burden")]
b6  <- burden_6m_no_na[,  c("participant_ID", "phone_total_burden",
                              "watch_total_burden")]
names(b12) <- c("participant_ID", "phone_12m", "watch_12m")
names(b6)  <- c("participant_ID", "phone_6m",  "watch_6m")
diff_df <- merge(b12, b6, by = "participant_ID")
diff_df$phone_diff <- diff_df$phone_12m - diff_df$phone_6m
diff_df$watch_diff <- diff_df$watch_12m - diff_df$watch_6m
print(t.test(diff_df$phone_diff, diff_df$watch_diff,
             paired = TRUE, alternative = "two.sided"))
sink()

# --- Plots -------------------------------------------------------------------
log_info("Generating burden plots")

mu_label <- gsub(" ", "", paste("\U00B5", "EMA"))

# 12-month violin (completed participants)
long_12m$METHOD <- ifelse(long_12m$variable == "phone_total_burden",
                           "EMA", mu_label)
burden_12m_plot <- ggplot(long_12m,
                           aes(x = METHOD, y = value, fill = METHOD)) +
  geom_violin() +
  scale_fill_manual("Method", values = c("coral", "cadetblue3")) +
  theme_bw() +
  ggtitle("Perceived burden at 12 months (completed participants)") +
  xlab("") + ylab("Perceived burden") + ylim(19, 95) +
  theme(text = element_text(size = 15),
        axis.text.x = element_text(size = 15),
        legend.position = "none") +
  stat_summary(fun.data = mean_sdl, fun.args = list(mult = 1),
               geom = "pointrange", color = "black",
               shape = 18, size = 0.75,
               position = position_dodge(width = 0.9))
save_plot(burden_12m_plot, "burden_12m_violin.png", plots_dir,
          width = 6, height = 6)

# 6-month violin faceted by status
long_6m$METHOD <- ifelse(long_6m$variable == "phone_total_burden",
                          "EMA", mu_label)
burden_6m_plot <- ggplot(long_6m,
                          aes(x = status_type, y = value, fill = METHOD)) +
  geom_violin() +
  scale_fill_manual("Method", values = c("coral", "cadetblue3")) +
  theme_bw() +
  xlab("") + ylab("Perceived burden at 6 months") + ylim(19, 95) +
  theme(text = element_text(size = 15),
        axis.text.x = element_text(size = 15),
        legend.position = "top") +
  stat_summary(fun.data = mean_sdl, fun.args = list(mult = 1),
               geom = "pointrange", color = "black",
               shape = 18, size = 0.75,
               position = position_dodge(width = 0.9))
save_plot(burden_6m_plot, "burden_6m_by_status.png", plots_dir,
          width = 10, height = 6)

# Interaction plot: mean burden by status × method
df_means <- long_6m %>%
  dplyr::group_by(status_type, variable) %>%
  dplyr::summarise(Burden = mean(value), .groups = "drop") %>%
  dplyr::mutate(Method = ifelse(variable == "phone_total_burden",
                                "EMA", mu_label))
interaction_plot <- ggplot(df_means,
                            aes(x = status_type, y = Burden,
                                color = Method, group = Method)) +
  geom_line() + geom_point() +
  theme_bw() + xlab("") + ylab("Mean perceived burden at 6 months") +
  ylim(19, 95) +
  theme(text = element_text(size = 15),
        axis.text.x = element_text(size = 15),
        legend.position = "top")
save_plot(interaction_plot, "burden_6m_interaction.png", plots_dir,
          width = 8, height = 6)

# Burden change boxplot (12m − 6m)
diff_long <- reshape2::melt(
  diff_df[, c("participant_ID", "phone_diff", "watch_diff")],
  id.vars = "participant_ID")
burden_change_plot <- ggplot(diff_long, aes(x = variable, y = value)) +
  geom_boxplot() + theme_bw() +
  labs(x = "", y = "Change in perceived burden (12m \u2212 6m)") +
  scale_x_discrete(labels = c("EMA", mu_label))
save_plot(burden_change_plot, "burden_change.png", plots_dir,
          width = 6, height = 6)

log_info("Script 04 complete. Outputs in {opt$output_dir}")
