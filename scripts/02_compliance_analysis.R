#!/usr/bin/env Rscript
# =============================================================================
# scripts/02_compliance_analysis.R
# Purpose: Run GLMM compliance and completion models comparing uEMA (TIME-mode)
#          vs EMA (BURST-mode) response rates by participant status. Produces
#          participant-level aggregate stats, rate distribution plots, and an
#          anonymised shareable dataset.
#
# Usage:
#   Rscript scripts/02_compliance_analysis.R \
#     --time_df    <output_01>/time_df_clean.csv \
#     --burst_df   <output_01>/burst_df_clean.csv \
#     --output_dir <path/to/output/> \
#     [--demo_file <path/to/demo_data_v1.csv>]
#
# Inputs:
#   time_df_clean.csv  — cleaned uEMA day-level data (from script 01)
#   burst_df_clean.csv — cleaned EMA day-level data (from script 01)
#   demo_data_v1.csv   — optional demographics (age, sex) for covariate models
#
# Outputs:
#   <output_dir>/descriptive_summary.txt       — psych::describeBy by status
#   <output_dir>/compliance_summary.txt        — GLMM compliance model results
#   <output_dir>/completion_summary.txt        — GLMM completion model results
#   <output_dir>/compliance_covariate_summary.txt  — with Age + Sex (if demo)
#   <output_dir>/completion_covariate_summary.txt  — with Age + Sex (if demo)
#   <output_dir>/participant_level_uema.csv    — participant-level uEMA rates
#   <output_dir>/participant_level_ema.csv     — participant-level EMA rates
#   <output_dir>/shareable_time_burst_df.csv   — anonymised day-level dataset
#   <output_dir>/plots/rate_distribution_by_status.png
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(optparse, dplyr, plyr, reshape2, ggplot2, psych, lme4,
               ggpubr, logger)

source("R/utils.R")
source("R/plotting.R")

# --- CLI arguments -----------------------------------------------------------
opt_list <- list(
  make_option("--time_df",
              type = "character", help = "Path to time_df_clean.csv"),
  make_option("--burst_df",
              type = "character", help = "Path to burst_df_clean.csv"),
  make_option("--output_dir",
              type = "character", help = "Directory for output files"),
  make_option("--demo_file",
              type = "character", default = NULL,
              help = "Optional: path to demographic data CSV")
)
opt <- parse_args(OptionParser(option_list = opt_list))

if (any(sapply(opt[c("time_df", "burst_df", "output_dir")], is.null))) {
  stop("--time_df, --burst_df, and --output_dir are required.")
}

dir.create(opt$output_dir, recursive = TRUE, showWarnings = FALSE)
plots_dir <- file.path(opt$output_dir, "plots")
dir.create(plots_dir, showWarnings = FALSE, recursive = TRUE)
log_threshold(INFO)

# --- Load cleaned data -------------------------------------------------------
log_info("Loading cleaned data")
time_df  <- read.csv(opt$time_df,  stringsAsFactors = FALSE)
burst_df <- read.csv(opt$burst_df, stringsAsFactors = FALSE)

# --- Participant-level aggregation ------------------------------------------
log_info("Aggregating to participant level")

time_keep <- c("participant_ID", "uema_completed_num", "uema_prompted_num",
               "uema_expected_num", "uema_validation_perc")
burst_keep <- c("participant_ID", "burst_ema_completed_num",
                "burst_ema_original_prompted_num", "burst_ema_expected_num")

for (col in time_keep[-1])  time_df[[col]]  <- as.numeric(time_df[[col]])
for (col in burst_keep[-1]) burst_df[[col]] <- as.numeric(burst_df[[col]])

time_pid_df  <- aggregate_time_df(time_df[, time_keep])
burst_pid_df <- aggregate_burst_df(burst_df[, burst_keep])

# Add participant status to participant-level frames
status_cols  <- unique(time_df[, c("participant_ID", "participant_status")])
time_pid_df  <- merge(time_pid_df,  status_cols, by = "participant_ID", all.x = TRUE)
burst_pid_df <- merge(burst_pid_df, status_cols, by = "participant_ID", all.x = TRUE)

write.csv(time_pid_df,  file.path(opt$output_dir, "participant_level_uema.csv"),
          row.names = FALSE)
write.csv(burst_pid_df, file.path(opt$output_dir, "participant_level_ema.csv"),
          row.names = FALSE)

# --- Descriptive summaries --------------------------------------------------
log_info("Writing descriptive summaries")
sink(file.path(opt$output_dir, "descriptive_summary.txt"))
cat("=== uEMA participant-level rates by status ===\n")
print(describeBy(time_pid_df$uema_completion_rate,
                 group = time_pid_df$participant_status, mat = TRUE, digits = 4))
print(describeBy(time_pid_df$uema_compliance_rate,
                 group = time_pid_df$participant_status, mat = TRUE, digits = 4))
cat("\n=== EMA participant-level rates by status ===\n")
print(describeBy(burst_pid_df$burst_completion_rate,
                 group = burst_pid_df$participant_status, mat = TRUE, digits = 4))
print(describeBy(burst_pid_df$burst_compliance_rate,
                 group = burst_pid_df$participant_status, mat = TRUE, digits = 4))
cat("\n=== uEMA validation percentage by status ===\n")
print(describeBy(time_df$uema_validation_perc,
                 group = time_df$participant_status, mat = TRUE, digits = 4))
cat(sprintf("\nuEMA validation overall:\n  Mean: %.4f\n  SD:   %.4f\n",
            mean(time_df$uema_validation_perc, na.rm = TRUE),
            sd(time_df$uema_validation_perc,   na.rm = TRUE)))
sink()

# --- Build combined day-level frame for GLMM --------------------------------
log_info("Building combined day-level frame for GLMM models")

time_df$date_stamp  <- as.POSIXct(time_df$date,  format = "%Y-%m-%d")
burst_df$date_stamp <- as.POSIXct(burst_df$date, format = "%Y-%m-%d")

burst_sub <- burst_df[, c("participant_ID", "date", "study_mode", "date_stamp",
                           "uema_completed_num", "uema_prompted_num",
                           "burst_ema_completed_num", "burst_ema_original_prompted_num",
                           "burst_ema_expected_num", "participant_status")]
time_sub  <- time_df[,  c("participant_ID", "date", "study_mode", "date_stamp",
                           "uema_completed_num", "uema_prompted_num",
                           "burst_ema_completed_num", "burst_ema_original_prompted_num",
                           "uema_expected_num", "participant_status")]

names(burst_sub)[9] <- "expected_num"
names(time_sub)[9]  <- "expected_num"

clean_df <- rbind(burst_sub, time_sub)
clean_df <- dplyr::arrange(clean_df, participant_ID, date_stamp)

count_cols <- c("uema_completed_num", "uema_prompted_num",
                "burst_ema_completed_num", "burst_ema_original_prompted_num",
                "expected_num")
clean_df[count_cols] <- lapply(clean_df[count_cols], as.numeric)
clean_df[is.na(clean_df)] <- 0

clean_df$prompted  <- clean_df$uema_prompted_num +
  clean_df$burst_ema_original_prompted_num
clean_df$completed <- clean_df$uema_completed_num +
  clean_df$burst_ema_completed_num

names(clean_df) <- c("P_ID", "DATE", "TYPE", "DATE_STAMP",
                     "UEMA_COMPLETED", "UEMA_PROMPTED",
                     "EMA_COMPLETED",  "EMA_PROMPTED",
                     "TOTAL_EXPECTED", "STATUS",
                     "TOTAL_PROMPTED", "TOTAL_COMPLETED")

# Correct expected < prompted (i.e. expected was underestimated)
for (i in seq_len(nrow(clean_df))) {
  if (clean_df$TOTAL_EXPECTED[i] < clean_df$TOTAL_PROMPTED[i]) {
    clean_df$TOTAL_EXPECTED[i] <- clean_df$TOTAL_PROMPTED[i]
  }
}
clean_df$EXPD_MISSED <- clean_df$TOTAL_EXPECTED - clean_df$TOTAL_COMPLETED
clean_df$PMPD_MISSED <- clean_df$TOTAL_PROMPTED - clean_df$TOTAL_COMPLETED
clean_df$TYPE_NUM    <- ifelse(clean_df$TYPE == "TIME", 1L, 0L)
clean_df <- subset(clean_df, clean_df$STATUS != 0)

# --- GLMM helpers -----------------------------------------------------------
run_glmm <- function(df, outcome, status_type = NULL) {
  sub_df <- if (!is.null(status_type)) subset(df, df$STATUS == status_type) else df
  missed <- if (outcome == "compliance") "EXPD_MISSED" else "PMPD_MISSED"
  formula_str <- sprintf("cbind(TOTAL_COMPLETED, %s) ~ TYPE_NUM + (1 | P_ID)", missed)
  tryCatch(
    glmer(as.formula(formula_str), family = "binomial", data = sub_df),
    error = function(e) {
      log_warn("GLMM failed ({outcome}/{status_type}): {e$message}")
      NULL
    }
  )
}

print_glmm <- function(mod) {
  if (is.null(mod)) { cat("Model failed to converge.\n"); return(invisible(NULL)) }
  print(summary(mod))
  se  <- sqrt(diag(vcov(mod)))
  tab <- cbind(Est = fixef(mod),
               LL  = fixef(mod) - 1.96 * se,
               UL  = fixef(mod) + 1.96 * se)
  cat("\nOdds Ratios (95% CI):\n")
  print(exp(tab))
}

run_glmm_full <- function(df, outcome) {
  missed <- if (outcome == "compliance") "EXPD_MISSED" else "PMPD_MISSED"
  formula_str <- sprintf(
    "cbind(TOTAL_COMPLETED, %s) ~ TYPE_NUM + TYPE_NUM*STATUS + (1 | P_ID)", missed)
  tryCatch(
    glmer(as.formula(formula_str), family = "binomial", data = df,
          control = glmerControl(optimizer = "Nelder_Mead")),
    error = function(e) {
      log_warn("Full GLMM failed ({outcome}): {e$message}")
      NULL
    }
  )
}

statuses <- c("Completed", "Withdrew", "Unenrolled")

# --- Compliance models -------------------------------------------------------
log_info("Running compliance GLMM models")
sink(file.path(opt$output_dir, "compliance_summary.txt"))
cat("=== GLMM Compliance Models: uEMA vs EMA (TYPE_NUM: 1=TIME, 0=BURST) ===\n\n")
for (s in statuses) {
  cat(sprintf("--- Status: %s ---\n", s))
  print_glmm(run_glmm(clean_df, "compliance", s))
  cat("\n")
}
cat("--- Full interaction model (TYPE_NUM * STATUS, all participants) ---\n")
print_glmm(run_glmm_full(clean_df, "compliance"))
sink()

# --- Completion models -------------------------------------------------------
log_info("Running completion GLMM models")
sink(file.path(opt$output_dir, "completion_summary.txt"))
cat("=== GLMM Completion Models: uEMA vs EMA (TYPE_NUM: 1=TIME, 0=BURST) ===\n\n")
for (s in statuses) {
  cat(sprintf("--- Status: %s ---\n", s))
  print_glmm(run_glmm(clean_df, "completion", s))
  cat("\n")
}
cat("--- Full interaction model (TYPE_NUM * STATUS, all participants) ---\n")
print_glmm(run_glmm_full(clean_df, "completion"))
sink()

# --- Overall aggregate rates (aggregate-level compliance/completion) ---------
sink(file.path(opt$output_dir, "aggregate_rates.txt"))
cat("=== Aggregate compliance and completion rates by EMA type ===\n\n")
for (ema_type in c("BURST", "TIME")) {
  sub <- clean_df[clean_df$TYPE == ema_type, ]
  label <- if (ema_type == "BURST") "EMA" else "uEMA"
  cat(sprintf("--- %s (%s) ---\n", label, ema_type))
  cat(sprintf("  Overall compliance:  %.4f\n",
              sum(sub$TOTAL_COMPLETED) / sum(sub$TOTAL_EXPECTED)))
  cat(sprintf("  Overall completion:  %.4f\n",
              sum(sub$TOTAL_COMPLETED) / sum(sub$TOTAL_PROMPTED)))
  for (s in statuses) {
    ss <- sub[sub$STATUS == s, ]
    cat(sprintf("  [%s] compliance: %.4f | completion: %.4f\n", s,
                sum(ss$TOTAL_COMPLETED) / sum(ss$TOTAL_EXPECTED),
                sum(ss$TOTAL_COMPLETED) / sum(ss$TOTAL_PROMPTED)))
  }
  cat("\n")
}
sink()

# --- Demographic covariate models (optional) --------------------------------
if (!is.null(opt$demo_file)) {
  log_info("Loading demographic data for covariate models")
  demo_df <- read.csv(opt$demo_file, stringsAsFactors = FALSE)
  demo_df <- demo_df[, c("visualizerid", "age_years_a5db34", "sexatbirth_eedb91")]
  colnames(demo_df) <- c("P_ID", "Age", "Sex")
  demo_df$P_ID <- paste0(demo_df$P_ID, "@timestudy_com")
  demo_df <- subset(demo_df, demo_df$P_ID %in% unique(clean_df$P_ID))
  demo_merged <- merge(clean_df, demo_df, by = "P_ID")

  run_demo_model <- function(outcome, outfile) {
    missed <- if (outcome == "compliance") "EXPD_MISSED" else "PMPD_MISSED"
    formula_str <- sprintf(
      "cbind(TOTAL_COMPLETED, %s) ~ TYPE_NUM + TYPE_NUM*STATUS + Age + Sex + (1|P_ID)",
      missed)
    sink(file.path(opt$output_dir, outfile))
    cat(sprintf("=== GLMM %s with Age + Sex covariates ===\n",
                tools::toTitleCase(outcome)))
    mod <- tryCatch(
      glmer(as.formula(formula_str), family = "binomial", data = demo_merged,
            control = glmerControl(optimizer = "Nelder_Mead")),
      error = function(e) { cat(sprintf("Model failed: %s\n", e$message)); NULL }
    )
    print_glmm(mod)
    sink()
  }
  run_demo_model("compliance", "compliance_covariate_summary.txt")
  run_demo_model("completion", "completion_covariate_summary.txt")
}

# --- Rate distribution violin plot ------------------------------------------
log_info("Generating rate distribution violin plot")
clean_df$COMPLETION <- clean_df$TOTAL_COMPLETED / clean_df$TOTAL_PROMPTED
clean_df$COMPLIANCE <- clean_df$TOTAL_COMPLETED / clean_df$TOTAL_EXPECTED

plot_df <- clean_df[, c("TYPE", "STATUS", "COMPLIANCE", "COMPLETION")]
plot_df_long <- reshape2::melt(plot_df, id.vars = c("TYPE", "STATUS"))
plot_df_long <- subset(plot_df_long, plot_df_long$STATUS != "0")
plot_df_long$METHOD <- ifelse(
  plot_df_long$TYPE == "BURST", "EMA",
  gsub(" ", "", paste("\U00B5", "EMA"))
)
violin_plot <- plot_rate_violin(plot_df_long)
save_plot(violin_plot, "rate_distribution_by_status.png", plots_dir,
          width = 12, height = 6)

# --- Anonymised shareable dataset -------------------------------------------
log_info("Writing anonymised shareable dataset")
share_cols <- c("participant_ID", "date", "study_mode",
                "uema_compliance_rate", "uema_completion_rate",
                "burst_ema_compliance_rate", "burst_ema_completion_rate",
                "participant_status")
time_share  <- time_df[,  intersect(share_cols, names(time_df))]
burst_share <- burst_df[, intersect(share_cols, names(burst_df))]
share_df <- dplyr::arrange(rbind(time_share, burst_share),
                           participant_ID, date)
share_df <- anonymise_participant_ids(share_df)
write.csv(share_df,
          file.path(opt$output_dir, "shareable_time_burst_df.csv"),
          row.names = FALSE)

log_info("Script 02 complete. Outputs in {opt$output_dir}")
