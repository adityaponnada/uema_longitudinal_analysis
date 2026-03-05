# uEMA Longitudinal Analysis

Longitudinal comparison of **micro-EMA (uEMA)** delivered via smartwatch and
**EMA** delivered via smartphone over a 12-month study. The pipeline covers
data cleaning, compliance modelling, seasonality trends, perceived burden, and
construct-level correlation between the two modalities.

Converted from exploratory R Markdown notebooks in `uema_ema_comparison/` into
a reproducible, CLI-driven pipeline.

---

## Project structure

```
uema_longitudinal_analysis/
├── main.R                         # Orchestrates all 5 stages end-to-end
├── scripts/
│   ├── 01_load_and_clean.R        # Load raw data, filter, clean, export CSVs
│   ├── 02_compliance_analysis.R   # GLMM compliance/completion models
│   ├── 03_day_trends_plots.R      # Seasonality and participant-count plots
│   ├── 04_burden_analysis.R       # Perceived burden t-tests, ANOVA, plots
│   └── 05_uema_ema_correlation.R  # Pearson correlation on construct variances
├── R/
│   ├── utils.R                    # Shared data-loading and cleaning functions
│   └── plotting.R                 # Shared ggplot2 plotting functions
├── requirements.txt               # CRAN package list
├── .gitignore
└── README.md
```

---

## Prerequisites

R ≥ 4.2 is recommended. Install all dependencies in one step:

```r
# Option A — requiRements package
install.packages("requiRements")
requiRements::install("./requirements.txt")

# Option B — pacman (already used by every script)
install.packages("pacman")
pacman::p_load(optparse, dplyr, plyr, reshape2, ggplot2, ggpubr, psych,
               lme4, lsr, car, readr, purrr, tidyr, ggrepel, cowplot,
               GGally, logger)
```

---

## Input files

| File | Description |
|------|-------------|
| `daily_report.csv` | Combined daily report for all participants |
| `participant_status_tracking_v2.csv` | Participant metadata, watch assignment dates, and status |
| `missing_data_notes.csv` | Technical exclusion windows |
| `perceived_burden.csv` | Wide-format 6-month and 12-month burden survey data |
| `EMA_data.csv` | Response-level EMA data (5-point Likert scales) |
| `uema_dir/` | Folder of `watch_promptresponse_*@timestudy_com.csv` files |
| `demo_data_v1.csv` | *(optional)* Demographics (age, sex) for covariate models |

---

## Running the full pipeline

```bash
Rscript main.R \
  --daily_report       data/daily_report.csv \
  --participant_status data/participant_status_tracking_v2.csv \
  --missing_notes      data/missing_data_notes.csv \
  --burden_file        data/perceived_burden.csv \
  --ema_file           data/EMA_data.csv \
  --uema_dir           data/uema_responses/ \
  --output_dir         output/ \
  --min_months         6 \
  --demo_file          data/demo_data_v1.csv   # optional
```

Skip individual stages with `--skip` (comma-separated):

```bash
Rscript main.R ... --skip "03,04"
```

---

## Running individual scripts

All scripts are fully standalone and can be run without `main.R`.

### 01 — Load and clean

```bash
Rscript scripts/01_load_and_clean.R \
  --daily_report       data/daily_report.csv \
  --participant_status data/participant_status_tracking_v2.csv \
  --missing_notes      data/missing_data_notes.csv \
  --output_dir         output/01_clean/ \
  --min_months         6
```

**Outputs:** `time_df_clean.csv`, `burst_df_clean.csv`, `participant_status.csv`,
`watch_users.csv`, `cleaning_summary.txt`

---

### 02 — Compliance analysis

```bash
Rscript scripts/02_compliance_analysis.R \
  --time_df    output/01_clean/time_df_clean.csv \
  --burst_df   output/01_clean/burst_df_clean.csv \
  --output_dir output/02_compliance/ \
  --demo_file  data/demo_data_v1.csv   # optional
```

**Outputs:** `descriptive_summary.txt`, `compliance_summary.txt`,
`completion_summary.txt`, `aggregate_rates.txt`,
`participant_level_uema.csv`, `participant_level_ema.csv`,
`shareable_time_burst_df.csv`, `plots/rate_distribution_by_status.png`

Optional (if `--demo_file` supplied): `compliance_covariate_summary.txt`,
`completion_covariate_summary.txt`

---

### 03 — Day-level trends and seasonality

```bash
Rscript scripts/03_day_trends_plots.R \
  --time_df            output/01_clean/time_df_clean.csv \
  --burst_df           output/01_clean/burst_df_clean.csv \
  --participant_status output/01_clean/participant_status.csv \
  --output_dir         output/03_day_trends/
```

**Outputs:** `day_trends_summary.txt`, `plots/uema_seasonality_grid.png`,
`plots/ema_seasonality_grid.png`, `plots/uema_data_loss.png`,
`plots/ema_data_loss.png`

---

### 04 — Perceived burden

```bash
Rscript scripts/04_burden_analysis.R \
  --burden_file data/perceived_burden.csv \
  --output_dir  output/04_burden/
```

**Outputs:** `burden_descriptives.txt`, `burden_statistics.txt`,
`plots/burden_12m_violin.png`, `plots/burden_6m_by_status.png`,
`plots/burden_6m_interaction.png`, `plots/burden_change.png`

---

### 05 — uEMA–EMA construct correlation

```bash
Rscript scripts/05_uema_ema_correlation.R \
  --ema_file          data/EMA_data.csv \
  --uema_dir          data/uema_responses/ \
  --participant_list  output/01_clean/time_df_clean.csv \
  --participant_status data/participant_status_tracking_v2.csv \
  --output_dir        output/05_correlation/
```

**Outputs:** `correlation_results.txt`, `correlation_by_status.txt`,
`variance_summary.txt`, `residual_summary.txt`,
`plots/uema_variance_hist.png`, `plots/ema_variance_hist.png`,
`plots/construct_scatter_grid.png`, `plots/construct_scatter_status_grid.png`,
`plots/correlation_heatmap.png`, `plots/residual_heatmap.png`,
`plots/mean_residual_hist.png`

---

## What was refactored

| Original location | Refactored to |
|---|---|
| `fix_participant_ids()` — copy in 3 notebooks | `R/utils.R` |
| `keep_n_months_completed()` — copy in 3 notebooks | `R/utils.R` |
| `filter_exclusion_dates()` — copy in 3 notebooks | `R/utils.R` |
| `plot_seasonality_ema/uema()` — near-identical in 2 notebooks | `R/plotting.R::plot_seasonality()` (parameterised `max_days`) |
| `plot_num_part_days()` — copy in 2 notebooks | `R/plotting.R::plot_num_participants_by_day()` |
| `plot_data_loss_sources_watch/phone()` — near-identical in 1 notebook | `R/plotting.R::plot_data_loss_sources()` (parameterised columns) |
| Hardcoded file paths throughout | `optparse` CLI arguments in every script |
| `cat()` / `print()` for status messages | `logger::log_info()` throughout |
| Interactive Rmd chunk display for plots | `ggsave()` via `R/plotting.R::save_plot()` |
| `perceived_burden_parsing.Rmd` (older CSV format) | Superseded by `tochi_perceived_burden.Rmd` logic in script 04 |
| `copilot_demo.Rmd` | Excluded (not part of analysis pipeline) |
