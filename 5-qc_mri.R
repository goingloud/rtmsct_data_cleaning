# 5-mriqc_qc_decisions.R
# ------------------------------------------------------------------------------
# Purpose
#   Use a set of MRIQC metrics (NO classifier) to flag run-level and subject-level
#   QC outcomes, then export:
#
#   output_tables/OUTPUT_5-mriqc_qc_decisions.xlsx  (4 sheets; human-readable)
#   intermediary_data/ARTIFACT_5-mriqc_qc_decisions.rds (tables for downstream)
#
# Sheets (XLSX)
#   1) subject_overview : one row per subject (dashboard + run1/run2 n_bad + issues)
#   2) run_metrics      : one row per run (ID + run + decision + metric value/z pairs)
#   3) flagged_runs     : run-level queue ONLY (FAIL/REVIEW runs only; minimal columns)
#   4) qc_summary       : three Excel tables on one sheet (config / bad rates / direction)
#
# Decision rules (explicit + deterministic)
#   - z_worse is oriented so that higher = worse for every metric (flip "lower=worse")
#   - "Bad metric" means z_worse >= Z_CUT
#   - Run decision:
#       REVIEW if insufficient metrics (n_metrics < MIN_METRICS)
#       FAIL   if any_extreme OR n_bad >= N_BAD_FAIL
#       REVIEW if not FAIL and (n_bad >= N_BAD_REVIEW)
#       PASS   otherwise
#   - Subject decision (2-run logic):
#       FAIL   if both FAIL
#       SINGLE if one FAIL and the other PASS
#       PASS   if both PASS
#       REVIEW otherwise (any REVIEW involvement, missingness, etc.)
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(openxlsx)
})

# ----------------------------
# Paths
# ----------------------------
INPUT_DIR <- "input_data"
INTER_DIR <- "intermediary_data"
TAB_DIR   <- "output_tables"

dir.create(INTER_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TAB_DIR,   showWarnings = FALSE, recursive = TRUE)

IN_TSV   <- file.path(INPUT_DIR, "group_T1w_with_clf.tsv")  # ok if name includes clf; we ignore it
OUT_XLSX <- file.path(TAB_DIR,   "OUTPUT_5-mriqc_qc_decisions.xlsx")
OUT_RDS  <- file.path(INTER_DIR, "ARTIFACT_5-mriqc_qc_decisions.rds")

# ----------------------------
# Config
# ----------------------------
Z_CUT     <- 1.96
Z_EXTREME <- 3.29

N_BAD_FAIL   <- 5L
N_BAD_REVIEW <- 1L

# guardrail: prevent "all-missing metrics => PASS"
# default: require >= 80% of metrics present
# (change to a fixed number if you prefer, e.g. MIN_METRICS <- 10L)
qc_metrics <- c(
  "cjv", "efc", "fwhm_avg",
  "tpm_overlap_gm", "tpm_overlap_wm", "inu_range", "tpm_overlap_csf",
  "snrd_total", "cnr", "snr_total", "fber", "qi_1", "qi_2"
)
MIN_METRICS <- ceiling(0.80 * length(qc_metrics))

# ----------------------------
# Metric direction (flip so worse => higher z)
# ----------------------------
metric_meta <- tribble(
  ~metric,           ~direction,         ~meaning,
  "cjv",             "higher = worse",    "Coefficient of Joint Variation of GM/WM; higher often reflects bias field + noise and poorer tissue separability.",
  "efc",             "higher = worse",    "Entropy Focus Criterion; higher suggests more artifacts / less sharpness.",
  "fwhm_avg",        "higher = worse",    "Estimated spatial smoothness/blurring; higher = blurrier.",
  "tpm_overlap_gm",  "lower = worse",     "Overlap between estimated GM map and template GM probability; lower = worse.",
  "tpm_overlap_wm",  "lower = worse",     "Overlap between estimated WM map and template WM probability; lower = worse.",
  "inu_range",       "higher = worse",    "Range of intensity non-uniformity; higher = stronger bias field / shading.",
  "tpm_overlap_csf", "lower = worse",     "Overlap between estimated CSF map and template CSF probability; lower = worse.",
  "snrd_total",      "lower = worse",     "Spatial SNRd; higher usually better (very high/low can reflect pipeline/scaling differences).",
  "cnr",             "lower = worse",     "Contrast-to-noise ratio; higher = better tissue contrast.",
  "snr_total",       "lower = worse",     "Overall SNR; higher usually better.",
  "fber",            "lower = worse",     "Foreground–Background Energy Ratio; higher usually better.",
  "qi_1",            "higher = worse",    "Quality Index 1; structured artifacts in background; higher = worse.",
  "qi_2",            "higher = worse",    "Quality Index 2; artifact index; higher = worse."
) %>%
  mutate(flip = direction == "lower = worse")

stopifnot(all(qc_metrics %in% metric_meta$metric))
stopifnot(!any(duplicated(metric_meta$metric)))

# ----------------------------
# Load
# ----------------------------
raw <- readr::read_tsv(IN_TSV, show_col_types = FALSE, progress = FALSE)

required_cols <- c("bids_name", qc_metrics)
missing_cols  <- setdiff(required_cols, names(raw))
if (length(missing_cols)) stop("Missing required column(s): ", paste(missing_cols, collapse = ", "))

# ----------------------------
# ID helpers (canonical: rtmsct_###)
# ----------------------------
extract_subject_id <- function(bids_name) {
  x <- as.character(bids_name)
  
  # vectorized match: returns a matrix with one row per element of x
  m <- stringr::str_match(x, "(?i)(rtmsct)_?([0-9]+)")
  digits <- suppressWarnings(as.integer(m[, 3]))
  
  # if we found an rtmsct id, standardize to rtmsct_### (zero-padded)
  out <- dplyr::if_else(
    !is.na(digits),
    sprintf("rtmsct_%03d", digits),
    dplyr::case_when(
      stringr::str_detect(x, "sub-") ~ stringr::str_replace(
        stringr::str_extract(x, "sub-[A-Za-z0-9_]+"),
        "^sub-",
        ""
      ),
      TRUE ~ stringr::str_replace(x, "_.*$", "")
    )
  )
  
  out
}

extract_run_label <- function(bids_name) {
  str_extract(as.character(bids_name), "run-[0-9]+")
}

run_label_to_num <- function(run_label) {
  readr::parse_integer(str_extract(run_label, "[0-9]+"))
}

# ----------------------------
# Runs table
# ----------------------------
runs <- raw %>%
  transmute(
    bids_name   = as.character(bids_name),
    subject_id  = extract_subject_id(bids_name),
    run_label_0 = extract_run_label(bids_name),
    across(all_of(qc_metrics), as.numeric)
  ) %>%
  arrange(subject_id, bids_name) %>%
  group_by(subject_id) %>%
  mutate(
    run_i     = row_number(),
    run_label = if_else(!is.na(run_label_0), run_label_0, sprintf("run-%02d", run_i)),
    run_num   = if_else(!is.na(run_label_to_num(run_label)), run_label_to_num(run_label), run_i)
  ) %>%
  ungroup() %>%
  select(-run_label_0)

# ----------------------------
# Long metrics + oriented z (higher = worse)
# ----------------------------
qc_long <- runs %>%
  select(subject_id, bids_name, run_label, run_num, all_of(qc_metrics)) %>%
  pivot_longer(cols = all_of(qc_metrics), names_to = "metric", values_to = "value") %>%
  left_join(metric_meta %>% select(metric, flip), by = "metric") %>%
  mutate(value_oriented = if_else(flip, -value, value)) %>%
  group_by(metric) %>%
  mutate(
    mu = mean(value_oriented, na.rm = TRUE),
    sd = sd(value_oriented, na.rm = TRUE),
    z_worse = case_when(
      is.na(value_oriented) ~ NA_real_,
      is.na(sd) | sd == 0   ~ NA_real_,
      TRUE                  ~ (value_oriented - mu) / sd
    )
  ) %>%
  ungroup() %>%
  select(subject_id, bids_name, run_label, run_num, metric, value, z_worse)

# ----------------------------
# Top issues per run (human scan)
# ----------------------------
top_issues <- qc_long %>%
  filter(!is.na(z_worse)) %>%
  group_by(subject_id, bids_name, run_label, run_num) %>%
  slice_max(order_by = z_worse, n = 3, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(issue = paste0(metric, "(", round(z_worse, 2), ")")) %>%
  group_by(subject_id, bids_name, run_label, run_num) %>%
  summarise(top_issues = paste(issue, collapse = "; "), .groups = "drop")

# ----------------------------
# Run-level scoring + decision
# ----------------------------
run_scores <- qc_long %>%
  group_by(subject_id, bids_name, run_label, run_num) %>%
  summarise(
    n_metrics   = sum(!is.na(z_worse)),
    n_bad       = sum(z_worse >= Z_CUT,     na.rm = TRUE),
    any_extreme = any(z_worse >= Z_EXTREME, na.rm = TRUE),
    worst_z     = suppressWarnings(max(z_worse, na.rm = TRUE)),
    .groups     = "drop"
  ) %>%
  mutate(
    worst_z = if_else(is.infinite(worst_z), NA_real_, worst_z),
    
    insufficient = n_metrics < MIN_METRICS,
    
    fail_extreme = any_extreme,
    fail_zcount  = n_bad >= N_BAD_FAIL,
    
    run_fail   = !insufficient & (fail_extreme | fail_zcount),
    run_review = insufficient | (!run_fail & (n_bad >= N_BAD_REVIEW)),
    
    run_decision = case_when(
      run_fail   ~ "FAIL",
      run_review ~ "REVIEW",
      TRUE       ~ "PASS"
    ),
    
    run_reason = case_when(
      insufficient ~ "INSUFFICIENT_METRICS",
      run_decision == "PASS" ~ "OK",
      run_fail   & fail_extreme ~ "EXTREME_Z",
      run_fail   & fail_zcount  ~ paste0("Z_COUNT>=", N_BAD_FAIL),
      run_review                ~ paste0("Z_COUNT>=", N_BAD_REVIEW),
      TRUE                      ~ "CHECK"
    )
  ) %>%
  left_join(top_issues, by = c("subject_id", "bids_name", "run_label", "run_num")) %>%
  arrange(subject_id, run_num)

# ----------------------------
# Subject-level decisions
# ----------------------------
subject_overview <- run_scores %>%
  group_by(subject_id) %>%
  summarise(
    n_runs       = n(),
    n_run_pass   = sum(run_decision == "PASS"),
    n_run_review = sum(run_decision == "REVIEW"),
    n_run_fail   = sum(run_decision == "FAIL"),
    any_extreme  = any(any_extreme, na.rm = TRUE),
    n_bad_max    = suppressWarnings(max(n_bad, na.rm = TRUE)),
    .groups      = "drop"
  ) %>%
  mutate(
    n_bad_max = if_else(is.infinite(n_bad_max), NA_integer_, as.integer(n_bad_max)),
    
    subject_decision = case_when(
      n_runs == 2L & n_run_fail == 2L                         ~ "FAIL",
      n_runs == 2L & n_run_fail == 1L & n_run_pass == 1L      ~ "SINGLE",
      n_runs == 2L & n_run_pass == 2L                         ~ "PASS",
      TRUE                                                    ~ "REVIEW"
    ),
    
    subject_hold_review = subject_decision == "REVIEW",
    subject_ready       = subject_decision %in% c("PASS", "SINGLE")
  ) %>%
  arrange(desc(subject_decision != "PASS"), desc(subject_hold_review), subject_id)

# ----------------------------
# Tab 1: subject_overview + run1/run2 summary
# ----------------------------
tab1_runs_compact <- run_scores %>%
  group_by(subject_id) %>%
  arrange(run_num, .by_group = TRUE) %>%
  mutate(run_slot = paste0("run", row_number())) %>%
  ungroup() %>%
  select(subject_id, run_slot, run_decision, n_bad, top_issues) %>%
  pivot_wider(
    names_from  = run_slot,
    values_from = c(run_decision, n_bad, top_issues),
    names_glue  = "{run_slot}_{.value}"
  )

tab1_subject_overview <- subject_overview %>%
  left_join(tab1_runs_compact, by = "subject_id") %>%
  select(
    subject_id,
    n_runs,
    subject_decision,
    subject_hold_review,
    subject_ready,
    n_run_pass,
    n_run_review,
    n_run_fail,
    n_bad_max,
    any_extreme,
    run1_run_decision, run1_n_bad, run1_top_issues,
    run2_run_decision, run2_n_bad, run2_top_issues
  )

# ----------------------------
# Run metrics wide (single reshape: value + z) + interleaved ordering
# ----------------------------
run_metrics_wide <- qc_long %>%
  mutate(
    value  = signif(value, 4),
    z_worse = round(z_worse, 2)
  ) %>%
  pivot_longer(c(value, z_worse), names_to = "stat", values_to = "val") %>%
  mutate(col = if_else(stat == "z_worse", paste0(metric, "_z"), metric)) %>%
  select(subject_id, bids_name, run_label, run_num, col, val) %>%
  pivot_wider(names_from = col, values_from = val)

metric_pair_cols <- unlist(lapply(qc_metrics, \(m) c(m, paste0(m, "_z"))), use.names = FALSE)

# ----------------------------
# Master run table (one join point) -> Tab 2 / Tab 3
# ----------------------------
run_master <- run_scores %>%
  left_join(
    subject_overview %>% select(subject_id, subject_decision, subject_hold_review, subject_ready),
    by = "subject_id"
  ) %>%
  left_join(
    run_metrics_wide,
    by = c("subject_id", "bids_name", "run_label", "run_num")
  ) %>%
  mutate(worst_z = round(worst_z, 2)) %>%
  arrange(desc(run_decision != "PASS"), subject_id, run_num)

# ----------------------------
# Tab 2: run_metrics (one row per run; value + z adjacent)
# ----------------------------
tab2_run_metrics <- run_master %>%
  select(
    subject_id,
    subject_decision, subject_hold_review, subject_ready,
    run_label,
    run_decision, run_reason,
    n_bad, any_extreme, worst_z,
    all_of(metric_pair_cols),
    bids_name
  )

# ----------------------------
# Tab 3: flagged_runs (ONLY FAIL/REVIEW runs; minimal columns)
# ----------------------------
tab3_flagged_runs <- run_master %>%
  filter(run_decision != "PASS") %>%
  arrange(desc(run_decision == "FAIL"), subject_id, run_num) %>%  # <-- run_num exists here
  select(
    subject_id,
    subject_decision,
    subject_hold_review,
    subject_ready,
    run_label,
    run_decision,
    run_reason,
    n_bad,
    any_extreme,
    worst_z,
    top_issues
  )

# ----------------------------
# Tab 4: qc_summary
# ----------------------------
n_runs     <- nrow(run_scores)
n_subjects <- n_distinct(run_scores$subject_id)

n_run_pass   <- sum(run_scores$run_decision == "PASS")
n_run_review <- sum(run_scores$run_decision == "REVIEW")
n_run_fail   <- sum(run_scores$run_decision == "FAIL")

n_subject_pass   <- sum(subject_overview$subject_decision == "PASS")
n_subject_single <- sum(subject_overview$subject_decision == "SINGLE")
n_subject_fail   <- sum(subject_overview$subject_decision == "FAIL")
n_subject_review <- sum(subject_overview$subject_decision == "REVIEW")

pct_subject_ready <- if (n_subjects == 0) NA_real_ else 100 * mean(subject_overview$subject_ready)

qc_info <- tibble(
  item = c(
    "group_file",
    "n_runs",
    "n_subjects",
    "Z_CUT",
    "Z_EXTREME",
    "N_BAD_FAIL",
    "N_BAD_REVIEW",
    "MIN_METRICS",
    "n_run_pass",
    "n_run_review",
    "n_run_fail",
    "n_subject_pass",
    "n_subject_single",
    "n_subject_fail",
    "n_subject_review",
    "pct_subject_ready"
  ),
  value = c(
    IN_TSV,
    n_runs,
    n_subjects,
    Z_CUT,
    Z_EXTREME,
    N_BAD_FAIL,
    N_BAD_REVIEW,
    MIN_METRICS,
    n_run_pass,
    n_run_review,
    n_run_fail,
    n_subject_pass,
    n_subject_single,
    n_subject_fail,
    n_subject_review,
    round(pct_subject_ready, 2)
  ) %>% as.character()
)

metric_bad_counts <- qc_long %>%
  mutate(is_bad = z_worse >= Z_CUT) %>%
  group_by(metric) %>%
  summarise(
    n       = sum(!is.na(z_worse)),
    n_bad   = sum(is_bad, na.rm = TRUE),
    pct_bad = if_else(n == 0, NA_real_, n_bad / n),
    .groups = "drop"
  ) %>%
  mutate(pct_bad = round(100 * pct_bad, 2)) %>%
  arrange(desc(n_bad), metric)

metric_direction <- metric_meta %>%
  select(metric, direction, meaning) %>%
  arrange(match(metric, qc_metrics))

# ----------------------------
# metric distribution plots (ORIGINAL raw values only)
#   - Histogram + Boxplot (vertical, with jitter) + Normal Q-Q per metric (3 panels)
#   - Boxplot outliers are labeled as: 001-2 for rtmsct_001 run 2
#   - Uses qc_long$value (unflipped)
#   - Adds direction + meaning from metric_meta to each plot
#   - Outliers match the plotted boxplot whiskers (explicit range=1.5)
#   - Displays in RStudio Plots pane (no files saved)
# ----------------------------

metric_values_long <- qc_long %>%
  select(subject_id, run_label, metric, value) %>%   # <- value is ORIGINAL
  filter(metric %in% qc_metrics) %>%
  filter(!is.na(value)) %>%
  mutate(
    metric = factor(metric, levels = qc_metrics),
    subj3  = stringr::str_extract(subject_id, "[0-9]{3}$"),
    run_n  = readr::parse_integer(stringr::str_extract(run_label, "[0-9]+")),
    id_run = paste0(subj3, "-", run_n)
  )

metric_info <- metric_meta %>%
  select(metric, direction, meaning) %>%
  distinct()

PAUSE_BETWEEN_METRICS <- FALSE

old_par <- par(no.readonly = TRUE)
on.exit(par(old_par), add = TRUE)

for (m in qc_metrics) {
  
  df_m <- metric_values_long %>% filter(metric == m)
  x    <- df_m$value
  
  if (length(x) < 5) {
    message("Skipping ", m, ": <5 non-missing values")
    next
  }
  
  info <- metric_info %>% filter(metric == m)
  dir_line  <- if (nrow(info) == 1) info$direction[[1]] else ""
  mean_line <- if (nrow(info) == 1) info$meaning[[1]] else ""
  
  sub_line <- paste0("[", dir_line, "] ", mean_line)
  sub_line <- paste(strwrap(sub_line, width = 110), collapse = "\n")
  
  par(mfrow = c(1, 3), oma = c(0, 0, 3, 0))
  
  # 1) Histogram
  hist(
    x,
    breaks = "FD",
    main   = paste0("Histogram (raw): ", m),
    xlab   = m
  )
  
  # 2) Boxplot (VERTICAL) + jitter points + label outliers (prettier)
  bp <- boxplot(x, plot = FALSE, range = 1.5)
  lo <- bp$stats[1]
  hi <- bp$stats[5]
  out_idx <- which(x < lo | x > hi)
  
  # Ensure full data range visible (otherwise outline=FALSE clips outliers)
  yr  <- range(x, na.rm = TRUE)
  pad <- 0.05 * diff(yr)
  if (!is.finite(pad) || pad == 0) pad <- 0
  
  # Better-looking base-R boxplot
  boxplot(
    x,
    outline = FALSE,
    range   = 1.5,
    ylim    = c(yr[1] - pad, yr[2] + pad),
    main    = paste0("Boxplot (raw): ", m),
    ylab    = m,
    xaxt    = "n",                # hide the meaningless x axis
    boxwex  = 0.35,               # slimmer box
    staplewex = 0.7,              # whisker cap width
    whisklty  = 1,
    whisklwd  = 1.2,
    staplelwd = 1.2,
    medlwd    = 2,
    col     = "grey92",           # box fill
    border  = "grey35",           # box outline
    frame.plot = FALSE
  )
  axis(2, col = "grey50", col.axis = "grey25", tck = -0.02)
  
  # Jitter: higher + nicer spread; add transparency for dense clouds
  # (Use rgb() to get alpha in base R)
  x_jit <- jitter(rep(1, length(x)), amount = 0.28)  # <- increased jitter
  
  pt_col <- rgb(0, 0, 0, alpha = 0.35)               # semi-transparent black
  points(x_jit, x, pch = 16, cex = 0.55, col = pt_col)
  
  # Optionally emphasize outliers with a different marker on top
  if (length(out_idx) > 0) {
    points(x_jit[out_idx], x[out_idx], pch = 16, cex = 0.7, col = rgb(0, 0, 0, 0.75))
    text(
      x      = x_jit[out_idx],
      y      = x[out_idx],
      labels = df_m$id_run[out_idx],
      pos    = 4,
      cex    = 0.65,
      offset = 0.25
    )
  }
  
  # 3) Normal Q-Q
  qqnorm(
    x,
    main = paste0("Normal Q-Q (raw): ", m),
    xlab = "Theoretical quantiles",
    ylab = "Sample quantiles"
  )
  qqline(x)
  
  mtext(sub_line, side = 3, outer = TRUE, line = 0, cex = 0.80)
  
  invisible(dev.flush())
  
  if (PAUSE_BETWEEN_METRICS) {
    readline(prompt = paste0("Showing ", m, ". Press <Enter> for next metric..."))
  }
}

par(old_par)

# ----------------------------
# Write XLSX
# ----------------------------
wb <- createWorkbook()

addWorksheet(wb, "subject_overview")
writeDataTable(wb, "subject_overview", tab1_subject_overview, tableStyle = "TableStyleLight9")

addWorksheet(wb, "run_metrics")
writeDataTable(wb, "run_metrics", tab2_run_metrics, tableStyle = "TableStyleLight9")

addWorksheet(wb, "flagged_runs")
writeDataTable(wb, "flagged_runs", tab3_flagged_runs, tableStyle = "TableStyleLight9")

addWorksheet(wb, "qc_summary")

r1 <- 1
writeDataTable(
  wb, "qc_summary", qc_info,
  startRow = r1, startCol = 1,
  tableStyle = "TableStyleLight9",
  tableName = "tbl_config"
)

r2 <- r1 + nrow(qc_info) + 3
writeDataTable(
  wb, "qc_summary", metric_bad_counts,
  startRow = r2, startCol = 1,
  tableStyle = "TableStyleLight9",
  tableName = "tbl_metric_bad_rates"
)

r3 <- r2 + nrow(metric_bad_counts) + 3
writeDataTable(
  wb, "qc_summary", metric_direction,
  startRow = r3, startCol = 1,
  tableStyle = "TableStyleLight9",
  tableName = "tbl_metric_direction"
)

saveWorkbook(wb, OUT_XLSX, overwrite = TRUE)
message("Wrote: ", OUT_XLSX)

# ----------------------------
# Save ARTIFACT
# ----------------------------
saveRDS(
  list(
    runs                  = runs,
    qc_long               = qc_long,
    top_issues            = top_issues,
    run_scores            = run_scores,
    subject_overview      = subject_overview,
    run_master            = run_master,
    tab1_subject_overview = tab1_subject_overview,
    tab2_run_metrics      = tab2_run_metrics,
    tab3_flagged_runs     = tab3_flagged_runs,
    qc_info               = qc_info,
    metric_bad_counts     = metric_bad_counts,
    metric_direction      = metric_direction,
    inputs = list(
      in_tsv = IN_TSV,
      qc_metrics = qc_metrics
    ),
    config = list(
      Z_CUT = Z_CUT,
      Z_EXTREME = Z_EXTREME,
      N_BAD_FAIL = N_BAD_FAIL,
      N_BAD_REVIEW = N_BAD_REVIEW,
      MIN_METRICS = MIN_METRICS
    )
  ),
  OUT_RDS
)
message("Wrote: ", OUT_RDS)


# ----------------------------
# Heatmap of z_worse per run (QC fingerprint)
#   Rows: runs (subject_id + run_label), ordered by severity
#   Cols: metrics (qc_metrics order)
#   Cell: z_worse (higher = worse)
#   Left annotation: run_decision + n_bad + worst_z
# ----------------------------

# ----------------------------
# QC fingerprint heatmap (composite) — consistent diverging scales everywhere
#   - left strip: run_decision
#   - middle strip: n_bad (0..1 sequential) + worst_z (diverging like z_worse)
#   - main: z_worse heatmap (diverging)
#   - default: only FAIL/REVIEW runs (set ONLY_FLAGGED <- FALSE for all runs)
# ----------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(stringr)
})

ONLY_FLAGGED <- FALSE
Z_CLIP <- 6

# compact label "001-2" for rtmsct_001 run-02
make_id_run <- function(subject_id, run_label) {
  subj3 <- str_extract(subject_id, "[0-9]{3}$")
  run_n <- readr::parse_integer(str_extract(run_label, "[0-9]+"))
  paste0(subj3, "-", run_n)
}

# simple rescale to 0..1 without extra packages (for n_bad only)
rescale01 <- function(x) {
  if (all(is.na(x))) return(x)
  rng <- range(x, na.rm = TRUE)
  if (!is.finite(rng[1]) || !is.finite(rng[2]) || rng[1] == rng[2]) return(rep(0.5, length(x)))
  (x - rng[1]) / (rng[2] - rng[1])
}

# 1) Authoritative run-level table (includes id_run)
run_df <- run_scores %>%
  mutate(
    run_id = paste0(subject_id, " ", run_label),
    id_run = make_id_run(subject_id, run_label)
  ) %>%
  select(run_id, id_run, run_decision, n_bad, worst_z)

# 2) Heatmap long table (z_worse per run × metric) + join run_df
hm_long <- qc_long %>%
  filter(metric %in% qc_metrics) %>%
  mutate(
    run_id = paste0(subject_id, " ", run_label),
    metric = factor(metric, levels = qc_metrics),
    z_plot = pmax(pmin(z_worse, Z_CLIP), -Z_CLIP)
  ) %>%
  left_join(run_df, by = "run_id")

# Optional: only flagged runs
if (ONLY_FLAGGED) {
  keep <- run_df %>% filter(run_decision != "PASS") %>% pull(run_id)
  hm_long <- hm_long %>% filter(run_id %in% keep)
}

# 3) Order runs by severity
run_order <- hm_long %>%
  distinct(run_id, run_decision, worst_z, n_bad) %>%
  mutate(
    decision_rank = case_when(
      run_decision == "FAIL"   ~ 1L,
      run_decision == "REVIEW" ~ 2L,
      TRUE                     ~ 3L
    )
  ) %>%
  arrange(decision_rank, desc(worst_z), desc(n_bad), run_id) %>%
  pull(run_id)

hm_long <- hm_long %>%
  mutate(run_id = factor(run_id, levels = rev(run_order)))  # worst at top

run_annot <- run_df %>%
  filter(run_id %in% run_order) %>%
  mutate(
    run_id = factor(run_id, levels = rev(run_order)),
    run_decision = factor(run_decision, levels = c("FAIL","REVIEW","PASS")),
    worst_z_plot  = pmax(pmin(worst_z, Z_CLIP), -Z_CLIP),  # diverging, same as z_worse
    n_bad01       = rescale01(as.numeric(n_bad))           # sequential 0..1
  )

# Use compact y labels when not too many rows
n_runs_plot <- nlevels(hm_long$run_id)
show_y_text <- n_runs_plot <= 90
y_lab_map <- run_annot %>% distinct(run_id, id_run)

# 4) Annotation strips
ann_dec <- run_annot %>%
  transmute(run_id, key = "decision", val = run_decision)

ann_nbad <- run_annot %>%
  transmute(run_id, key = "n_bad", val01 = n_bad01)

ann_worstz <- run_annot %>%
  transmute(run_id, key = "worst_z", valz = worst_z_plot)

base_theme <- theme_minimal(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank()
  )

# Left strip: decision
p_dec <- ggplot(ann_dec, aes(x = key, y = run_id, fill = val)) +
  geom_tile() +
  scale_fill_manual(values = c(FAIL = "#d73027", REVIEW = "#fc8d59", PASS = "#d9d9d9"), drop = FALSE) +
  base_theme +
  theme(
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    legend.position = "none",
    plot.margin = margin(5, 2, 5, 5)
  )

# Middle strip 1: n_bad (sequential, but mapped "worse" to red to match semantics)
p_nbad <- ggplot(ann_nbad, aes(x = key, y = run_id, fill = val01)) +
  geom_tile() +
  scale_fill_gradient(
    low = "white",
    high = "#d7191c",
    limits = c(0, 1),
    na.value = "grey90"
  ) +
  base_theme +
  theme(
    axis.text.x = element_text(size = 9),
    axis.text.y = element_blank(),
    legend.position = "none",
    plot.margin = margin(5, 2, 5, 2)
  )

# Middle strip 2: worst_z (diverging, SAME as main heatmap)
p_worstz <- ggplot(ann_worstz, aes(x = key, y = run_id, fill = valz)) +
  geom_tile() +
  scale_fill_gradient2(
    low = "#2c7bb6", mid = "white", high = "#d7191c",
    midpoint = 0,
    limits = c(-Z_CLIP, Z_CLIP),
    oob = scales::squish,
    na.value = "grey90"
  ) +
  base_theme +
  theme(
    axis.text.x = element_text(size = 9),
    axis.text.y = element_blank(),
    legend.position = "none",
    plot.margin = margin(5, 2, 5, 2)
  )

# Main heatmap: z_worse (diverging)
p_heat <- ggplot(hm_long, aes(x = metric, y = run_id, fill = z_plot)) +
  geom_tile() +
  scale_fill_gradient2(
    name = "z_worse",
    low = "#2c7bb6", mid = "white", high = "#d7191c",
    midpoint = 0,
    limits = c(-Z_CLIP, Z_CLIP),
    oob = scales::squish,
    na.value = "grey90"
  ) +
  labs(title = "QC fingerprint: z_worse per run") +
  base_theme +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    axis.text.y = if (show_y_text) element_text(size = 7) else element_blank(),
    plot.margin = margin(5, 5, 5, 2)
  )

if (show_y_text) {
  p_heat <- p_heat + scale_y_discrete(labels = setNames(as.character(y_lab_map$id_run),
                                                        as.character(y_lab_map$run_id)))
}

# Combine (aligned) if patchwork is installed; otherwise print separately
if (requireNamespace("patchwork", quietly = TRUE)) {
  library(patchwork)
  (p_dec | p_nbad | p_worstz | p_heat) + patchwork::plot_layout(widths = c(0.35, 0.45, 0.55, 5))
} else {
  message("Install patchwork for a single aligned composite: install.packages('patchwork')")
  print(p_dec); print(p_nbad); print(p_worstz); print(p_heat)
}