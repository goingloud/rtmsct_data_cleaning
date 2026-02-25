# 4-response_classification.R
# ------------------------------------------------------------------------------
#
# Core idea:
#   1) Build ONE HRSD classification table (resp_class; 1 row per id).
#   2) Build ONE canonical long dataset for all scales (scale_long; 1 row per id×scale×measure).
#   3) Compute metrics once on scale_long.
#   4) Produce ONE canonical summary table (summary_overall).
#   5) Produce ONE baseline summary table (summary_baseline).
#   6) Artifact = {resp_class, scale_long, summary_overall, summary_baseline}.
#   7) Excel = formatted views derived only from those objects.
#
# Inputs
#   intermediary_data/ARTIFACT_0-clean_tables.rds  (artifact0$tables$...)
#
# Outputs
#   output_tables/OUTPUT_4-response_classification.xlsx
#   intermediary_data/ARTIFACT_4-response_classification.rds
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(writexl)
})

# ----------------------------
# Paths
# ----------------------------
INTER_DIR <- "intermediary_data"
TAB_DIR   <- "output_tables"
dir.create(INTER_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TAB_DIR,   showWarnings = FALSE, recursive = TRUE)

IN_RDS_ART0 <- file.path(INTER_DIR, "ARTIFACT_0-clean_tables.rds")
OUT_XLSX    <- file.path(TAB_DIR,   "OUTPUT_4-response_classification.xlsx")
OUT_RDS     <- file.path(INTER_DIR, "ARTIFACT_4-response_classification.rds")

# ----------------------------
# Constants
# ----------------------------
REMISSION_CUTOFF <- 7
RESPONSE_PCT     <- 0.50

STATUS_REMISSION     <- "REMISSION"
STATUS_RESPONSE      <- "RESPONSE"
STATUS_NON_RESPONSE  <- "NON_RESPONSE"
STATUS_MISSING       <- "MISSING_OUTCOME"
STATUS_EARLY_REM_W6  <- "EARLY_REMISSION_W4"

TIMEPOINT_ORDER <- c("W4", "W6", "Final")
METRIC_ORDER    <- c("change", "pct_change", "log_change")

# ----------------------------
# Metric helpers
# ----------------------------
pct_reduction <- function(baseline, wk) (baseline - wk) / baseline

metric_change <- function(baseline, wk) wk - baseline

# Percent change undefined if baseline == 0 (or missing)
metric_pct_change <- function(baseline, wk) {
  ifelse(is.na(baseline) | baseline == 0 | is.na(wk), NA_real_, (wk - baseline) / baseline)
}

metric_log_change <- function(baseline, wk) log((wk + 0.01) / (baseline + 0.01))

# Summary for a numeric vector; drops NA + non-finite defensively
metric_summary_vec <- function(x) {
  x <- x[!is.na(x) & is.finite(x)]
  n <- length(x)
  if (n == 0) return(tibble(n = 0L, mean = NA_real_, sd = NA_real_, ci_low = NA_real_, ci_high = NA_real_))
  
  m <- mean(x)
  s <- if (n > 1) sd(x) else NA_real_
  se <- if (n > 1) s / sqrt(n) else NA_real_
  tcrit <- if (n > 1) qt(0.975, df = n - 1) else NA_real_
  
  tibble(
    n = n, mean = m, sd = s,
    ci_low  = if (n > 1) m - tcrit * se else NA_real_,
    ci_high = if (n > 1) m + tcrit * se else NA_real_
  )
}

# ----------------------------
# HRSD classification (special only for outcome logic)
# ----------------------------
classify_week <- function(baseline, wk) {
  if (is.na(wk)) return(STATUS_MISSING)
  if (wk <= REMISSION_CUTOFF) return(STATUS_REMISSION)
  if (pct_reduction(baseline, wk) >= RESPONSE_PCT) return(STATUS_RESPONSE)
  STATUS_NON_RESPONSE
}

classify_hrsd <- function(hrsd_df) {
  needed <- c("id", "hrsd17_baseline", "hrsd17_w4", "hrsd17_w6")
  stopifnot(all(needed %in% names(hrsd_df)))
  
  out <- hrsd_df %>%
    mutate(
      id = as.character(id),
      
      status_wk4_raw = map2_chr(hrsd17_baseline, hrsd17_w4, classify_week),
      status_wk6_raw = map2_chr(hrsd17_baseline, hrsd17_w6, classify_week),
      
      status_wk4 = status_wk4_raw,
      status_wk6 = case_when(
        status_wk4_raw == STATUS_REMISSION & is.na(hrsd17_w6) ~ STATUS_EARLY_REM_W6,
        TRUE ~ status_wk6_raw
      ),
      
      final_week = case_when(
        status_wk4_raw == STATUS_REMISSION ~ 4L,
        status_wk6_raw != STATUS_MISSING   ~ 6L,
        status_wk4_raw != STATUS_MISSING   ~ 4L,
        TRUE                               ~ NA_integer_
      ),
      final_status = case_when(
        status_wk4_raw == STATUS_REMISSION ~ STATUS_REMISSION,
        status_wk6_raw != STATUS_MISSING   ~ status_wk6_raw,
        status_wk4_raw != STATUS_MISSING   ~ status_wk4_raw,
        TRUE                               ~ STATUS_MISSING
      ),
      
      qc_w6_present_despite_w4_remission =
        (status_wk4_raw == STATUS_REMISSION) & !is.na(hrsd17_w6),
      
      qc_w6_missing_despite_not_w4_remission =
        (status_wk4_raw %in% c(STATUS_RESPONSE, STATUS_NON_RESPONSE)) & is.na(hrsd17_w6)
    ) %>%
    select(
      id,
      hrsd17_baseline, hrsd17_w4, hrsd17_w6,
      status_wk4, status_wk6,
      final_week, final_status,
      qc_w6_present_despite_w4_remission,
      qc_w6_missing_despite_not_w4_remission
    ) %>%
    arrange(id)
  
  stopifnot(!anyDuplicated(out$id))
  out
}

# ----------------------------
# scale_long extraction: one row per id×scale×measure with baseline/w4/w6
# ----------------------------
extract_scale_long <- function(df, scale_name) {
  stopifnot("id" %in% names(df))
  df <- df %>% mutate(id = as.character(id))
  
  baseline_cols <- setdiff(names(df)[grepl("_baseline$", names(df))], "id")
  if (length(baseline_cols) == 0) stop("No *_baseline columns found for scale: ", scale_name)
  
  specs <- tibble(
    baseline_col = baseline_cols,
    measure      = sub("_baseline$", "", baseline_cols),
    w4_col       = sub("_baseline$", "_w4", baseline_cols),
    w6_col       = sub("_baseline$", "_w6", baseline_cols)
  ) %>%
    mutate(
      has_w4 = w4_col %in% names(df),
      has_w6 = w6_col %in% names(df)
    ) %>%
    filter(has_w4 | has_w6)
  
  if (nrow(specs) == 0) stop("No matching *_w4/_w6 columns for scale: ", scale_name)
  
  purrr::pmap_dfr(
    specs,
    function(baseline_col, measure, w4_col, w6_col, has_w4, has_w6) {
      df %>%
        transmute(
          id,
          scale = scale_name,
          measure = measure,
          baseline = readr::parse_number(as.character(.data[[baseline_col]])),
          w4       = if (has_w4) readr::parse_number(as.character(.data[[w4_col]])) else NA_real_,
          w6       = if (has_w6) readr::parse_number(as.character(.data[[w6_col]])) else NA_real_
        )
    }
  ) %>%
    arrange(scale, measure, id)
}

# ----------------------------
# Add final endpoint + compute metrics once
# ----------------------------
add_final_and_metrics <- function(scale_long, resp_class) {
  stopifnot(all(c("id", "final_week", "final_status") %in% names(resp_class)))
  stopifnot(all(c("id","scale","measure","baseline","w4","w6") %in% names(scale_long)))
  
  out <- scale_long %>%
    left_join(resp_class %>% select(id, final_week, final_status), by = "id") %>%
    mutate(
      # protocol-defined endpoint
      final_score = case_when(
        final_week == 4L ~ w4,
        final_week == 6L ~ w6,
        TRUE             ~ NA_real_
      ),
      
      # timepoint-specific metrics (stored wide for speed/simple export)
      change_w4     = metric_change(baseline, w4),
      pct_change_w4 = metric_pct_change(baseline, w4),
      log_change_w4 = metric_log_change(baseline, w4),
      
      change_w6     = metric_change(baseline, w6),
      pct_change_w6 = metric_pct_change(baseline, w6),
      log_change_w6 = metric_log_change(baseline, w6),
      
      change_final     = metric_change(baseline, final_score),
      pct_change_final = metric_pct_change(baseline, final_score),
      log_change_final = metric_log_change(baseline, final_score)
    ) %>%
    arrange(scale, measure, id)
  
  stopifnot(!anyDuplicated(paste(out$id, out$scale, out$measure, sep = "||")))
  out
}

# ----------------------------
# Canonical summaries (used by artifact + Excel)
# ----------------------------
summarise_metrics <- function(scale_long) {
  metric_names <- c(
    "change_w4","pct_change_w4","log_change_w4",
    "change_w6","pct_change_w6","log_change_w6",
    "change_final","pct_change_final","log_change_final"
  )
  stopifnot(all(metric_names %in% names(scale_long)))
  
  scale_long %>%
    select(scale, measure, all_of(metric_names)) %>%
    pivot_longer(cols = all_of(metric_names), names_to = "metric_time", values_to = "value") %>%
    mutate(
      metric = case_when(
        str_starts(metric_time, "change_")     ~ "change",
        str_starts(metric_time, "pct_change_") ~ "pct_change",
        str_starts(metric_time, "log_change_") ~ "log_change",
        TRUE ~ NA_character_
      ),
      timepoint = case_when(
        str_ends(metric_time, "_w4")    ~ "W4",
        str_ends(metric_time, "_w6")    ~ "W6",
        str_ends(metric_time, "_final") ~ "Final",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(metric), !is.na(timepoint)) %>%
    group_by(scale, measure, timepoint, metric) %>%
    summarise(metric_summary_vec(value), .groups = "drop") %>%
    mutate(
      timepoint = factor(timepoint, levels = TIMEPOINT_ORDER),
      metric    = factor(metric, levels = METRIC_ORDER)
    ) %>%
    arrange(scale, measure, timepoint, metric)
}

summarise_baseline <- function(scale_long) {
  scale_long %>%
    group_by(scale, measure) %>%
    summarise(metric_summary_vec(baseline), .groups = "drop") %>%
    arrange(scale, measure)
}

# ----------------------------
# Excel view helpers (presentation-only)
# ----------------------------

# 1-row baseline table (shown ONCE per measure)
format_baseline_row <- function(summary_baseline, scale_keep, measure_keep,
                                digits_mean = 2, digits_sd = 2, digits_ci = 2) {
  df <- summary_baseline %>%
    filter(scale == scale_keep, measure == measure_keep) %>%
    mutate(
      mean_sd = sprintf(paste0("%.", digits_mean, "f (%.", digits_sd, "f)"), mean, sd),
      ci_95   = sprintf(paste0("[%.", digits_ci, "f, %.", digits_ci, "f]"), ci_low, ci_high)
    ) %>%
    select(n, mean_sd, ci_95)
  
  # always return a single row
  if (nrow(df) == 0) df <- tibble(n = 0L, mean_sd = NA_character_, ci_95 = NA_character_)
  tibble(timepoint = "Baseline") %>% bind_cols(df[1, , drop = FALSE])
}

# mini table for a metric (W4/W6/Final only)
format_overall_mini <- function(summary_overall,
                                scale_keep,
                                measure_keep,
                                metric_keep,
                                digits_mean = 2,
                                digits_sd = 2,
                                digits_ci = 2) {
  df <- summary_overall %>%
    filter(scale == scale_keep, measure == measure_keep, metric == metric_keep) %>%
    mutate(
      timepoint = as.character(timepoint),
      mean_sd = sprintf(paste0("%.", digits_mean, "f (%.", digits_sd, "f)"), mean, sd),
      ci_95   = sprintf(paste0("[%.", digits_ci, "f, %.", digits_ci, "f]"), ci_low, ci_high)
    ) %>%
    select(timepoint, n, mean_sd, ci_95)
  
  tibble(timepoint = TIMEPOINT_ORDER) %>%
    left_join(df, by = "timepoint") %>%
    mutate(n = replace_na(n, 0L))
}

# Stack heterogeneous blocks (unions columns); presentation-only => all character.
stack_blocks <- function(blocks_named) {
  stopifnot(is.list(blocks_named), length(blocks_named) > 0, !is.null(names(blocks_named)))
  cols_all <- unique(unlist(lapply(blocks_named, names)))
  
  normalize_block <- function(df) {
    df <- as_tibble(df)
    miss <- setdiff(cols_all, names(df))
    if (length(miss)) df[miss] <- NA
    df <- df[, cols_all, drop = FALSE]
    df %>% mutate(across(everything(), as.character))
  }
  
  make_row <- function(first_cell = NA_character_) {
    r <- as_tibble(setNames(as.list(rep(NA_character_, length(cols_all))), cols_all))
    r[[cols_all[1]]] <- first_cell
    r
  }
  
  out <- tibble()
  for (nm in names(blocks_named)) {
    df <- normalize_block(blocks_named[[nm]])
    title_row  <- make_row(nm)
    header_row <- as_tibble(setNames(as.list(cols_all), cols_all)) %>% mutate(across(everything(), as.character))
    blank_row  <- make_row(NA_character_)
    out <- bind_rows(out, title_row, header_row, df, blank_row)
  }
  out
}

# Stack blocks that share the same schema (keeps sheet narrow)
stack_same_schema <- function(blocks_named) {
  stopifnot(is.list(blocks_named), length(blocks_named) > 0, !is.null(names(blocks_named)))
  cols <- names(as_tibble(blocks_named[[1]]))
  stopifnot(all(vapply(blocks_named, function(x) identical(names(as_tibble(x)), cols), logical(1))))
  
  out <- tibble()
  for (nm in names(blocks_named)) {
    title_row <- as_tibble(setNames(as.list(rep(NA_character_, length(cols))), cols))
    title_row[[cols[1]]] <- nm
    header_row <- as_tibble(setNames(as.list(cols), cols))
    df <- as_tibble(blocks_named[[nm]]) %>% mutate(across(everything(), as.character))
    blank_row <- as_tibble(setNames(as.list(rep(NA_character_, length(cols))), cols))
    out <- bind_rows(out, title_row, header_row, df, blank_row)
  }
  out
}

# ----------------------------
# Load artifact0
# ----------------------------
artifact0 <- readRDS(IN_RDS_ART0)
stopifnot(is.list(artifact0), "tables" %in% names(artifact0))
tables <- artifact0$tables
stopifnot(all(c("hrsd17", "hrsd17_no_sleep", "lseq_wide", "bai") %in% names(tables)))

# ----------------------------
# Build canonical objects
# ----------------------------
resp_class <- classify_hrsd(tables$hrsd17)

scale_long <- bind_rows(
  extract_scale_long(tables$hrsd17,          "hrsd17"),
  extract_scale_long(tables$hrsd17_no_sleep, "hrsd17_no_sleep"),
  extract_scale_long(tables$bai,             "bai"),
  extract_scale_long(tables$lseq_wide,       "lseq")
)

scale_long <- add_final_and_metrics(scale_long, resp_class)

summary_overall  <- summarise_metrics(scale_long)
summary_baseline <- summarise_baseline(scale_long)

# ----------------------------
# HRSD status + QC views (resp_class only)
# ----------------------------
wk4_stats <- resp_class %>%
  count(status = status_wk4, name = "n") %>%
  mutate(prevalence = n / sum(n)) %>%
  complete(status = c(STATUS_REMISSION, STATUS_RESPONSE, STATUS_NON_RESPONSE, STATUS_MISSING),
           fill = list(n = 0L, prevalence = 0)) %>%
  arrange(match(status, c(STATUS_REMISSION, STATUS_RESPONSE, STATUS_NON_RESPONSE, STATUS_MISSING)))

wk6_stats <- resp_class %>%
  count(status = status_wk6, name = "n") %>%
  mutate(prevalence = n / sum(n)) %>%
  complete(status = c(STATUS_REMISSION, STATUS_RESPONSE, STATUS_NON_RESPONSE, STATUS_EARLY_REM_W6, STATUS_MISSING),
           fill = list(n = 0L, prevalence = 0)) %>%
  arrange(match(status, c(STATUS_REMISSION, STATUS_RESPONSE, STATUS_NON_RESPONSE, STATUS_EARLY_REM_W6, STATUS_MISSING)))

final_stats <- resp_class %>%
  count(status = final_status, name = "n") %>%
  mutate(prevalence = n / sum(n)) %>%
  complete(status = c(STATUS_REMISSION, STATUS_RESPONSE, STATUS_NON_RESPONSE, STATUS_MISSING),
           fill = list(n = 0L, prevalence = 0)) %>%
  arrange(match(status, c(STATUS_REMISSION, STATUS_RESPONSE, STATUS_NON_RESPONSE, STATUS_MISSING)))

qc_rows <- resp_class %>%
  transmute(
    id,
    missing_baseline = is.na(hrsd17_baseline),
    missing_w4       = is.na(hrsd17_w4),
    missing_w6       = is.na(hrsd17_w6),
    status_wk4,
    status_wk6,
    final_status,
    qc_w6_present_despite_w4_remission,
    qc_w6_missing_despite_not_w4_remission
  ) %>%
  filter(
    missing_baseline | missing_w4 | missing_w6 |
      qc_w6_present_despite_w4_remission | qc_w6_missing_despite_not_w4_remission
  ) %>%
  arrange(desc(qc_w6_present_despite_w4_remission),
          desc(qc_w6_missing_despite_not_w4_remission),
          id)

qc_summary <- tibble(
  n_total = nrow(resp_class),
  n_missing_baseline = sum(is.na(resp_class$hrsd17_baseline)),
  n_missing_w4       = sum(is.na(resp_class$hrsd17_w4)),
  n_missing_w6       = sum(is.na(resp_class$hrsd17_w6)),
  n_w6_present_despite_w4_remission = sum(resp_class$qc_w6_present_despite_w4_remission, na.rm = TRUE),
  n_w6_missing_despite_not_w4_remission = sum(resp_class$qc_w6_missing_despite_not_w4_remission, na.rm = TRUE)
)

# ----------------------------
# Excel output (views)
# ----------------------------

# Participant sheet: wide-ish, but derived directly from scale_long
participants_for_scale <- function(scale_keep) {
  scale_long %>%
    filter(scale == scale_keep) %>%
    select(
      id, measure,
      baseline, w4, w6, final_week, final_status, final_score,
      change_w4, pct_change_w4, log_change_w4,
      change_w6, pct_change_w6, log_change_w6,
      change_final, pct_change_final, log_change_final
    ) %>%
    arrange(measure, id)
}

# Overall sheet builder:
# For EACH measure:
#   - Baseline score (shown once)
#   - change / pct_change / log_change mini tables (W4/W6/Final)
overall_sheet_for_scale <- function(scale_keep, measures, label_prefix) {
  blocks <- list()
  
  for (m in measures) {
    # baseline once per measure
    blocks[[paste0(m, " — baseline score")]] <- format_baseline_row(summary_baseline, scale_keep, m, 2, 2, 2)
    
    # then the 3 metric minis
    blocks[[paste0(m, " — change")]]     <- format_overall_mini(summary_overall, scale_keep, m, "change",     2, 2, 2)
    blocks[[paste0(m, " — pct_change")]] <- format_overall_mini(summary_overall, scale_keep, m, "pct_change", 3, 3, 3)
    blocks[[paste0(m, " — log_change")]] <- format_overall_mini(summary_overall, scale_keep, m, "log_change", 3, 3, 3)
  }
  
  # If there is only one measure, use nicer labels
  if (length(measures) == 1) {
    m <- measures[[1]]
    names(blocks) <- sub(paste0("^", m, " — "), paste0(label_prefix, " — "), names(blocks))
  }
  
  stack_blocks(blocks)
}

# Measures per scale come from baseline summary (covers all measures)
measures_by_scale <- summary_baseline %>%
  distinct(scale, measure) %>%
  group_by(scale) %>%
  summarise(measures = list(sort(unique(measure))), .groups = "drop")

get_measures <- function(scale_keep) {
  measures_by_scale %>% filter(scale == scale_keep) %>% pull(measures) %>% .[[1]]
}

# HRSD status + QC sheets
sheet_hrsd17_status <- stack_same_schema(list(
  "HRSD17 — wk4 status"   = wk4_stats,
  "HRSD17 — wk6 status"   = wk6_stats,
  "HRSD17 — final status" = final_stats
))

qc_summary_kv <- qc_summary %>%
  pivot_longer(cols = everything(), names_to = "metric", values_to = "value")

sheet_hrsd17_qc <- stack_blocks(list(
  "HRSD17 — QC summary" = qc_summary_kv,
  "HRSD17 — QC rows"    = qc_rows
))

# Overall sheets
sheet_hrsd17_overall <- overall_sheet_for_scale("hrsd17", get_measures("hrsd17"), "HRSD17")
sheet_hns_overall    <- overall_sheet_for_scale("hrsd17_no_sleep", get_measures("hrsd17_no_sleep"), "HRSD17_no_sleep")
sheet_bai_overall    <- overall_sheet_for_scale("bai", get_measures("bai"), "BAI")
sheet_lseq_overall   <- overall_sheet_for_scale("lseq", get_measures("lseq"), "LSEQ")

xlsx_sheets <- list(
  "HRSD17_Participants" = participants_for_scale("hrsd17"),
  "HRSD17_Status"       = sheet_hrsd17_status,
  "HRSD17_QC"           = sheet_hrsd17_qc,
  "HRSD17_Overall"      = sheet_hrsd17_overall,
  
  "HNS_Participants"    = participants_for_scale("hrsd17_no_sleep"),
  "HNS_Overall"         = sheet_hns_overall,
  
  "BAI_Participants"    = participants_for_scale("bai"),
  "BAI_Overall"         = sheet_bai_overall,
  
  "LSEQ_Participants"   = participants_for_scale("lseq"),
  "LSEQ_Overall"        = sheet_lseq_overall
)

write_xlsx(xlsx_sheets, OUT_XLSX)
message("Wrote: ", OUT_XLSX)

# ----------------------------
# Save artifact
# ----------------------------
artifact4 <- list(
  resp_class = resp_class,
  scale_long = scale_long,
  summary_baseline = summary_baseline,
  summary_overall = summary_overall,
  inputs = list(in_rds_art0 = IN_RDS_ART0)
)

saveRDS(artifact4, OUT_RDS)
message("Wrote: ", OUT_RDS)

# ----------------------------
# Minimal console confirmation
# ----------------------------
cat("\nQC summary (HRSD17):\n")
print(qc_summary)
cat("\nFinal status stats (HRSD17):\n")
print(final_stats)