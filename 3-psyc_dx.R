# 3-psyc_dx.R
# ------------------------------------------------------------------------------
# Purpose
#   Clean MINI interview data into:
#     A) Per-participant primary diagnosis (from clinician primary_diagnosis)
#        + mood features (MINI-derived flags/specifiers)
#     B) Long-format current comorbidities (excluding mood diagnoses)
#        + explicit OCD comorbidity if primary_diagnosis == MDD_and_OCD
#     C) Sample stats (primary prevalence, comorbidity prevalence, suicidality separate)
#
# Input (ONLY)
#   intermediary_data/ARTIFACT_0-clean_tables.rds  (expects tables$mini_fl)
#
# Outputs
#   output_tables/OUTPUT_3-psyc_dx.xlsx
#   intermediary_data/ARTIFACT_3-psyc_dx.rds
#
# Assumptions (per your pipeline)
#   - mini_fl column names are already janitor::clean_names()'d upstream
#   - diagnosis flags are already clean 0/1 (with NA where missing/not assessed)
#   - primary_diagnosis is a curated clinician judgement label:
#       {MDD, MDE, BIPOLAR, MDD_and_OCD}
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
OUT_XLSX    <- file.path(TAB_DIR,   "OUTPUT_3-psyc_dx.xlsx")
OUT_RDS     <- file.path(INTER_DIR, "ARTIFACT_3-psyc_dx.rds")

# ----------------------------
# Helper
# ----------------------------
safe_row_any1 <- function(df, cols) {
  mat <- df %>% select(all_of(cols))
  apply(mat, 1, function(r) any(r == 1, na.rm = TRUE))
}

# ----------------------------
# Load ARTIFACT_0 and mini_fl
# ----------------------------
artifact0 <- readRDS(IN_RDS_ART0)
stopifnot(is.list(artifact0), "tables" %in% names(artifact0))
stopifnot("mini_fl" %in% names(artifact0$tables))

mini <- artifact0$tables$mini_fl %>%
  mutate(id = as.character(id))

stopifnot("id" %in% names(mini))
stopifnot("primary_diagnosis" %in% names(mini))

# ----------------------------
# Primary diagnosis from clinician-judged primary_diagnosis (authoritative)
# ----------------------------
mini_dx <- mini %>%
  mutate(
    primary_diagnosis = str_to_upper(str_trim(as.character(primary_diagnosis))),
    primary_dx_clean = case_when(
      primary_diagnosis == "MDD" ~ "Major Depressive Disorder (primary)",
      primary_diagnosis == "MDE" ~ "Major Depressive Episode (primary)",
      primary_diagnosis == "BIPOLAR" ~ "Bipolar Disorder (primary)",
      primary_diagnosis == "MDD_AND_OCD" ~ "Major Depressive Disorder (primary)",
      is.na(primary_diagnosis) | primary_diagnosis == "" ~ "Missing (primary_diagnosis)",
      TRUE ~ "Unknown/Other (check primary_diagnosis)"
    ),
    primary_dx_family = case_when(
      primary_diagnosis == "BIPOLAR" ~ "BIPOLAR",
      primary_diagnosis %in% c("MDD", "MDD_AND_OCD") ~ "MDD",
      primary_diagnosis == "MDE" ~ "MDE",
      is.na(primary_diagnosis) | primary_diagnosis == "" ~ "MISSING",
      TRUE ~ "UNKNOWN"
    ),
    dx_source = "CLINICIAN_PRIMARY_DIAGNOSIS"
  )

# ----------------------------
# Table A: primary dx + mood features
#   (These are MINI-derived features/flags; primary itself is clinician-defined.)
# ----------------------------
mood_feature_cols <- c(
  "mini_mde","mde_cur","mde_past","mde_recur","mde_cur_length",
  "md_psy_life","md_psy_cur",
  "mdd_cur","mdd_past","mdd_psy_cur","mdd_psy_past",
  "bpd1_cur","bpd1_past","bpd1_psy_cur","bpd1_psy_past",
  "bpd1_rec_man","bpd1_rec_dep","bpd1_rec_hyp","bpd1_rec_un",
  "bpd1_mild","bpd1_mod","bpd1_sev",
  "bpd2_cur","bpd2_past",
  "bpd2_rec_man","bpd2_rec_dep","bpd2_rec_hyp","bpd2_rec_un",
  "bpdun_cur","bpdun_past"
)

# Ensure these exist in your mini_fl; if you truly always have them, keep stopifnot.
stopifnot(all(mood_feature_cols %in% names(mini_dx)))

# Keep mini_primary too (free-text) for QC/traceability if present
stopifnot("mini_primary" %in% names(mini_dx))

primary_dx_tbl <- mini_dx %>%
  select(
    id,
    dx_source,
    primary_dx_clean,
    primary_dx_family,
    primary_diagnosis,
    mini_primary,
    all_of(mood_feature_cols)
  ) %>%
  arrange(id)

primary_dx_stats <- primary_dx_tbl %>%
  count(primary_dx_clean, sort = TRUE) %>%
  mutate(prevalence = n / sum(n))

qc_primary_compare <- primary_dx_tbl %>%
  transmute(
    id,
    primary_dx_clean,
    primary_dx_family,
    primary_diagnosis_raw = as.character(primary_diagnosis),
    mini_primary = as.character(mini_primary)
  )

# ----------------------------
# Suicidality separate (participant + stats)
# ----------------------------
sui_cols <- c(
  "mini_sui","sui_score","sui_cur","sui_lifeat","sui_likely",
  "mini_sbd","sbd_cur","sbd_early_rem","sbd_rem"
)
stopifnot(all(sui_cols %in% names(mini_dx)))

suicidality_tbl <- mini_dx %>%
  select(id, all_of(sui_cols)) %>%
  mutate(
    sui_severity = case_when(
      is.na(sui_score) ~ NA_character_,
      sui_score == 1 ~ "Low (1)",
      sui_score == 2 ~ "Moderate (2)",
      sui_score == 3 ~ "High (3)",
      TRUE ~ "Other/Unknown"
    )
  )

suicidality_stats <- suicidality_tbl %>%
  summarise(
    n = n(),
    n_mini_sui_yes   = sum(mini_sui == 1, na.rm = TRUE),
    pct_mini_sui_yes = n_mini_sui_yes / n,
    n_sui_cur_yes    = sum(sui_cur == 1, na.rm = TRUE),
    pct_sui_cur_yes  = n_sui_cur_yes / n
  )

suicidality_severity_dist <- suicidality_tbl %>%
  count(sui_severity, sort = TRUE) %>%
  mutate(prevalence = n / sum(n))

# ----------------------------
# Comorbidities (CURRENT only; suicidality separate; mood excluded)
# ----------------------------
dx_map <- tibble::tribble(
  ~dx_code,   ~dx_label,                                     ~cur_cols,
  "PD",       "Panic disorder (current)",                     c("pd_current", "pd_cur"),
  "AGOR",     "Agoraphobia (current)",                        c("agor_cur"),
  "SAD",      "Social anxiety disorder (current)",            c("sad_cur"),
  "OCD",      "Obsessive-compulsive disorder (current)",      c("ocd_cur"),
  "PTSD",     "PTSD (current)",                               c("ptsd_cur"),
  "GAD",      "Generalized anxiety disorder (current)",       c("gad_cur"),
  "AUD_12M",  "Alcohol use disorder (past 12 months)",        c("mini_aud"),
  "SUD_12M",  "Substance use disorder (past 12 months)",      c("mini_sud"),
  "PSYCH",    "Psychotic disorder (current)",                 c("psyd_cur"),
  "AN",       "Anorexia nervosa (current)",                   c("ed_an_cur"),
  "BN",       "Bulimia nervosa (current)",                    c("ed_bn_cur"),
  "BED",      "Binge eating disorder (current)",              c("bed_cur")
)

all_dx_cols <- unique(unlist(dx_map$cur_cols, use.names = FALSE))
stopifnot(all(all_dx_cols %in% names(mini_dx)))

comorb_long <- map_dfr(seq_len(nrow(dx_map)), function(i) {
  dx_code  <- dx_map$dx_code[[i]]
  dx_label <- dx_map$dx_label[[i]]
  cols_i   <- dx_map$cur_cols[[i]]
  
  tibble(
    id = mini_dx$id,
    dx_code = dx_code,
    dx_label = dx_label,
    present_current = safe_row_any1(mini_dx, cols_i),
    source_cols = paste(cols_i, collapse = "|")
  )
}) %>%
  filter(present_current) %>%
  arrange(dx_code, id)

# Add OCD comorbidity if encoded in clinician primary label (MDD_and_OCD)
ocd_from_primary <- mini_dx %>%
  filter(primary_diagnosis == "MDD_AND_OCD") %>%
  transmute(
    id,
    dx_code = "OCD",
    dx_label = "Obsessive-compulsive disorder (current)",
    present_current = TRUE,
    source_cols = "primary_diagnosis:MDD_and_OCD"
  )

comorb_long <- bind_rows(comorb_long, ocd_from_primary) %>%
  distinct(id, dx_code, .keep_all = TRUE) %>%
  arrange(dx_code, id)

comorb_wide <- tibble(id = mini_dx$id) %>%
  left_join(
    comorb_long %>%
      transmute(id, dx_code, value = 1L) %>%
      distinct(),
    by = "id"
  ) %>%
  pivot_wider(names_from = dx_code, values_from = value, values_fill = 0L) %>%
  arrange(id)

comorb_stats <- comorb_long %>%
  count(dx_code, dx_label, sort = TRUE) %>%
  mutate(
    n_total = n_distinct(mini_dx$id),
    prevalence = n / n_total
  )

comorb_count_dist <- comorb_wide %>%
  mutate(n_comorbid_current = if (ncol(.) > 1) rowSums(across(-id)) else 0L) %>%
  count(n_comorbid_current, sort = TRUE) %>%
  mutate(prevalence = n / sum(n))

# ----------------------------
# Write outputs
# ----------------------------
sheets <- list(
  A_primary_dx_participant = primary_dx_tbl,
  A_primary_dx_stats       = primary_dx_stats,
  B_comorbidities_long     = comorb_long,
  B_comorbidities_wide     = comorb_wide,
  C_comorbidity_stats      = comorb_stats,
  C_comorbidity_count_dist = comorb_count_dist,
  suicidality_participant  = suicidality_tbl,
  suicidality_stats        = suicidality_stats,
  suicidality_severity     = suicidality_severity_dist,
  qc_primary_compare       = qc_primary_compare
)

write_xlsx(sheets, OUT_XLSX)
message("Wrote: ", OUT_XLSX)

saveRDS(
  list(
    primary_dx_tbl = primary_dx_tbl,
    primary_dx_stats = primary_dx_stats,
    comorb_long = comorb_long,
    comorb_wide = comorb_wide,
    comorb_stats = comorb_stats,
    comorb_count_dist = comorb_count_dist,
    suicidality_tbl = suicidality_tbl,
    suicidality_stats = suicidality_stats,
    suicidality_severity_dist = suicidality_severity_dist,
    qc_primary_compare = qc_primary_compare,
    inputs = list(in_rds_art0 = IN_RDS_ART0)
  ),
  OUT_RDS
)
message("Wrote: ", OUT_RDS)

# ----------------------------
# Lightweight console QC
# ----------------------------
cat("\nPrimary DX (top):\n")
print(head(primary_dx_stats, 10))

cat("\nComorbidity prevalence (top):\n")
print(head(comorb_stats, 15))

cat("\nSuicidality stats:\n")
print(suicidality_stats)
