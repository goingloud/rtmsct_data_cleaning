# 2-conmed_summary.R
# ------------------------------------------------------------------------------
# Purpose
#   CONMED SUMMARY: Build a per-participant 0/1 matrix indicating whether a
#   participant is taking ANY medication in each category (1=yes, 0=no).
#   Past meds do NOT count.
#
# Input
#   intermediary_data/ARTIFACT_1-cat_drugs_tables.rds
#
# Outputs
#   output_tables/OUTPUT_2-conmed_summary.xlsx
#   intermediary_data/ARTIFACT_2-conmed_summary.rds
#
# Notes
#   - Uses conmed_categorized_overwrite from ARTIFACT_1
#   - Excludes rows where med_category is PAST or FAIL (and NA/blank)
#   - Collapses multiple episodes/slots within category via "any" -> 1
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

IN_RDS_ART1 <- file.path(INTER_DIR, "ARTIFACT_1-cat_drugs_tables.rds")

OUT_XLSX <- file.path(TAB_DIR,   "OUTPUT_2-conmed_summary.xlsx")
OUT_RDS  <- file.path(INTER_DIR, "ARTIFACT_2-conmed_summary.rds")

# ----------------------------
# Labels (must match 1-cat_drugs.R)
# ----------------------------
PAST_LABEL <- "PAST"
FAIL_LABEL <- "FAIL"

# ----------------------------
# Load ARTIFACT_1
# ----------------------------
artifact1 <- readRDS(IN_RDS_ART1)

stopifnot(is.list(artifact1))
stopifnot("conmed_categorized_overwrite" %in% names(artifact1))

conmed <- artifact1$conmed_categorized_overwrite %>%
  mutate(
    id = as.character(id),
    med_category = str_to_upper(str_trim(as.character(med_category)))
  )

first_tx <- NULL
if ("first_tx" %in% names(artifact1)) {
  first_tx <- artifact1$first_tx %>% mutate(id = as.character(id))
}

stopifnot(all(c("id", "med_category") %in% names(conmed)))

# ----------------------------
# Excluded rows (long) + excluded summary
# ----------------------------
pick_existing <- function(df, cols) cols[cols %in% names(df)]

excluded_rows_long <- conmed %>%
  mutate(excl_reason = case_when(
    is.na(med_category) | !nzchar(med_category) ~ "EXCL:NA_CATEGORY",
    med_category == PAST_LABEL ~ "EXCL:PAST",
    med_category == FAIL_LABEL ~ "EXCL:FAIL",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(excl_reason)) %>%
  select(all_of(pick_existing(
    .,
    c(
      "id", "excl_reason",
      "source", "slot",
      "med_name", "med_name_norm",
      "indication", "dose", "unit", "freq", "route",
      "start_raw", "start_date", "start_precision",
      "stop_raw",  "stop_date",  "stop_precision",
      "med_category"
    )
  ))) %>%
  arrange(excl_reason, id, med_name)

excluded_summary <- excluded_rows_long %>%
  count(excl_reason, sort = TRUE)

# ----------------------------
# Active meds (used for 0/1 matrix)
# ----------------------------
conmed_active <- conmed %>%
  filter(
    !is.na(med_category),
    nzchar(med_category),
    med_category != PAST_LABEL,
    med_category != FAIL_LABEL
  )

if (nrow(conmed_active) == 0) {
  stop("No non-PAST/non-FAIL categorized medications found in conmed_categorized_overwrite.")
}

# ----------------------------
# Define participant universe + category universe
# ----------------------------
all_ids <- sort(unique(conmed$id))
if (!is.null(first_tx) && "id" %in% names(first_tx)) {
  all_ids <- sort(unique(c(all_ids, first_tx$id)))
}

all_cats <- sort(unique(conmed_active$med_category))

# ----------------------------
# Build 0/1 matrix (any med in category -> 1)
# ----------------------------
conmed_binary_long <- conmed_active %>%
  distinct(id, med_category) %>%
  mutate(value = 1L)

conmed_binary_mat <- tibble(id = all_ids) %>%
  left_join(conmed_binary_long, by = "id") %>%
  tidyr::pivot_wider(
    names_from  = med_category,
    values_from = value,
    values_fill = 0L,
    values_fn   = list(value = max)
  ) %>%
  # Ensure all expected categories exist as columns
  {
    missing_cols <- setdiff(all_cats, names(.))
    if (length(missing_cols)) {
      for (cc in missing_cols) .[[cc]] <- 0L
    }
    .
  } %>%
  select(id, all_of(all_cats)) %>%
  arrange(id)

# ----------------------------
# QC summary + category prevalence
# ----------------------------
qc_summary <- tibble(
  n_participants_total            = length(all_ids),
  n_participants_with_conmed_rows = n_distinct(conmed$id),
  n_categories_active             = length(all_cats),
  n_rows_conmed_total             = nrow(conmed),
  n_rows_conmed_active            = nrow(conmed_active),
  n_participants_any_active       = sum(rowSums(select(conmed_binary_mat, -id)) > 0)
)

category_prevalence <- conmed_binary_mat %>%
  summarise(across(-id, ~ sum(.x == 1L))) %>%
  pivot_longer(everything(), names_to = "med_category", values_to = "n_participants") %>%
  mutate(prevalence = n_participants / nrow(conmed_binary_mat)) %>%
  arrange(desc(n_participants), med_category)

# ----------------------------
# Write outputs
# ----------------------------
write_xlsx(
  list(
    conmed_binary_matrix  = conmed_binary_mat,
    category_prevalence   = category_prevalence,
    qc_summary            = qc_summary,
    excluded_rows_summary = excluded_summary,
    excluded_rows_long    = excluded_rows_long
  ),
  OUT_XLSX
)
message("Wrote: ", OUT_XLSX)

saveRDS(
  list(
    conmed_binary_mat    = conmed_binary_mat,
    category_prevalence  = category_prevalence,
    qc_summary           = qc_summary,
    excluded_summary     = excluded_summary,
    excluded_rows_long   = excluded_rows_long,
    inputs               = list(in_rds_art1 = IN_RDS_ART1)
  ),
  OUT_RDS
)
message("Wrote: ", OUT_RDS)

# ----------------------------
# Lightweight console QC
# ----------------------------
cat("\nQC summary:\n")
print(qc_summary)

cat("\nExcluded rows summary:\n")
print(excluded_summary)

cat("\nExcluded rows (first 30):\n")
print(head(excluded_rows_long, 30))

cat("\nTop categories by participant count:\n")
print(head(category_prevalence, 20))
