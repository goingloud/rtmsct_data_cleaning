# 1-cat_drugs.R
# ------------------------------------------------------------------------------
# Purpose
#   Categorize concomitant medication free-text into coarse classes using a local
#   dictionary (drug_dictionary.csv). Outputs categorized tables + QC artifacts.
#
# Inputs
#   intermediary_data/ARTIFACT_0-clean_tables.rds (conmed_episodes, tx_log)
#   input_data/drug_dictionary.csv (concept_id, preferred, category, synonyms)
#
# Outputs
#   output_tables/OUTPUT_1-cat_drugs.xlsx
#   intermediary_data/ARTIFACT_1-cat_drugs_tables.rds
#
# Rules (per episode)
#   1) stop_date < first acute tx date -> PAST
#   2) "(past)" marker in med_name     -> PAST
#   3) Dictionary exact phrase match (token phrase containment)
#   4) Dictionary fuzzy match (guarded)
#   5) Otherwise -> FAIL (unless med_name is NA)
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(writexl)
  library(stringdist)
  library(lubridate)
})

# ----------------------------
# Paths
# ----------------------------
INPUT_DIR <- "input_data"
INTER_DIR <- "intermediary_data"
TAB_DIR   <- "output_tables"

dir.create(INTER_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TAB_DIR,   showWarnings = FALSE, recursive = TRUE)

IN_RDS_ART0 <- file.path(INTER_DIR, "ARTIFACT_0-clean_tables.rds")
DICT_CSV    <- file.path(INPUT_DIR, "drug_dictionary.csv")

OUT_XLSX <- file.path(TAB_DIR,   "OUTPUT_1-cat_drugs.xlsx")
OUT_RDS  <- file.path(INTER_DIR, "ARTIFACT_1-cat_drugs_tables.rds")

# ----------------------------
# Labels + fuzzy guardrails
# ----------------------------
FAIL_LABEL <- "FAIL"
PAST_LABEL <- "PAST"

FUZZY_MIN_CHARS       <- 8
FUZZY_MIN_TOKEN_CHARS <- 3
FUZZY_MAX_REL_DIST    <- 0.25

fuzzy_max_dist <- function(n_chars) {
  if (n_chars <= 9)  return(1L)
  if (n_chars <= 14) return(2L)
  if (n_chars <= 20) return(3L)
  4L
}

# ----------------------------
# Text + date helpers
# ----------------------------
normalize_med <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "\\(past\\)", " past ")
  x <- str_to_lower(x)
  x <- str_replace_all(x, "[^a-z0-9]+", " ")
  x <- str_replace_all(x, "\\b(xr|xl|er|sr|cr|dr|la|mr|odt)\\b", " ")
  str_squish(x)
}

tokenize <- function(x) {
  # At this point we assume upstream cleaning uses real NA; keep this minimal.
  if (is.na(x)) return(character(0))
  x <- str_squish(as.character(x))
  if (!nzchar(x)) return(character(0))
  toks <- str_split(x, " ", simplify = TRUE)
  toks <- as.character(toks)
  toks[toks != ""]
}

prep_tokens <- function(med) tokenize(normalize_med(med))

contains_phrase <- function(tokens, phrase_tokens) {
  k <- length(phrase_tokens); n <- length(tokens)
  if (k == 0 || n == 0 || n < k) return(FALSE)
  if (k == 1) return(phrase_tokens[[1]] %in% tokens)
  for (i in 1:(n - k + 1)) {
    if (all(tokens[i:(i + k - 1)] == phrase_tokens)) return(TRUE)
  }
  FALSE
}

is_past_entry <- function(x) {
  x <- tolower(as.character(x))
  !is.na(x) & grepl("(past)", x, fixed = TRUE)
}

med_name_key <- function(x) str_to_lower(str_squish(as.character(x)))

parse_tx_datetime <- function(x) {
  suppressWarnings(parse_date_time(
    x,
    orders = c(
      "Ymd HMS", "Ymd HM",
      "Y-m-d H:M:S", "Y-m-d H:M",
      "dmy HMS", "dmy HM",
      "mdy HMS", "mdy HM",
      "Ymd", "Y-m-d",
      "dmy", "mdy"
    ),
    tz = "UTC"
  ))
}

# Robust partial-date parser for conmed start/stop.
# Assumes upstream cleaning has already standardized missingness to true NA.
parse_partial_date <- function(x) {
  x0 <- trimws(as.character(x))
  
  prec <- case_when(
    is.na(x0) ~ NA_character_,
    str_detect(x0, "^[0-9]{4}$") ~ "year",
    str_detect(x0, "^(0?[1-9]|1[0-2])[-/][0-9]{4}$") ~ "month",   # MM-YYYY
    str_detect(x0, "^[0-9]{4}[-/](0?[1-9]|1[0-2])$") ~ "month",   # YYYY-MM
    str_detect(x0, "^[A-Za-z]{3}[-/][0-9]{2,4}$") ~ "month",      # Mon-YYYY
    TRUE ~ "day"
  )
  
  dt <- rep(as.Date(NA), length(x0))
  
  # year -> Jan 1
  i <- which(prec == "year")
  if (length(i)) dt[i] <- as.Date(paste0(x0[i], "-01-01"))
  
  # month (MM-YYYY)
  i <- which(prec == "month" & str_detect(x0, "^(0?[1-9]|1[0-2])[-/][0-9]{4}$"))
  if (length(i)) {
    mm <- str_match(x0[i], "^(0?[1-9]|1[0-2])[-/]([0-9]{4})$")
    dt[i] <- as.Date(sprintf("%04d-%02d-01", as.integer(mm[, 3]), as.integer(mm[, 2])))
  }
  
  # month (YYYY-MM)
  i <- which(prec == "month" & str_detect(x0, "^[0-9]{4}[-/](0?[1-9]|1[0-2])$"))
  if (length(i)) {
    mm <- str_match(x0[i], "^([0-9]{4})[-/](0?[1-9]|1[0-2])$")
    dt[i] <- as.Date(sprintf("%04d-%02d-01", as.integer(mm[, 2]), as.integer(mm[, 3])))
  }
  
  # month (alpha)
  i <- which(prec == "month" & is.na(dt))
  if (length(i)) {
    tmp <- suppressWarnings(parse_date_time(x0[i], orders = c("b-y", "b-Y", "b/y", "b/Y")))
    dt[i] <- as.Date(floor_date(tmp, "month"))
  }
  
  # day (dmy -> ymd -> mdy)
  i <- which(prec == "day")
  if (length(i)) {
    dt[i] <- suppressWarnings(dmy(x0[i]))
    j <- i[is.na(dt[i])]
    if (length(j)) dt[j] <- suppressWarnings(ymd(x0[j]))
    j <- i[is.na(dt[i])]
    if (length(j)) dt[j] <- suppressWarnings(mdy(x0[j]))
  }
  
  prec[!is.na(prec) & is.na(dt)] <- "unparsed"
  tibble(date = dt, precision = prec)
}

# ----------------------------
# Dictionary (expanded terms)
# ----------------------------
load_dictionary <- function(path) {
  # Assume dictionary is already clean: missingness is true NA and synonyms are pipe-delimited.
  readr::read_csv(path, show_col_types = FALSE) %>%
    transmute(
      concept_id = as.character(concept_id),
      preferred  = as.character(preferred),
      category   = toupper(str_trim(as.character(category))),
      synonyms   = as.character(synonyms)
    ) %>%
    mutate(
      term_list = pmap(list(concept_id, preferred, synonyms), function(concept_id, preferred, synonyms) {
        syns <- if (!is.na(synonyms) && nzchar(synonyms)) str_split(synonyms, "\\|")[[1]] else character(0)
        unique(c(preferred, syns, concept_id))
      })
    ) %>%
    select(concept_id, preferred, category, term_list) %>%
    unnest(term_list) %>%
    rename(term_raw = term_list) %>%
    mutate(
      term_norm   = normalize_med(term_raw),
      term_tokens = map(term_norm, tokenize),
      token_len   = map_int(term_tokens, length),
      term_chars  = nchar(term_norm)
    ) %>%
    filter(term_norm != "") %>%
    distinct(category, term_norm, .keep_all = TRUE) %>%
    arrange(desc(token_len), desc(term_chars), category)
}

DICT_TBL <- load_dictionary(DICT_CSV)

# ----------------------------
# Single-med inference (category + reason)
# ----------------------------
infer_one_detail <- function(med, dict_tbl = DICT_TBL, treat_past_as_na = TRUE) {
  if (is.na(med)) return(list(cat = NA_character_, reason = "NA_MED"))
  
  if (treat_past_as_na && is_past_entry(med)[1]) {
    return(list(cat = PAST_LABEL, reason = "PAST_TEXT"))
  }
  
  toks <- prep_tokens(med)
  if (!length(toks)) return(list(cat = NA_character_, reason = "EMPTY_AFTER_PREP"))
  
  # Exact match: scan dictionary in priority order (already sorted longest-first)
  for (i in seq_len(nrow(dict_tbl))) {
    if (contains_phrase(toks, dict_tbl$term_tokens[[i]])) {
      return(list(cat = dict_tbl$category[[i]], reason = paste0("DICT:", dict_tbl$term_norm[[i]])))
    }
  }
  
  # Guarded fuzzy match
  med_norm <- normalize_med(med)
  if (nchar(med_norm) < FUZZY_MIN_CHARS) return(list(cat = NA_character_, reason = "NO_MATCH"))
  
  informative <- unique(toks[nchar(toks) >= FUZZY_MIN_TOKEN_CHARS & !str_detect(toks, "^[0-9]+$")])
  if (!length(informative)) return(list(cat = NA_character_, reason = "NO_MATCH"))
  
  prefixes <- substr(informative[nchar(informative) >= 4], 1, 4)
  
  cand_idx <- which(vapply(dict_tbl$term_tokens, function(tt) {
    any(tt %in% informative) || (length(prefixes) && any(startsWith(tt, prefixes)))
  }, logical(1)))
  
  if (!length(cand_idx)) return(list(cat = NA_character_, reason = "NO_MATCH"))
  
  cand_terms <- dict_tbl$term_norm[cand_idx]
  maxDist <- fuzzy_max_dist(nchar(med_norm))
  
  j <- stringdist::amatch(med_norm, cand_terms, method = "osa", maxDist = maxDist)
  if (is.na(j)) return(list(cat = NA_character_, reason = "NO_MATCH"))
  
  hit  <- cand_terms[[j]]
  dist <- stringdist::stringdist(med_norm, hit, method = "osa")
  rel  <- dist / max(nchar(med_norm), nchar(hit))
  if (rel > FUZZY_MAX_REL_DIST) return(list(cat = NA_character_, reason = "NO_MATCH"))
  
  i <- cand_idx[[j]]
  list(cat = dict_tbl$category[[i]], reason = paste0("DICT_FUZZY:", med_norm, "~", hit))
}

infer_one <- function(med, dict_tbl = DICT_TBL, treat_past_as_na = TRUE) {
  infer_one_detail(med, dict_tbl, treat_past_as_na)$cat
}

# ----------------------------
# Episode categorization (adds joins + overrides)
# ----------------------------
categorize_conmed_episodes <- function(conmed_episodes,
                                       first_tx_tbl,
                                       overwrite_existing = FALSE,
                                       treat_past_as_na = TRUE,
                                       fail_label = FAIL_LABEL,
                                       dict_tbl = DICT_TBL) {
  stopifnot(all(c("id", "med_name", "med_category", "stop_date") %in% names(conmed_episodes)))
  stopifnot(all(c("id", "first_tx_date") %in% names(first_tx_tbl)))
  
  conmed_episodes %>%
    mutate(id = as.character(id)) %>%
    left_join(first_tx_tbl, by = "id") %>%
    mutate(
      past_by_stop_date = !is.na(stop_date) & !is.na(first_tx_date) & (stop_date < first_tx_date),
      
      med_category_existing = if_else(
        is.na(med_category),
        NA_character_,
        str_to_upper(str_trim(as.character(med_category)))
      ),
      
      med_category_inferred = vapply(
        med_name,
        function(m) infer_one(m, dict_tbl = dict_tbl, treat_past_as_na = treat_past_as_na),
        character(1)
      ),
      
      med_category_final = case_when(
        overwrite_existing ~ med_category_inferred,
        !overwrite_existing & !is.na(med_category_existing) ~ med_category_existing,
        TRUE ~ med_category_inferred
      ),
      
      med_category_final = case_when(
        past_by_stop_date ~ PAST_LABEL,
        is_past_entry(med_name) ~ PAST_LABEL,
        is.na(med_category_final) & !is.na(med_name) & !is_past_entry(med_name) ~ fail_label,
        TRUE ~ med_category_final
      )
    )
}

# ----------------------------
# Load artifact0 (tables)
# ----------------------------
artifact0 <- readRDS(IN_RDS_ART0)
stopifnot("tables" %in% names(artifact0))
stopifnot(all(c("conmed_episodes", "tx_log") %in% names(artifact0$tables)))

conmed_episodes <- artifact0$tables$conmed_episodes %>% mutate(id = as.character(id))
tx_log          <- artifact0$tables$tx_log          %>% mutate(id = as.character(id))

# ----------------------------
# Patch: (re)parse start/stop raw fields if present
# ----------------------------
patch_partial_dates <- function(df, raw_col, date_col, prec_col) {
  if (!(raw_col %in% names(df))) return(df)
  parsed <- parse_partial_date(df[[raw_col]])
  df[[date_col]] <- if_else(!is.na(parsed$date), parsed$date, df[[date_col]])
  df[[prec_col]] <- if_else(!is.na(parsed$precision), parsed$precision, df[[prec_col]])
  df
}

conmed_episodes <- conmed_episodes %>%
  patch_partial_dates("start_raw", "start_date", "start_precision") %>%
  patch_partial_dates("stop_raw",  "stop_date",  "stop_precision")

# ----------------------------
# First acute treatment date per participant (for PAST override)
# ----------------------------
first_tx <- tx_log %>%
  filter(phase == "treatment") %>%
  mutate(tx_dt = parse_tx_datetime(txlog_datetime)) %>%
  filter(!is.na(tx_dt)) %>%
  group_by(id) %>%
  summarise(first_tx_date = as.Date(min(tx_dt)), .groups = "drop")

# ----------------------------
# Run categorization: overwrite + no-overwrite
# ----------------------------
conmed_cat_overwrite <- categorize_conmed_episodes(
  conmed_episodes, first_tx_tbl = first_tx, overwrite_existing = TRUE
)

conmed_cat_no_overwrite <- categorize_conmed_episodes(
  conmed_episodes, first_tx_tbl = first_tx, overwrite_existing = FALSE
)

conmed_categorized_overwrite <- conmed_cat_overwrite %>%
  mutate(med_category = med_category_final) %>%
  select(-med_category_final)

conmed_categorized_no_overwrite <- conmed_cat_no_overwrite %>%
  mutate(med_category = med_category_final) %>%
  select(-med_category_final)

# ----------------------------
# QC: adjudication table for PAST/FAIL
# ----------------------------
qc_flags_tbl <- conmed_cat_overwrite %>%
  mutate(
    flag = case_when(
      med_category_final == PAST_LABEL ~ PAST_LABEL,
      med_category_final == FAIL_LABEL ~ FAIL_LABEL,
      TRUE ~ NA_character_
    ),
    decision_hint = case_when(
      flag == PAST_LABEL & past_by_stop_date ~ "PAST_BY_STOP_DATE",
      flag == PAST_LABEL & is_past_entry(med_name) ~ "PAST_TEXT",
      flag == FAIL_LABEL ~ "NO_MATCH",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(flag)) %>%
  mutate(
    inf = map(med_name, ~ infer_one_detail(.x, dict_tbl = DICT_TBL, treat_past_as_na = TRUE)),
    inferred_cat = map_chr(inf, "cat"),
    infer_reason = map_chr(inf, "reason")
  ) %>%
  select(
    id,
    flag,
    decision_hint,
    source,
    slot,
    med_name,
    med_name_norm,
    indication,
    dose, unit, freq, route,
    start_raw, start_date, start_precision,
    stop_raw,  stop_date,  stop_precision,
    first_tx_date,
    past_by_stop_date,
    inferred_cat, infer_reason,
    med_category_existing = med_category
  ) %>%
  arrange(flag, id, med_name)

qc_flag_summary <- qc_flags_tbl %>%
  count(flag, decision_hint, sort = TRUE)

# ----------------------------
# QC: overwrite vs non-overwrite diffs
# ----------------------------
diff_tbl <- conmed_cat_no_overwrite %>%
  transmute(
    id,
    med_name,
    med_name_norm = if ("med_name_norm" %in% names(.)) med_name_norm else med_name_key(med_name),
    cat_no = str_to_upper(str_trim(as.character(med_category_final)))
  ) %>%
  left_join(
    conmed_cat_overwrite %>%
      transmute(
        id,
        med_name,
        med_name_norm = if ("med_name_norm" %in% names(.)) med_name_norm else med_name_key(med_name),
        cat_over = str_to_upper(str_trim(as.character(med_category_final))),
        past_by_stop_date,
        first_tx_date
      ),
    by = c("id", "med_name", "med_name_norm")
  ) %>%
  filter(!(is.na(cat_no) & is.na(cat_over))) %>%
  filter(cat_no != cat_over) %>%
  arrange(id, med_name) %>%
  mutate(
    inf = map(med_name, ~ infer_one_detail(.x, dict_tbl = DICT_TBL, treat_past_as_na = TRUE)),
    inferred_cat = map_chr(inf, "cat"),
    infer_reason = map_chr(inf, "reason")
  ) %>%
  select(id, med_name, past_by_stop_date, first_tx_date, cat_no, cat_over, inferred_cat, infer_reason)

# ----------------------------
# Console QC (lightweight)
# ----------------------------
cat("\nQC: Flags for adjudication (PAST/FAIL)\n")
print(qc_flag_summary)
cat("\nQC: Differences between non-overwrite vs overwrite categorization\n")
cat("Rows in diff_tbl:", nrow(diff_tbl), "\n")

# ----------------------------
# Write outputs
# ----------------------------
write_xlsx(
  list(
    conmed_categorized_overwrite    = conmed_categorized_overwrite,
    conmed_categorized_no_overwrite = conmed_categorized_no_overwrite,
    qc_flags_past_fail              = qc_flags_tbl,
    qc_flags_summary                = qc_flag_summary,
    qc_overwrite_diffs              = diff_tbl
  ),
  OUT_XLSX
)
message("Wrote: ", OUT_XLSX)

saveRDS(
  list(
    conmed_categorized_overwrite    = conmed_categorized_overwrite,
    conmed_categorized_no_overwrite = conmed_cat_no_overwrite,
    first_tx = first_tx,
    qc_flags_tbl = qc_flags_tbl,
    qc_flag_summary = qc_flag_summary,
    diff_tbl = diff_tbl
  ),
  OUT_RDS
)
message("Wrote: ", OUT_RDS)
