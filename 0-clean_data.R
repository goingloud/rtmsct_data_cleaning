# 0-clean_data.R
# ------------------------------------------------------------------------------
# Purpose
#   Single ingestion/standardization entry point for the project. Reads raw input
#   files (xlsx + csv), applies light hygiene (IDs, names, selective columns),
#   and writes a single RDS artifact containing exportable, analysis-ready tables.
#
# Outputs
#   intermediary_data/ARTIFACT_0-clean_tables.rds
#     - artifact0$tables: canonical tables for downstream scripts
#   intermediary_data/ARTIFACT_0-clean_data_dat_clean_T_AZ.rds
#     - legacy conmed slots block (kept for compatibility with older scripts)
#
# Design notes
#   - Keep transformations minimal and “obviously correct”. Avoid speculative
#     reshaping; defer derived logic to later scripts unless required to make a
#     table atomic (e.g., tx_log phase/tx_session).
#   - Column naming standardized with janitor::clean_names().
#   - IDs are coerced to character and truncated at the first blank ID row for
#     the legacy Excel-style blocks.
#   - Import typing is explicit:
#       * All XLSX blocks imported as TEXT (readxl col_types="text")
#       * All CSV imports as CHARACTER (readr cols(.default=col_character()))
#       * We then explicitly CAST only columns used for logic.
#       * QC checks fail loudly if parsing/casting looks wrong.
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(janitor)
  library(lubridate)
  library(readr)
})

# ----------------------------
# Project folders (project root "~" = RStudio project root)
# ----------------------------
INPUT_DIR <- "input_data"
INTER_DIR <- "intermediary_data"
FIG_DIR   <- "output_figures"
TAB_DIR   <- "output_tables"

dir.create(INTER_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(FIG_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(TAB_DIR,   showWarnings = FALSE, recursive = TRUE)

# ----------------------------
# Config
# ----------------------------
NA_STRINGS <- c("", "NA", "N/A", "na", "n/a", "<NA>", "<na>", "none", "no", "None", "No")

SOURCES <- list(
  master = list(
    file = file.path(INPUT_DIR, "MASTER DATA (Thesis MSc)_Dec-01-2025_Clean.xlsx"),
    tab1 = list(
      conmed_range = "T3:AZ2000",  # legacy meds block (slots)
      psyc_range   = "T3:BE2000"   # ID in T + selected cols BA:BE within this range
    ),
    tab2 = list(
      mini_range = "AB3:DV2000"
    ),
    tab3 = list(
      wide_range = "N3:DP108"      # N required as ID; DP needed for BAI
    )
  ),
  conmed_full = list(
    file = file.path(INPUT_DIR, "CONMED Full Data - Raw version_2026-01-30.csv")
  ),
  missed_tx_log = list(
    file = file.path(INPUT_DIR, "Missed Tx Log - Raw version_DATA_2026-01-30.csv")
  ),
  tx_log = list(
    file = file.path(INPUT_DIR, "Tx Log - Raw version_2026-01-30.csv")
  )
)

OUT_RDS_LEGACY_MEDBLOCK <- file.path(INTER_DIR, "ARTIFACT_0-clean_data_dat_clean_T_AZ.rds")
OUT_RDS_TABLES          <- file.path(INTER_DIR, "ARTIFACT_0-clean_tables.rds")

# Drop columns we explicitly do not want to retain in the long tx_log table
DROP_TX_LOG_COLS <- c(
  "treatment_log_complete",
  "redcap_repeat_instrument",
  "redcap_survey_identifier",
  "trig_yesno"
)

# ----------------------------
# Import typing policy (explicit)
# ----------------------------
# XLSX: import everything as TEXT (safer than readxl guessing)
XLSX_COL_TYPES_DEFAULT <- "text"

# CSV: import everything as CHARACTER (safer than readr guessing)
CSV_COL_TYPES_DEFAULT <- readr::cols(.default = readr::col_character())

# ----------------------------
# Helpers (minimal + used)
# ----------------------------
coerce_id <- function(x) {
  out <- trimws(as.character(x))
  out[out == ""] <- NA_character_
  out
}

# Excel export blocks can include trailing blank rows; truncate deterministically.
truncate_at_first_blank_id <- function(df, id_col = "id") {
  stopifnot(id_col %in% names(df))
  id_chr <- coerce_id(df[[id_col]])
  end_i  <- which(is.na(id_chr))
  if (length(end_i) == 0) return(df)
  if (end_i[1] == 1) return(df[0, , drop = FALSE])
  df %>% slice(1:(end_i[1] - 1))
}

read_block_xlsx <- function(path, sheet, range, na_strings = NA_STRINGS, col_types = XLSX_COL_TYPES_DEFAULT) {
  suppressMessages(readxl::read_excel(
    path = path,
    sheet = sheet,
    range = range,
    na = na_strings,
    col_types = col_types,          # <- explicit typing
    .name_repair = "minimal"
  ))
}

read_csv_file <- function(path, na_strings = NA_STRINGS, col_types = CSV_COL_TYPES_DEFAULT) {
  suppressMessages(readr::read_csv(
    file = path,
    na = na_strings,
    col_types = col_types,          # <- explicit typing
    show_col_types = FALSE,
    progress = FALSE
  ))
}

# Standardize ID column name + type; apply truncation rule for Excel-style blocks.
ensure_id <- function(df) {
  df <- janitor::clean_names(df)
  
  id_candidates <- c("id", "study_id", "participant", "participant_id", "subject_id", "record_id")
  hit <- intersect(id_candidates, names(df))
  
  if (length(hit) >= 1) {
    df <- df %>% rename(id = all_of(hit[1]))
  } else {
    names(df)[1] <- "id"
  }
  
  df %>%
    mutate(id = coerce_id(id)) %>%
    truncate_at_first_blank_id("id")
}

# Canonical key for matching medication names across sources.
med_name_key <- function(x) {
  x %>%
    as.character() %>%
    str_squish() %>%
    str_to_lower()
}

# Robust numeric parsing (imported as text/character)
parse_num <- function(x) {
  x_chr <- trimws(as.character(x))
  x_chr[x_chr == ""] <- NA_character_
  suppressWarnings(readr::parse_number(x_chr, na = NA_STRINGS, locale = readr::locale(decimal_mark = ".")))
}

parse_int <- function(x) {
  out <- parse_num(x)
  suppressWarnings(as.integer(out))
}

# Robust datetime parsing (imported as text/character)
parse_dt <- function(x, orders = c("Ymd HMS", "Ymd HM", "Ymd", "mdY HMS", "mdY HM", "mdY", "dmY HMS", "dmY HM", "dmY")) {
  x_chr <- trimws(as.character(x))
  x_chr[x_chr == ""] <- NA_character_
  suppressWarnings(lubridate::parse_date_time(x_chr, orders = orders, tz = "UTC"))
}

qc_fail_if_too_many_na <- function(x_raw, x_parsed, label, max_prop_na = 0.05) {
  # Only consider rows where raw was non-missing
  raw_nonmiss <- !is.na(trimws(as.character(x_raw))) & trimws(as.character(x_raw)) != ""
  if (!any(raw_nonmiss)) return(invisible(TRUE))
  
  bad <- raw_nonmiss & is.na(x_parsed)
  prop_bad <- sum(bad) / sum(raw_nonmiss)
  
  if (is.finite(prop_bad) && prop_bad > max_prop_na) {
    stop(
      sprintf(
        "QC FAIL [%s]: %.1f%% of non-missing values failed to parse (>%0.1f%%).",
        label, 100 * prop_bad, 100 * max_prop_na
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Parse heterogeneous date inputs while retaining an explicit precision label.
# (We care about stop dates; NA stop implies “still running”.)
parse_partial_date <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  
  prec <- case_when(
    is.na(x) ~ NA_character_,
    str_detect(x, "^[0-9]{4}$") ~ "year",
    str_detect(x, "^[A-Za-z]{3}[-/][0-9]{2,4}$") ~ "month",
    TRUE ~ "day"
  )
  
  dt <- rep(as.Date(NA), length(x))
  
  i_day <- which(prec == "day")
  if (length(i_day)) {
    dt[i_day] <- suppressWarnings(dmy(x[i_day]))
    j <- i_day[is.na(dt[i_day])]
    if (length(j)) dt[j] <- suppressWarnings(ymd(x[j]))
    j <- i_day[is.na(dt[i_day])]
    if (length(j)) dt[j] <- suppressWarnings(mdy(x[j]))
  }
  
  i_mo <- which(prec == "month")
  if (length(i_mo)) {
    tmp <- suppressWarnings(parse_date_time(x[i_mo], orders = c("b-y", "b-Y", "b/y", "b/Y"), tz = "UTC"))
    dt[i_mo] <- as.Date(floor_date(tmp, "month"))
  }
  
  i_yr <- which(prec == "year")
  if (length(i_yr)) {
    dt[i_yr] <- as.Date(paste0(x[i_yr], "-01-01"))
  }
  
  prec[!is.na(prec) & is.na(dt)] <- "unparsed"
  tibble(date = dt, precision = prec)
}

# ----------------------------
# MASTER (xlsx): Tab 1 conmed slots (legacy + minimal contribution)
# ----------------------------
# Slot structure is fixed: ID + 16 (name, category) pairs.
static_names_medblock <- c(
  "id",
  as.vector(rbind(
    paste0("med_name_", 1:16),
    paste0("med_category_", 1:16)
  ))
)

conmed_slots <- read_block_xlsx(
  SOURCES$master$file, sheet = 1, range = SOURCES$master$tab1$conmed_range,
  col_types = XLSX_COL_TYPES_DEFAULT
)

stopifnot(ncol(conmed_slots) == length(static_names_medblock))
names(conmed_slots) <- static_names_medblock

conmed_slots <- conmed_slots %>%
  mutate(id = coerce_id(id)) %>%
  truncate_at_first_blank_id("id")

# Legacy output for older downstream scripts
saveRDS(conmed_slots, OUT_RDS_LEGACY_MEDBLOCK)
message("Wrote legacy meds slots: ", OUT_RDS_LEGACY_MEDBLOCK)

# Convert master slots to the canonical “episode-like” schema (with missing fields as NA).
conmed_from_master <- conmed_slots %>%
  pivot_longer(
    cols = -id,
    names_to = c(".value", "slot"),
    names_pattern = "^(med_name|med_category)_(\\d+)$"
  ) %>%
  mutate(
    slot = as.integer(slot),
    med_name = as.character(med_name),
    med_category = as.character(med_category)
  ) %>%
  filter(!is.na(med_name) & str_squish(med_name) != "") %>%
  transmute(
    id,
    slot = NA_integer_,  # keep NA to reflect “slots source, not export slot”
    med_name,
    med_name_norm = med_name_key(med_name),
    med_category,
    dose = NA_real_,
    unit = NA_real_,
    freq = NA_real_,
    route = NA_real_,
    start_raw = NA_character_,
    stop_raw  = NA_character_,
    indication = NA_character_,
    ae = NA_real_,
    question = NA_real_,
    start_date = as.Date(NA),
    start_precision = NA_character_,
    stop_date  = as.Date(NA),
    stop_precision = NA_character_,
    source = "master_slots"
  )

# ----------------------------
# MASTER (xlsx): Tab 1 psyc_history
# ----------------------------
psyc_history <- read_block_xlsx(
  SOURCES$master$file, sheet = 1, range = SOURCES$master$tab1$psyc_range,
  col_types = XLSX_COL_TYPES_DEFAULT
) %>%
  ensure_id() %>%
  select(id, any_of(c(
    "primary_dx",
    "age_onset",
    "episode_length",
    "previous_episodes",
    "comorbid_dx"
  )))

# ----------------------------
# MASTER (xlsx): Tab 2 mini_fl
# ----------------------------
mini_fl <- read_block_xlsx(
  SOURCES$master$file, sheet = 2, range = SOURCES$master$tab2$mini_range,
  col_types = XLSX_COL_TYPES_DEFAULT
) %>%
  ensure_id()

# ----------------------------
# MASTER (xlsx): Tab 3 measures (wide)
# ----------------------------
tab3_wide <- read_block_xlsx(
  SOURCES$master$file, sheet = 3, range = SOURCES$master$tab3$wide_range,
  col_types = XLSX_COL_TYPES_DEFAULT
) %>%
  janitor::clean_names()

names(tab3_wide)[1] <- "id"
tab3_wide <- tab3_wide %>%
  mutate(id = coerce_id(id)) %>%
  truncate_at_first_blank_id("id")

tab3_id <- tab3_wide %>% select(id)

# Helper to coerce selected score columns to numeric safely
coerce_score_cols <- function(df, cols) {
  df %>%
    mutate(across(all_of(cols), ~ parse_num(.x)))
}

# HRSD17: O,P,T -> indices 2,3,7
hrsd17 <- bind_cols(tab3_id, tab3_wide[, c(2, 3, 7), drop = FALSE]) %>%
  janitor::clean_names()
if (ncol(hrsd17) == 4) names(hrsd17) <- c("id", "hrsd17_baseline", "hrsd17_w4", "hrsd17_w6")
hrsd17 <- coerce_score_cols(hrsd17, setdiff(names(hrsd17), "id"))

# HRSD17 (no sleep): Z,AA,AE -> indices 13,14,18
hrsd17_no_sleep <- bind_cols(tab3_id, tab3_wide[, c(13, 14, 18), drop = FALSE]) %>%
  janitor::clean_names()
if (ncol(hrsd17_no_sleep) == 4) {
  names(hrsd17_no_sleep) <- c("id", "hrsd17_no_sleep_baseline", "hrsd17_no_sleep_w4", "hrsd17_no_sleep_w6")
}
hrsd17_no_sleep <- coerce_score_cols(hrsd17_no_sleep, setdiff(names(hrsd17_no_sleep), "id"))

# LSEQ raw: AJ,AM,AS,AV,AZ,BF,BO,BU,CD,CJ,CS,CY -> fixed indices below
lseq_wide <- bind_cols(tab3_id, tab3_wide[, c(23, 26, 32, 35, 39, 45, 54, 60, 69, 75, 84, 90), drop = FALSE]) %>%
  janitor::clean_names()

lseq_names <- c(
  "id",
  "lseq_gts_baseline", "lseq_qos_baseline", "lseq_afs_baseline", "lseq_bfw_baseline",
  "lseq_gts_w4",       "lseq_qos_w4",       "lseq_afs_w4",       "lseq_bfw_w4",
  "lseq_gts_w6",       "lseq_qos_w6",       "lseq_afs_w6",       "lseq_bfw_w6"
)
if (ncol(lseq_wide) == length(lseq_names)) names(lseq_wide) <- lseq_names
lseq_wide <- coerce_score_cols(lseq_wide, setdiff(names(lseq_wide), "id"))

# BAI: DK,DL,DP -> indices 102,103,107 (as in your existing code)
bai <- bind_cols(tab3_id, tab3_wide[, c(102, 103, 107), drop = FALSE]) %>%
  janitor::clean_names()
if (ncol(bai) == 4) names(bai) <- c("id", "bai_baseline", "bai_w4", "bai_w6")
bai <- coerce_score_cols(bai, setdiff(names(bai), "id"))

# ----------------------------
# CONMED Full (csv) -> canonical episodes (wide repeating groups -> tidy)
# ----------------------------
conmed_full_src <- read_csv_file(SOURCES$conmed_full$file) %>%
  ensure_id()

# Export naming is inconsistent across slots; pick the first matching name column.
get_med_name_col <- function(i, nm) {
  candidates <- c(
    paste0("med", i, "con_name"),
    paste0("med_", i),
    paste0("med", i),
    paste0("med", i, "_name")
  )
  hit <- intersect(candidates, nm)
  if (length(hit) == 0) NA_character_ else hit[1]
}

nm <- names(conmed_full_src)
slots <- 1:33

conmed_full_tidy <- purrr::map_dfr(slots, function(i) {
  name_col <- get_med_name_col(i, nm)
  
  dose_col  <- paste0("med", i, "con_dose")
  unit_col  <- paste0("med", i, "con_unit")
  freq_col  <- paste0("med", i, "con_freq")
  route_col <- paste0("med", i, "con_route")
  start_col <- paste0("med", i, "con_start")
  stop_col  <- paste0("med", i, "con_stop")
  ind_col   <- paste0("med", i, "con_indication")
  q_col     <- paste0("question_med", i, "con")
  
  # AE varies across exports
  ae_candidates <- c(paste0("med", i, "con_ae"), paste0("med_", i, "_ae_yesno"))
  ae_col <- intersect(ae_candidates, nm)
  ae_col <- if (length(ae_col) == 0) NA_character_ else ae_col[1]
  
  if (is.na(name_col)) return(tibble())
  
  conmed_full_src %>%
    transmute(
      id,
      slot = i,
      med_name = as.character(.data[[name_col]]),
      dose     = if (dose_col %in% nm) parse_num(.data[[dose_col]]) else NA_real_,
      unit     = if (unit_col %in% nm) parse_num(.data[[unit_col]]) else NA_real_,
      freq     = if (freq_col %in% nm) parse_num(.data[[freq_col]]) else NA_real_,
      route    = if (route_col %in% nm) parse_num(.data[[route_col]]) else NA_real_,
      start_raw = if (start_col %in% nm) as.character(.data[[start_col]]) else NA_character_,
      stop_raw  = if (stop_col  %in% nm) as.character(.data[[stop_col]])  else NA_character_,
      indication = if (ind_col %in% nm) as.character(.data[[ind_col]]) else NA_character_,
      question   = if (q_col %in% nm) parse_num(.data[[q_col]]) else NA_real_,
      ae         = if (!is.na(ae_col)) parse_num(.data[[ae_col]]) else NA_real_,
      source     = "conmed_full"
    )
})

# Clean + parse dates (keep raw fields as audit trail)
conmed_full_tidy <- conmed_full_tidy %>%
  mutate(
    med_name = str_squish(med_name),
    med_name_norm = med_name_key(med_name)
  ) %>%
  filter(!is.na(med_name_norm) & med_name_norm != "")

start_parsed <- parse_partial_date(conmed_full_tidy$start_raw)
stop_parsed  <- parse_partial_date(conmed_full_tidy$stop_raw)

conmed_full <- conmed_full_tidy %>%
  mutate(
    start_date = start_parsed$date,
    start_precision = start_parsed$precision,
    stop_date  = stop_parsed$date,
    stop_precision = stop_parsed$precision
  )

# ----------------------------
# Combine master slots + full export into ONE canonical conmed_episodes
# ----------------------------
# Priority: the full export overrides master slots on (id, med_name_norm).
conmed_episodes <- bind_rows(
  conmed_full %>% mutate(priority = 1L),
  conmed_from_master %>% mutate(priority = 2L)
) %>%
  arrange(id, med_name_norm, priority) %>%
  group_by(id, med_name_norm) %>%
  slice(1) %>%
  ungroup() %>%
  select(-priority)

# ----------------------------
# Missed TX log (csv): keep only selected columns
# ----------------------------
missed_tx_log <- read_csv_file(SOURCES$missed_tx_log$file) %>%
  ensure_id() %>%
  janitor::clean_names() %>%
  select(
    id,
    starts_with("treatment_sch"),
    starts_with("days_missed"),
    starts_with("reason_"),
    starts_with("date_received"),
    any_of(c("tx_days_received", "tx_days_missed"))
  )

# If any of these should be numeric later, cast them downstream where used.
# (Keeping ingestion minimal and consistent with “contract” design.)

# ----------------------------
# TX log (csv): atomic identifiers + keep most source columns
# ----------------------------
tx_log <- read_csv_file(SOURCES$tx_log$file) %>%
  ensure_id() %>%
  janitor::clean_names()

stopifnot(all(c("txlog_datetime", "redcap_event_name") %in% names(tx_log)))

# Explicit casting for columns used in logic
tx_log <- tx_log %>%
  mutate(
    txlog_datetime_raw = txlog_datetime,
    txlog_datetime = parse_dt(txlog_datetime)
  )

# QC: if txlog_datetime is present but fails to parse too often, stop
qc_fail_if_too_many_na(tx_log$txlog_datetime_raw, tx_log$txlog_datetime, label = "tx_log$txlog_datetime", max_prop_na = 0.02)

tx_log <- tx_log %>%
  filter(!is.na(txlog_datetime)) %>%                 # drop empty/unparsed log rows
  select(-any_of(DROP_TX_LOG_COLS)) %>%              # drop known junk cols
  mutate(
    # ensure repeat instance is integer-ish when present (REDCap)
    redcap_repeat_instance = if ("redcap_repeat_instance" %in% names(.)) parse_int(redcap_repeat_instance) else NA_integer_,
    
    # strip _arm_1 suffix (arm is always 1)
    event_stem = str_remove(redcap_event_name, "_arm_\\d+$"),
    
    phase = case_when(
      event_stem == "screening" ~ "screening",
      event_stem == "baseline"  ~ "baseline",
      # acute treatment sessions: tx_day_# and tx_day_#_addition
      str_detect(event_stem, "^tx_day_\\d+(_addition)?$") ~ "treatment",
      str_detect(event_stem, "^week_\\d+_assessments$") ~ "assessments",
      event_stem %in% c("maintenance_tx_con", "maintenance__asses", "maintenance__addit") ~ "maintenance",
      event_stem == "acute_tx_continuat" ~ "acute_followup",
      event_stem == "discontinuationcom" ~ "discontinuation",
      event_stem == "additional_logs" ~ "logs",
      TRUE ~ "other"
    ),
    
    # acute session number from tx_day_#
    tx_session_acute = if_else(
      phase == "treatment",
      suppressWarnings(as.integer(str_match(event_stem, "^tx_day_(\\d+)")[, 2])),
      NA_integer_
    ),
    
    # maintenance repeat index (used only to append sessions after acute)
    repeat_idx = if_else(
      phase == "maintenance",
      redcap_repeat_instance,
      NA_integer_
    )
  ) %>%
  group_by(id) %>%
  mutate(
    # for each participant, count maintenance sessions after max acute tx_session
    max_acute_session = suppressWarnings(max(tx_session_acute, na.rm = TRUE)),
    max_acute_session = if_else(is.finite(max_acute_session), max_acute_session, NA_integer_),
    
    # if repeat instance missing, derive stable order by datetime
    repeat_idx = if_else(
      phase == "maintenance" & is.na(repeat_idx),
      dense_rank(if_else(phase == "maintenance", txlog_datetime, as.POSIXct(NA, tz = "UTC"))),
      repeat_idx
    ),
    
    tx_session = case_when(
      phase == "treatment" ~ tx_session_acute,
      phase == "maintenance" & !is.na(max_acute_session) ~ max_acute_session + repeat_idx,
      TRUE ~ NA_integer_
    )
  ) %>%
  ungroup() %>%
  select(
    id,
    phase, tx_session,
    everything(),
    -any_of(c(
      "redcap_event_name",
      "event_stem", "tx_session_acute", "repeat_idx", "max_acute_session"
    ))
  )

# ----------------------------
# Save artifact
# ----------------------------
artifact0 <- list(
  meta = list(
    created_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    NA_STRINGS = NA_STRINGS,
    import_policy = list(
      xlsx_col_types_default = XLSX_COL_TYPES_DEFAULT,
      csv_col_types_default  = "all_character_then_cast"
    )
  ),
  sources = SOURCES,
  legacy = list(
    conmed_slots = conmed_slots
  ),
  tables = list(
    conmed_episodes = conmed_episodes,
    psyc_history = psyc_history,
    mini_fl = mini_fl,
    hrsd17 = hrsd17,
    hrsd17_no_sleep = hrsd17_no_sleep,
    lseq_wide = lseq_wide,
    bai = bai,
    missed_tx_log = missed_tx_log,
    tx_log = tx_log
  ),
  qc = list(
    n_id_master_conmed_slots = n_distinct(conmed_slots$id),
    n_id_conmed_episodes = n_distinct(conmed_episodes$id),
    n_rows_conmed_episodes = nrow(conmed_episodes),
    n_id_missed_tx_log = n_distinct(missed_tx_log$id),
    n_rows_tx_log = nrow(tx_log),
    n_id_tx_log = n_distinct(tx_log$id),
    txlog_datetime_parse_na = sum(!is.na(tx_log$txlog_datetime_raw) & trimws(tx_log$txlog_datetime_raw) != "" & is.na(tx_log$txlog_datetime))
  )
)

saveRDS(artifact0, OUT_RDS_TABLES)
message("Wrote organized tables: ", OUT_RDS_TABLES)
message(
  "QC: ",
  "conmed_slots IDs=", artifact0$qc$n_id_master_conmed_slots, " | ",
  "conmed_episodes IDs=", artifact0$qc$n_id_conmed_episodes, " | ",
  "conmed_episodes rows=", artifact0$qc$n_rows_conmed_episodes, " | ",
  "missed_tx_log IDs=", artifact0$qc$n_id_missed_tx_log,
  " | tx_log IDs=", artifact0$qc$n_id_tx_log,
  " | tx_log rows=", artifact0$qc$n_rows_tx_log,
  " | txlog_datetime parse NA=", artifact0$qc$txlog_datetime_parse_na
)