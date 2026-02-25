# sort_drug_dictionary.R
# Sort drug_dictionary.csv by category, then preferred (both alphabetical), and overwrite to disk.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})

IN_CSV  <- "input_data/drug_dictionary.csv"
OUT_CSV <- "input_data/drug_dictionary.csv"  # overwrite; change if you want a new file

dict <- read_csv(IN_CSV, show_col_types = FALSE) %>%
  mutate(
    concept_id = as.character(concept_id),
    preferred  = str_squish(str_to_lower(as.character(preferred))),
    category   = str_squish(str_to_upper(as.character(category))),
    synonyms   = if_else(is.na(synonyms), NA_character_, str_squish(str_to_lower(as.character(synonyms))))
  ) %>%
  arrange(category, preferred)

write_csv(dict, OUT_CSV, na = "")
message("Wrote sorted dictionary: ", OUT_CSV)
