# check_dict_vs_legend.R
# Reads drug_dictionary.csv and returns dictionary terms (preferred + synonyms)
# that do NOT appear in the provided “big list” by category.
#
# Notes:
# - Matching is case-insensitive and “mechanically” normalized (lowercase, strip punctuation -> spaces).
# - For combo drugs, use the exact text you included (e.g., "budesonide/formoterol").
# - Output = data frames you can print / write to csv.

suppressPackageStartupMessages({
  library(tidyverse)
  library(readr)
  library(stringr)
})

DICT_CSV <- "input_data/drug_dictionary.csv"  # change if needed

# ----------------------------
# Mechanical normalization (no semantic guessing)
# ----------------------------
norm <- function(x) {
  x %>%
    as.character() %>%
    str_to_lower() %>%
    str_replace_all("\\(.*?\\)", " ") %>%      # drop parenthetical notes like "(topical)"
    str_replace_all("[^a-z0-9/]+", " ") %>%    # keep "/" for combos; everything else -> space
    str_squish()
}

split_synonyms <- function(x) {
  if (is.na(x) || !nzchar(x)) return(character(0))
  str_split(x, "\\|", simplify = FALSE)[[1]] %>% str_squish()
}

# ----------------------------
# HARD-CODED "BIG LIST" (as provided)
# ----------------------------
legend <- list(
  SSRI = c("Citalopram","Escitalopram","Fluoxetine","Fluvoxamine","Paroxetine","Sertraline","Vilazodone"),
  SNRI = c("Desvenlafaxine","Duloxetine","Venlafaxine","Levomilnacipran"),
  TCA  = c("Amitriptyline","Clomipramine","Nortriptyline"),
  MAOI = c("Moclobemide","Tranylcypromine"),
  ATYP = c("Aripiprazole","Asenapine","Brexpiprazole","Bupropion","Cariprazine","Clozapine","Lurasidone",
           "Mirtazapine","Olanzapine","Quetiapine","Vortioxetine"),
  EPI  = c("Divalproex","Gabapentin","Lamotrigine","Pregabalin","Topiramate"),
  BEN  = c("Alprazolam","Clonazepam","Diazepam","Lorazepam"),
  NON  = c("Zolpidem","Zopiclone","Eszopiclone"),
  STIM = c("Amphetamine/Dextroamphetamine","Dexmethylphenidate","Dextroamphetamine","Lisdexamfetamine",
           "Methylphenidate","Modafinil"),
  LI   = c("Lithium"),
  OTH  = c(
    "Acetaminophen","Acetylsalicylic Acid","Adapalene-Benzoyl Peroxide","Allopurinol","Atorvastatin",
    "Amlodipine","Albuterol","Allergen Innumotherapy","Amoxicillin","Aspirin","Atenolol","Budesonide",
    "Budesonide/Formoterol","Bilastine","Bimatoprost","Bismuth Subsalicylate","Bisoprolol","Brinzolamide",
    "Buspirone","Buprenorphine","Calcitriol","Candesartan/Hydrochlorothiazide","Cetirizine",
    "Clobetasol Propionate","Codeine Contin","Colchicine","Colestipol","Cholestyramine",
    "Ciprofloxacin/Dexamethasone","Contraceptive agents","Cyclosporine","Dapsone","Dexlansoprazole",
    "Dimenhydrinate","Dorzolamide","Doxazosin","Empagliflozin","Emtricitabine/Tenofovir","Esomeprazole",
    "Estradiol","Finasteride","Fluticasone","Fluticasone Furoate","Fluticasone Propionate","Furosemide",
    "Glizlazide","Guanfacine","Hormonal IUDs","Hydrochlorothiazide","Hydroxyzine","Ibuprofen",
    "Indomethacin","Irbesartan","Isotretinoin","Ketorolac","Lemborexant","Leuprolide","Levofloxacin",
    "Levothyroxine","Linaclotide","Liothyronine","Liraglutide","Loratadine",
    "Mesalazine (Mesalamine)","Metformin","Methadone","Methocarbamol","Minoxidil","Mometasone","Morphine",
    "Naltrexone","Naproxen","Nitrofurantoin","Nitroglycerin",
    "Norethindrone Acetate-Ethinyl Estradiol","Oxycodone","Pantoprazole","Pimecrolimus","Prednisone",
    "Propranolol","Penicillin","Perindopril","Prazosin","Progesterone","Pindolol","Rabeprazole","Ramipril",
    "Risedronate","Rivaroxaban","Rizatriptan","Rosuvastatin","Salbutamol","Semaglutide","Sildenafil",
    "Solriam Mirtazapineol","Spironolactone","Tacrolimus","Tadalafil","Tamsulosin","Telmisartan",
    "Testosterone Enanthate","Tramadol","Trandolapril","Trazodone","Tretinoin (topical)","Tryptophan",
    "Valacyclovir","Valsartan","Warfarin","Zolmitriptan"
  ),
  SUP = c(
    "Vitamin C","D","E","B","Black Cumin Seed Oil","Calcium","Chlorophyll","Chondroitin Sulfate",
    "Coenzyme Q10","Collagen","Cranberry Capsules","Garlic Capsules","Ginseng/Eleutherococcus",
    "Glucosamine Sulfate","Gotukola","Iron","Laxatives","L-lysine","Magnesium","Melatonin","Multivitamins",
    "Omega-3/Fish oils","Probiotics","Turmeric","Yue Ju Wan","Zinc","5-HTP"
  ),
  KET = c("Esketamine","Ketamine"),
  CAN = c("Cannabis (prescription)","Cannabidiol (prescription)","Nabilone (synthetic Δ9-THC/cannabinoid)")
)

legend_tbl <- imap_dfr(legend, ~ tibble(category = .y, legend_term = .x)) %>%
  mutate(legend_norm = norm(legend_term)) %>%
  distinct(category, legend_norm)

legend_set <- unique(legend_tbl$legend_norm)

# ----------------------------
# Load dictionary and explode preferred + synonyms
# ----------------------------
dict <- read_csv(DICT_CSV, show_col_types = FALSE) %>%
  transmute(
    concept_id = as.character(concept_id),
    preferred  = as.character(preferred),
    category   = as.character(category),
    synonyms   = as.character(synonyms)
  )

dict_terms <- dict %>%
  transmute(
    concept_id,
    dict_category = category,
    preferred_raw = preferred,
    term_raw = map2(preferred, synonyms, ~ unique(c(.x, split_synonyms(.y))))
  ) %>%
  unnest(term_raw) %>%
  mutate(
    term_raw = str_squish(term_raw),
    term_norm = norm(term_raw)
  ) %>%
  filter(!is.na(term_norm) & term_norm != "") %>%
  distinct(concept_id, dict_category, term_norm, .keep_all = TRUE)

# ----------------------------
# Identify dictionary terms NOT present in the big list
# ----------------------------
# dict_terms is the long table: one row per (concept_id, term_raw/term_norm)
# legend_set is your big-list set (already normalized to match term_norm)

concept_hit_tbl <- dict_terms %>%
  group_by(concept_id) %>%
  summarise(
    any_hit = any(term_norm %in% legend_set),
    .groups = "drop"
  )

missing_terms <- dict_terms %>%
  inner_join(concept_hit_tbl, by = "concept_id") %>%
  filter(!any_hit) %>%
  # pick ONE representative row per concept_id for printing:
  # prefer the preferred term if you have preferred_raw; otherwise just take first
  mutate(is_preferred = !is.na(preferred_raw) & term_raw == preferred_raw) %>%
  arrange(dict_category, concept_id, desc(is_preferred), preferred_raw, term_raw) %>%
  group_by(concept_id) %>%
  slice(1) %>%
  ungroup() %>%
  select(concept_id, dict_category, preferred_raw, term_raw, term_norm)

cat("\nConcepts (1 row per concept_id) with ZERO hits in the provided big list:\n")
print(missing_terms, n = Inf)


# Optional: also show which legend category a term would match if it existed
# (purely for review; not used for classification)
# missing_terms <- missing_terms %>% left_join(legend_tbl, by = character())

cat("\nDictionary terms NOT found in the provided big list:\n")
print(missing_terms, n = Inf)

# If you want to write to disk:
# write_csv(missing_terms, "dictionary_terms_missing_from_legend.csv")
