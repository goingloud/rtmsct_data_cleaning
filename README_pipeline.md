---
editor_options: 
  markdown: 
    wrap: 72
---

# Data cleaning & classification pipeline (R) — Internal README

## What this project does

This repo is a **linear, script-based data pipeline** that converts a
set of clinical research exports into a small number of **canonical
intermediate tables**, then derives a few higher-level outputs:

- **Medication categorization** (free-text → coarse categories) + QC
  artifacts
- **Per-participant medication category matrix** (0/1 “any medication in
  category”)
- **Psychiatric diagnosis tables** derived from MINI + clinician primary
  labels
- **Acute treatment outcome classification** based on HRSD-17 at
  baseline/week4/week6
- **MRIQC QC decisions** (run-level and subject-level)
  from MRIQC group TSV metrics

The overall philosophy is:

- Do ingestion + standardization **once** (in `0-clean_data.R`)
- Keep downstream scripts focused on **one job each**
- Persist outputs as **versioned artifacts** in `intermediary_data/` so
  later scripts don’t re-read raw files

------------------------------------------------------------------------

## Folder layout (conceptual)

- `input_data/` — raw exports + local drug dictionary
  (`drug_dictionary.csv`) + MRIQC group TSV
- `intermediary_data/` — pipeline artifacts (`ARTIFACT_0…`,
  `ARTIFACT_1…`, etc.)
- `output_tables/` — human-facing XLSX outputs per step
- `output_figures/` — (reserved; not central in these scripts)

------------------------------------------------------------------------

## Pipeline at a glance

~~~text
RAW EXPORTS (Excel/CSV) + drug_dictionary.csv + MRIQC
        |
        +-----------------------------------------------------------+
        v                                                           v
0-clean_data.R                                                      5-mriqc_qc_decisions.R
  -> ARTIFACT_0 (canonical tables)                                    -> ARTIFACT_5
        |                                                             -> OUTPUT_5.xlsx
        |        
        +-----------------------------+-----------------------------+
        |                             |                             |
        v                             v                             v
1-cat_drugs.R                      3-psyc_dx.R                 4-response_classification.R
  -> ARTIFACT_1                      -> ARTIFACT_3               -> ARTIFACT_4
  -> OUTPUT_1.xlsx                   -> OUTPUT_3.xlsx            -> OUTPUT_4.xlsx
        |
        v
2-conmed_summary.R
  -> ARTIFACT_2
  -> OUTPUT_2.xlsx

~~~

**Key idea:** `ARTIFACT_0` is the **only** place raw exports are
ingested. Everything else reads artifacts.

------------------------------------------------------------------------

## Artifacts (what gets saved between steps)

### ARTIFACT_0 — `ARTIFACT_0-clean_tables.rds`

**Role:** Canonical cleaned inputs. This is the “single source of truth”
for downstream scripts.

Downstream scripts depend on these **canonical tables**, not the raw
files.

### ARTIFACT_1 — `ARTIFACT_1-cat_drugs_tables.rds`

Contains categorized medication episodes (including overwrite logic) +
supporting QC tables and a per-participant “first acute treatment date”
table used for “past” determination.

### ARTIFACT_2 — `ARTIFACT_2-conmed_summary.rds`

A participant × medication-category **0/1 matrix** (“any active
medication in category”).

### ARTIFACT_3 — `ARTIFACT_3-psyc_dx.rds`

Primary diagnosis table + mood feature flags, comorbidity tables (long &
wide), suicidality table, and prevalence summaries.

### ARTIFACT_4 — `ARTIFACT_4-response_classification.rds`

Acute outcome status derived from HRSD-17 plus multi-scale change-metric
summaries (HRSD17, HRSD17_no_sleep, LSEQ, BAI).

### ARTIFACT_5 — `ARTIFACT_5-mriqc_qc_decisions.rds`

MRIQC-derived QC decisions (no classifier): oriented z-scores (`z_worse`)
per metric, run-level decisions, subject-level decisions, plus Excel
ready tables and QC summaries.

------------------------------------------------------------------------

# Script-by-script documentation

## `0-clean_data.R` — ingestion & standardization entrypoint

### Purpose

Creates the **canonical cleaned dataset** used across the entire
project. It ingests the raw workbook/exports and outputs a single
artifact with standardized tables.

### What it produces (conceptually)

A stable set of cleaned tables, including:

- **Medication episodes** (merged from two sources into a common schema)
- **Treatment log tables**, including derived session identifiers
- **Scale score tables** (HRSD-17, etc.) in predictable baseline/week
  columns
- **MINI block table** (already name-cleaned for downstream processing)
- A small amount of metadata/provenance and QC counts

### Key “contract” decisions (what downstream scripts can assume)

- **IDs are standardized** (character, trimmed; Excel blocks truncated
  cleanly)
- **Column names are standardized** (snake_case via
  `janitor::clean_names()`)
- **Medication records are merged** across sources using a simple
  normalized `id` key
- **Partial dates are parsed with explicit precision labels**
  (year/month/day/unparsed)
- **Treatment log events are decoded once** into atomic fields (e.g.,
  phase/session indices)

### How it fits into the rest

Everything else starts by reading `ARTIFACT_0` and using
`artifact0$tables$…`.

------------------------------------------------------------------------

## `1-cat_drugs.R` — medication categorization (dictionary-driven) + QC

### Purpose

Takes medication free-text (from `ARTIFACT_0`) and categorizes each
medication episode into a **coarse medication class** using a local
dictionary (`drug_dictionary.csv`). Produces both categorized tables and
QC outputs.

### Inputs (conceptual)

- Canonical medication episodes table from `ARTIFACT_0`
- Treatment log (used to determine first acute treatment date)
- Local dictionary with:
  - concept ID
  - preferred term
  - category label
  - synonyms (pipe-delimited)

### Categorization logic (high-level)

Per medication episode, the script applies a **rule cascade**:

1. **PAST by timing**: medication stopped before first acute treatment
   date
2. **PAST by marker**: “(past)” in the medication name
3. **Exact dictionary match**: phrase containment match on normalized
   tokens
4. **Guarded fuzzy match**: only attempted if text is sufficiently long
   and tokens are not too short; maximum relative distance capped
5. Otherwise: **FAIL** (unless the med name is missing)

### Outputs (conceptual)

- Categorized medication tables (overwrite + no-overwrite variants)
- Supporting QC tables (match reasons, failures, diffs)
- XLSX export + RDS artifact

### How it fits into the rest

`2-conmed_summary.R` assumes `1-cat_drugs.R` has already run and uses the
overwrite categorization.

------------------------------------------------------------------------

## `2-conmed_summary.R` — per-participant medication category matrix

### Purpose

Builds a participant-level **0/1 matrix** indicating whether a
participant has **any active medication** in each medication category.

### Key behaviors (conceptual)

- Uses the categorized meds from `ARTIFACT_1`
- Excludes `PAST`, `FAIL`, missing/blank categories
- Collapses multiple episodes/slots per category using **“any” → 1**
- Produces both a wide matrix and audit tables of exclusions

### Outputs (conceptual)

- Wide matrix suitable for modeling/covariates (participant × category)
- Companion QC summaries (excluded reasons, counts)
- XLSX export + RDS artifact

------------------------------------------------------------------------

## `3-psyc_dx.R` — diagnosis tables from MINI + clinician primary label

### Purpose

Transforms MINI interview block data into three main diagnosis products:

A) **Primary diagnosis** (authoritative clinician label) + mood feature
flags  
B) **Current comorbidities** (non-mood, current-only) in long and wide
forms  
C) **Prevalence summaries**, including suicidality handled as its own
track

### Inputs (conceptual)

- MINI block table from `ARTIFACT_0` (expected to already have clean
  names)

### Outputs (conceptual)

- Primary diagnosis table + mood feature flags
- Suicidality tables + prevalence summaries
- Comorbidity tables (long + wide) + prevalence summaries
- XLSX export + RDS artifact

------------------------------------------------------------------------

## `4-response_classification.R` — acute outcome classification from HRSD-17

### Purpose

Classifies participant outcome during acute treatment using **HRSD-17**
measured at baseline, week 4, and week 6. Produces participant-level
status labels plus change-metric summaries for reporting/modeling.

### Status definitions (HRSD-17)

When a score is present at a given timepoint:

- **REMISSION**: HRSD-17 ≤ 7
- **RESPONSE**: ≥ 50% reduction from baseline
- **NON_RESPONSE**: otherwise
- **MISSING_OUTCOME**: score missing

### Protocol logic

- Week-4 remitters do not proceed to week 6 (maintenance instead).
- If week 4 is remission and week 6 is missing, week 6 is labeled
  `EARLY_REMISSION_W4` (expected missingness).

### Final status rule

- If week 4 remission → final = remission (final week = 4)
- Else if week 6 available → final = week 6 status (final week = 6)
- Else → final = week 4 status (final week = 4)
- If week 4 missing but week 6 present → final uses week 6

### Change metrics computed

For week 4, week 6, and the protocol-defined “final” endpoint:

- `change = followup − baseline`
  - HRSD/BAI: negative = improvement (lower is better)
  - LSEQ: positive = improvement (higher is better)
- `pct_change = (followup − baseline) / baseline` (baseline = 0 → `NA`)
- `log_change = log((followup + 0.01) / (baseline + 0.01))`

### Outputs (conceptual)

- Participant-level classification table (wk4/wk6/final) with QC flags
- Baseline score summaries (n, mean, sd, 95% CI) by `scale × measure`
- Change-metric summaries at W4/W6/Final (n, mean, sd, 95% CI) by
  `scale × measure × metric`
- XLSX export for human review + RDS artifact

### How it fits into the rest

Derives the acute outcome variables used for cohort description and
downstream modeling. Reads from `ARTIFACT_0` and writes `ARTIFACT_4` plus
`OUTPUT_4.xlsx`.

------------------------------------------------------------------------

## `5-mriqc_qc_decisions.R` — MRIQC QC decisions

### Purpose

Uses MRIQC metrics to produce deterministic QC decisions
at the run level and subject level, plus human-readable exports.

### Decision rules

- All metrics are oriented so that **higher = worse** (`z_worse`) by
  flipping “lower = worse” metrics.
- A “bad” metric is `z_worse ≥ Z_CUT`; “extreme” is `z_worse ≥ Z_EXTREME`.
- Run decision:
  - REVIEW if insufficient metrics (`n_metrics < MIN_METRICS`)
  - FAIL if any extreme or `n_bad ≥ N_BAD_FAIL`
  - REVIEW if not FAIL and `n_bad ≥ N_BAD_REVIEW`
  - PASS otherwise
- Subject decision (2-run logic):
  - FAIL if both runs FAIL
  - SINGLE if one FAIL and one PASS
  - PASS if both PASS
  - REVIEW otherwise (any REVIEW involvement, missingness, etc.)

### Outputs (conceptual)

- Subject dashboard table (subject-level decision + compact run summary)
- Run metrics table (raw values + z-scores interleaved)
- Flagged run queue (FAIL/REVIEW only; minimal columns)
- QC summary tables (config, bad rates, metric direction metadata)
- XLSX export + RDS artifact

### How it fits into the rest

This step is independent of `ARTIFACT_0` (programatically generated doesn't need cleaning); it reads an MRIQC group TSV
and writes `ARTIFACT_5` plus `OUTPUT_5.xlsx`.

------------------------------------------------------------------------

## `check_dict_vs_legend.R` — dictionary coverage check against a “big list”

### Purpose

A QC script that compares terms in `drug_dictionary.csv` (preferred +
synonyms) against a hard-coded “legend” list of known drugs per category.

It identifies dictionary concepts whose terms have **zero hits** in the
provided legend list after mechanical normalization.

### Typical use case

When curating or expanding the dictionary, this script helps answer:

- “Do my dictionary concepts correspond to anything in the curated
  legend list?”
- “Which concepts look like they might be out-of-scope, misspelled, or
  uncaptured by the legend?”

It prints a compact table suitable for inspection or manual export.