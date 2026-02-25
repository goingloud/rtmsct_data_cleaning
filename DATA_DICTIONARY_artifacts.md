# Data dictionary (high level) — ARTIFACT_0 through ARTIFACT_4

This document describes the **tables/objects stored in each pipeline artifact** at a high level: what each table represents, its typical “grain” (row meaning), what it’s used for, and where it comes from.

---

## ARTIFACT_0 — `ARTIFACT_0-clean_tables.rds`
**Role:** Canonical cleaned inputs. This is the “single source of truth” for downstream scripts.

### `tables$conmed_episodes`
- **What it is:** Unified medication episode table combining “master slots” + the detailed CONMED export.
- **Grain:** ~one row per **(participant × medication name key)**, with episode-ish fields (start/stop when available).
- **Keys:** `id` + normalized medication name key (e.g., `med_name_norm`).
- **Source:** Master workbook medication block + “CONMED Full Data” repeating-group export.
- **Used for:** Categorization (`ARTIFACT_1`), medication summaries, covariate construction.

### `tables$psyc_history`
- **What it is:** A compact psych-history table extracted from the master workbook.
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** Master workbook “psych history” block.
- **Used for:** Context / descriptive variables; not the MINI-derived diagnosis products (those come in `ARTIFACT_3`).

### `tables$mini_fl`
- **What it is:** MINI block extracted from the master workbook, with cleaned names.
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** Master workbook “UPDATED MINI” sheet/block.
- **Used for:** Diagnosis derivation (`ARTIFACT_3`).

### `tables$hrsd17`
- **What it is:** HRSD-17 scores in a wide format (baseline, week 4, week 6).
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** Master workbook wide measures sheet.
- **Used for:** Acute outcome classification (`ARTIFACT_4`).

### `tables$hrsd17_no_sleep`
- **What it is:** HRSD-17 variant excluding sleep items (wide format).
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** Master workbook wide measures sheet.
- **Used for:** Optional sensitivity/secondary outcome views.

### `tables$lseq_wide`
- **What it is:** LSEQ scores in wide format.
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** Master workbook wide measures sheet.
- **Used for:** Descriptive/sleep-related analyses.

### `tables$bai`
- **What it is:** BAI scores in wide format.
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** Master workbook wide measures sheet.
- **Used for:** Anxiety covariates/descriptives.

### `tables$missed_tx_log`
- **What it is:** Cleaned subset of the missed-treatment log export.
- **Grain:** one row per event entry (participant-log row).
- **Keys:** `id` + log-specific identifiers (date/time/row index depending on export).
- **Source:** “Missed Tx Log” CSV export.
- **Used for:** Adherence/missed-session summaries and QC.

### `tables$tx_log`
- **What it is:** Cleaned treatment log with derived atomic identifiers (e.g., phase/session indexing).
- **Grain:** one row per treatment-log entry.
- **Keys:** `id` + event identifiers (date/time/visit/session).
- **Source:** “Tx Log” CSV export.
- **Used for:** Identifying treatment phases, session counts, and (in `ARTIFACT_1`) determining first acute treatment date.

---

## ARTIFACT_1 — `ARTIFACT_1-cat_drugs_tables.rds`
**Role:** Medication categorization (dictionary-driven) + QC artifacts.

### `conmed_categorized_overwrite`
- **What it is:** Categorized medication table where the inferred category is applied to every row (overwriting any existing category), then overridden to PAST/FAIL based on timing/text rules and match failure.
- **Grain:** one row per medication episode record.
- **Keys:** `id` + medication identifier (name key / episode key).
- **Source:** `ARTIFACT_0$tables$conmed_episodes` + dictionary matching + “past” logic.
- **Used for:** Canonical categorization for downstream summaries (`ARTIFACT_2`).

### `conmed_categorized_no_overwrite`
- **What it is:** Same as above, but preserves any existing category assignments (inference fills only where empty).
- **Grain / Keys:** same as overwrite version.
- **Used for:** Conservative audit view; comparison against overwrite.

### `first_tx`
- **What it is:** The derived “first acute treatment date” per participant (used to label meds as PAST if stopped before acute treatment begins).
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** `ARTIFACT_0$tables$tx_log`.
- **Used for:** Past/current medication classification and interpretability.

### `qc_flags_tbl`
- **What it is:** Row-level QC flags indicating which medications were categorized how, and why (e.g., exact match, fuzzy match, past marker).
- **Grain:** typically one row per medication record (or per flagged event).
- **Used for:** Human review of categorization behavior and edge cases.

### `qc_flag_summary`
- **What it is:** Aggregated counts of QC flags/reasons.
- **Grain:** one row per QC category/reason bucket.
- **Used for:** Quick audit: exact vs fuzzy vs fail, etc.

### `diff_tbl`
- **What it is:** A comparison table capturing differences between overwrite vs no-overwrite categorizations (if any).
- **Grain:** one row per differing medication record.
- **Used for:** Ensuring overwrite logic is behaving as expected.

---

## ARTIFACT_2 — `ARTIFACT_2-conmed_summary.rds`
**Role:** Participant-level medication category covariates.

### `conmed_binary_mat`
- **What it is:** Wide binary matrix indicating whether each participant has **any active medication** in each category.
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** `ARTIFACT_1$conmed_categorized_overwrite` filtered to exclude PAST/FAIL/NA, then collapsed by “any”.
- **Used for:** Modeling covariates, descriptive group comparisons, simple prevalence-by-category.

### `category_prevalence`
- **What it is:** Category-level prevalence summary (counts / proportions of participants flagged 1 per category).
- **Grain:** one row per medication category.
- **Used for:** Quick cohort medication profile summaries.

### `qc_summary`
- **What it is:** High-level QC snapshot summarizing how many participants/rows were included and excluded through the construction process.
- **Grain:** a small summary table.
- **Used for:** Reporting context and sanity checks.

### `excluded_summary`
- **What it is:** Aggregated breakdown of excluded medication rows (e.g., excluded because PAST/FAIL/blank).
- **Grain:** one row per exclusion reason/category.
- **Used for:** Understanding what was filtered out and why.

### `excluded_rows_long`
- **What it is:** Row-level listing of excluded medication records (long form) for audit.
- **Grain:** one row per excluded medication record.
- **Used for:** Spot-checking specific participants or categories.

### `inputs`
- **What it is:** A lightweight record of key inputs/objects used to create the artifact.
- **Used for:** Provenance cues.

---

## ARTIFACT_3 — `ARTIFACT_3-psyc_dx.rds`
**Role:** Diagnosis derivation products from MINI + clinician-labeled primary diagnosis.

### `primary_dx_tbl`
- **What it is:** Participant-level “primary diagnosis” table (clinician label treated as authoritative), plus derived mood feature/specifier flags.
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** `ARTIFACT_0$tables$mini_fl` and associated MINI mood fields.
- **Used for:** Cohort characterization, stratification, covariates.

### `primary_dx_stats`
- **What it is:** Counts/proportions of primary diagnoses (and/or families).
- **Grain:** one row per diagnosis label/family.
- **Used for:** Reporting and descriptive summaries.

### `comorb_long`
- **What it is:** Current non-mood comorbidities in long form.
- **Grain:** one row per **(participant × comorbidity code)** where present/current.
- **Keys:** `id` + comorbidity code.
- **Source:** MINI current-diagnosis flags + mapping of dx codes to MINI columns.
- **Used for:** Flexible analyses and joins.

### `comorb_wide`
- **What it is:** Current comorbidities in wide binary form (0/1 indicators per diagnosis code).
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** Pivoted `comorb_long`.
- **Used for:** Modeling covariates / cohort profiles.

### `comorb_stats`
- **What it is:** Prevalence summary per comorbidity code.
- **Grain:** one row per comorbidity code.
- **Used for:** Reporting.

### `comorb_count_dist`
- **What it is:** Distribution of “number of comorbidities per participant”.
- **Grain:** one row per count value (or binned group).
- **Used for:** Describing comorbidity burden.

### `suicidality_tbl`
- **What it is:** Participant-level suicidality fields extracted from MINI (kept separate from dx comorbidity).
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** MINI suicidality columns.
- **Used for:** Risk covariates and descriptive reporting.

### `suicidality_stats`
- **What it is:** Summary prevalence/levels for suicidality metrics.
- **Grain:** one row per suicidality category/level.
- **Used for:** Reporting.

### `suicidality_severity_dist`
- **What it is:** Distribution table for suicidality severity.
- **Grain:** one row per severity level/value.
- **Used for:** Descriptive display.

### `qc_primary_compare`
- **What it is:** QC comparison table checking consistency between clinician primary labels and MINI-derived mood indicators.
- **Grain:** one row per participant (or per mismatch).
- **Used for:** Audit/sanity checking.

### `inputs`
- **What it is:** Lightweight provenance record for key inputs.
- **Used for:** Reproducibility cues.

---

## ARTIFACT_4 — `ARTIFACT_4-response_classification.rds`
**Role:** Acute treatment outcome classification from HRSD-17 (refactored).

### `resp_class`
- **What it is:** HRSD-based participant table used to define wk4/wk6/final outcome and QC flags.
- **Grain:** one row per participant.
- **Keys:** `id`.
- **Source:** `ARTIFACT_0$tables$hrsd17` (baseline/w4/w6).
- **Used for:** Primary outcome labels, status/QC summaries, and defining the “final” endpoint for other scales.

### `scale_long`
- **What it is:** Long-format scale table for all measures/scales with consistent columns (baseline/w4/w6 + final endpoint + metrics).
- **Grain:** one row per **(participant × scale × measure)**.
- **Keys:** `id` + `scale` + `measure`.
- **Source:** Wide tables in `ARTIFACT_0` (`hrsd17`, `hrsd17_no_sleep`, `lseq_wide`, `bai`) reshaped into a consistent long form, then joined to `resp_class` to add `final_week/final_status`.
- **Used for:** A single source for computing all change metrics and summaries across scales.

### `summary_baseline`
- **What it is:** Baseline score summaries (n, mean, sd, 95% CI) by measure.
- **Grain:** one row per **(scale × measure)**.
- **Source:** `scale_long$baseline`.
- **Used for:** Baseline context in the overall Excel tabs (shown once per measure).

### `summary_overall`
- **What it is:** Change-metric summaries at W4/W6/Final (n, mean, sd, 95% CI).
- **Grain:** one row per **(scale × measure × timepoint × metric)**.
- **Source:** Metrics computed once on `scale_long`.
- **Used for:** Main descriptive reporting (Excel overall tabs).

### `inputs`
- **What it is:** Lightweight provenance record for key inputs (e.g., `in_rds_art0` path).
- **Used for:** Reproducibility cues.

---

## ARTIFACT_5 — `ARTIFACT_5-mriqc_qc_decisions.rds`
**Role:** MRIQC-derived QC decisions (no classifier) at run-level and subject-level, plus supporting tables for review and downstream processing.

### `runs`
- **What it is:** Parsed run table derived from the MRIQC group TSV (IDs + run labels + raw metric values).
- **Grain:** one row per **run** (participant × run).
- **Keys:** `subject_id` + `run_label` (and/or `bids_name`).
- **Source:** `input_data/group_T1w_with_clf.tsv` (classifier columns ignored).
- **Used for:** Base input table for long-format metrics and decisions.

### `qc_long`
- **What it is:** Long metric table containing raw metric values and oriented Z-scores (`z_worse`) where higher = worse for every metric.
- **Grain:** one row per **(run × metric)**.
- **Keys:** `subject_id` + `run_label` + `metric`.
- **Source:** `runs` + metric direction metadata + within-metric z-scoring.
- **Used for:** Counting “bad” metrics, identifying top issues, heatmaps/diagnostic plots.

### `top_issues`
- **What it is:** Top 3 worst metrics per run (human-scan string like `metric(z)`).
- **Grain:** one row per run.
- **Keys:** `subject_id` + `run_label`.
- **Source:** `qc_long`.
- **Used for:** Compact summaries in run/subject tables and flagged queues.

### `run_scores`
- **What it is:** Run-level QC scoring and decisions (PASS/REVIEW/FAIL) with reasons and summary flags.
- **Grain:** one row per run.
- **Keys:** `subject_id` + `run_label`.
- **Source:** `qc_long` aggregated per run, using config thresholds.
- **Used for:** Primary run-level decision table and subject aggregation.

### `subject_overview`
- **What it is:** Subject-level QC decision derived from the two-run logic (PASS/REVIEW/FAIL/SINGLE) plus readiness flags.
- **Grain:** one row per subject.
- **Keys:** `subject_id`.
- **Source:** `run_scores` aggregated per subject.
- **Used for:** Subject-level dashboard and downstream inclusion/exclusion queues.

### `run_master`
- **What it is:** “One join point” run table combining run decisions + subject decisions + interleaved raw metric values and z-scores.
- **Grain:** one row per run.
- **Keys:** `subject_id` + `run_label` (and/or `bids_name`).
- **Source:** `run_scores` + `subject_overview` + `run_metrics_wide`.
- **Used for:** Tabular exports (run metrics, flagged runs) and audit.

### `tab1_subject_overview`
- **What it is:** Excel-ready subject dashboard (subject_overview + compact run1/run2 decision + n_bad + top issues).
- **Grain:** one row per subject.
- **Keys:** `subject_id`.
- **Used for:** XLSX `subject_overview` sheet.

### `tab2_run_metrics`
- **What it is:** Excel-ready run metrics table (one row per run; raw metric values interleaved with `*_z` columns).
- **Grain:** one row per run.
- **Keys:** `subject_id` + `run_label`.
- **Used for:** XLSX `run_metrics` sheet.

### `tab3_flagged_runs`
- **What it is:** Run-level queue containing only FAIL/REVIEW runs with minimal fields for triage.
- **Grain:** one row per flagged run.
- **Keys:** `subject_id` + `run_label`.
- **Used for:** XLSX `flagged_runs` sheet.

### `qc_info`
- **What it is:** Key-value configuration and high-level counts (runs/subjects, thresholds, decision totals).
- **Grain:** one row per item.
- **Used for:** Part of XLSX `qc_summary` sheet.

### `metric_bad_counts`
- **What it is:** Per-metric bad-rate table: number present, number “bad” (z_worse ≥ Z_CUT), and percent bad.
- **Grain:** one row per metric.
- **Used for:** Part of XLSX `qc_summary` sheet.

### `metric_direction`
- **What it is:** Metric metadata (directionality and short meaning strings), including which metrics are flipped so “higher = worse”.
- **Grain:** one row per metric.
- **Used for:** Part of XLSX `qc_summary` sheet and plot annotations.

### `config`
- **What it is:** Decision thresholds and guardrails used to generate decisions.
- **Contents:** `Z_CUT`, `Z_EXTREME`, `N_BAD_FAIL`, `N_BAD_REVIEW`, `MIN_METRICS`.
- **Used for:** Provenance and reproducibility.

### `inputs`
- **What it is:** Lightweight provenance record for key inputs.
- **Contents:** `in_tsv`, `qc_metrics`.
- **Used for:** Reproducibility cues.

**Excel output (OUTPUT_5)**
- `subject_overview`: one row per subject (dashboard + run summaries)
- `run_metrics`: one row per run (decisions + value/z pairs)
- `flagged_runs`: FAIL/REVIEW run queue (minimal columns)
- `qc_summary`: three tables on one sheet (config / metric bad rates / direction+meaning)

---

## One-line “where to look” guide
- Want **cleaned inputs**? → `ARTIFACT_0$tables$…`
- Want **categorized meds** + match audit? → `ARTIFACT_1`
- Want **medication covariate matrix**? → `ARTIFACT_2$conmed_binary_mat`
- Want **dx/comorbidity variables**? → `ARTIFACT_3`
- Want **acute outcomes**? → `ARTIFACT_4$resp_class` (HRSD status/QC) and `ARTIFACT_4$summary_overall` (metrics)
- Want **MRI Quality checks**? → `ARTIFACT_5$tab3_flagged_runs` (triage list) and `ARTIFACT_5$subject_overview` (subject-level decision)