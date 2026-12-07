# Code for "Beyond Accuracy: A Multidimensional Evaluation of Statistical Content and Similarity in Large Language Models"

R scripts and results for the revised analyses in the paper (submitted to *Stat*): scoring of multiple-choice (MC) answers, accuracy inference, TF-IDF similarity, structural topic models (STM), the rerun of six models on the corrected exam questions, and the tables and figures built from them.

Short-answer items are not analyzed anywhere in this code.

Release: v2.2 · [![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24884606.svg)](https://doi.org/10.5281/zenodo.24884606)

## What is and is not included

The exam questions, answer keys and the models' raw responses are not included, because the exam items are not ours to redistribute. That limits what a reader can rerun.

| Level | What you can do | What you need |
|---|---|---|
| 1. Verify | Check every number, table and figure in the revised analysis against the saved results | `Output/` (included) |
| 2. Rerun the full pipeline | Start from the raw responses and regenerate everything | The restricted inputs below, available from the author on request, subject to the permission of the exam owners `<edit as appropriate>` |

Restricted inputs (not in this repository): `Data/Results1/` (first-collection responses, .docx), `Data/Results2/` (rerun responses, JSON), `CorrectAnswers.xlsx`, `item_status.xlsx`, the exam files and images, `rerun_keys.csv`, and the corpora and cleaned-text files the scripts build from the responses (`corpus_*.csv`, `corpus_clean_*.rds`).

`Output/input_md5.csv` records checksums of the input workbooks, so someone with legitimate access to the same files can confirm they have identical copies.

## Folder layout

The scripts assume this layout and must be run with the working directory set to the code folder, `Code-LLMs`.

```
Revisions/
  Code-LLMs/     the scripts (and load_caos_runs.R)
  Data/          not included (see above)
    Results1/    first collection: one folder per model (15), .docx responses
    Results2/    rerun: JSON files for the six rerun models
    CorrectAnswers.xlsx, item_status.xlsx
  Output/        results written by the scripts (included, selected files)
```

Paths and the random seed for the rerun draw (`seed_runs`) are set only in `00_config.R`. Do not `source()` any analysis script from the config.

## Software

R 4.x (the results here were produced with R 4.6.2) with: dplyr, tidyr, stringr, purrr, tibble, readr, readxl, writexl, openxlsx, fs, stm, quanteda, Matrix, MASS, ggplot2, knitr (for the LaTeX table), lme4 (optional, one check in 04), and tidyverse (used by 06). Versions are recorded in `Output/session_info.txt`, which script 01 writes.

## Order of the scripts

Scripts are numbered in the order they should be run. Run each in a fresh R session: several scripts take their settings from objects in the session (`exists()` defaults), so leftover values from an earlier script can change the result.

### Part A: first collection (15 models)

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `00_config.R` | Paths and seed, loaded by every script | | |
| `01_read_score_explanations.R` | Flags retained items (strict 25, lenient 38 of 73), scores the 15 models, reads the .docx explanations, drops no-response placeholders from the text corpora | `item_status.xlsx`, `CorrectAnswers.xlsx`, `Results1/` | `original_outcomes_long.csv`, `accuracy_behavior_by_model*_{lenient,strict}.csv`, `corpus_original_{lenient,strict}.csv`, `item_counts_by_exam.csv`, `input_md5.csv`, `session_info.txt` |
| `02_stm_reanalysis.R` | Structural topic model, topic review table, variance decomposition, topic concentration, heatmaps (Figure 1 and the raw prevalence figure) | `corpus_original_<set>.csv` | folder `stm_<set>[_nopersona][_nolatex]/` |
| `02b_redraw_heatmaps.R` | Redraws the two topic-by-model heatmaps from saved results after `topic_labels.csv` is edited; nothing is refit | `topic_labels.csv`, `topic_by_model_mean.csv`, `topic_by_model_within_question.csv`, `variance_decomposition_by_topic.csv` (primary STM folder) | `figure_topic_prevalence_by_model.pdf`, `figure_topic_prevalence_within_question.pdf` |
| `02c_variance_table.R` | Writes the variance-decomposition table (question and model R², BH-adjusted p) as a LaTeX fragment | `variance_decomposition_by_topic.csv`, `topic_labels.csv` | `Supp_Table_variance_decomposition.tex` and `.csv` |
| `03_similarity_reanalysis.R` | TF-IDF cosine similarity, nonmetric MDS, vendor comparison, bootstrap and permutation tests | `corpus_clean_<set>.rds` from 02 | folder `similarity_<set>[...]/` |
| `03a_run_grid.R` | Runs 02 and 03 for every combination of item set (lenient, strict), persona removal and LaTeX removal (8 runs, K = 14) and collects the key results | `corpus_original_<set>.csv` | `grid_summary.csv`, `grid_vendor_pairs.csv`, and the folders of 02 and 03 |
| `04_accuracy_paired.R` | Cochran's Q, exact McNemar tests with Holm adjustment (105 pairs), bootstrap rank intervals, mixed-model check | `original_outcomes_long.csv` | folder `accuracy_paired_<set>/` |
| `05_expanded_set_sensitivity.R` | Repeats the accuracy tests on the 38-question primary set and a 45-question expanded set (adds CAOS 1, 3, 4, 8, 10, 14, 15) | `original_outcomes_long.csv` | `Expanded_set_sensitivity.xlsx` |

### Part B: rerun (6 models, corrected questions)

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `load_caos_runs.R` | Loader and answer-letter extractor for the rerun JSON files (sourced by 06) | | |
| `06_rerun_letters_and_comparison.R` | Loads the rerun JSON files, draws one replication per model per exam (seeded), scores against the corrected keys, compares with the first run | `Results2/`, `original_outcomes_long.csv`, `rerun_keys.csv`, `rerun_review_resolved.csv` | `rerun_draw_log.csv`, `rerun_selected_scored.csv`, `corpus_rerun_{all,lenient,strict}.csv`, `old_vs_new_*.csv`, figure, `runs_all_cache.rds` (a cache of the loaded runs; delete it if the JSON files change) |
| `07_stm_rerun6.R` | STM for the six models, from the rerun corpus or from the six models' original explanations | `corpus_rerun_<set>.csv`, `corpus_original_<set>.csv` | folder `stm6_<source>_<set>[...]/` |
| `08_similarity_rerun6.R` | Similarity for the six models (the vendor tests are not interpretable with six models) | `corpus_clean_<set>.rds` from 07 | folder `similarity6_<source>_<set>[...]/` |
| `09_compare_original_rerun6.R` | Original versus rerun for the same six models and items | outputs of 07 and 08 for both sources | folder `compare6_<set>[...]/` |

### Part C: supplementary table

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `10_topic_concentration_table.R` | Share of each topic that comes from its largest question; questions needed for 80% | `topic_question_concentration.csv`, `topic_labels.csv` (primary STM folder) | `Supp_Table_topic_concentration.csv`, `.tex` |

## Item-level outcomes

`Output/Item_level_outcomes_15_models.xlsx` gives the outcome of every model on every retained item, so that readers can tally results themselves (Supplement).

- **Outcomes sheet:** the 38 items of the primary (lenient) set in rows, identified by exam (CAOS, ACTM, GE = graduate exam) and question number, and the 15 models in columns, ordered as in the accuracy table. Cells are `C` (correct), `I` (incorrect), `NC` (no conclusion) or `NR` (no response, scored incorrect). Counts of each outcome by item and by model, and percent correct, are formulas.
- **Notes sheet:** the key and scoring conventions.
- The answer key and the models' answer letters are not included. The workbook was generated from `original_outcomes_long.csv` (script 01), which is not distributed.

## Settings that reproduce the paper

**Primary STM configuration (15 models).** Lenient item set, persona phrasing and LaTeX markup removed, 14 topics. The defaults in 02 and 03 are `remove_persona <- FALSE` and `remove_latex <- FALSE`, so set them explicitly. In a fresh R session from `Code-LLMs`:

```r
item_set <- "lenient"; remove_persona <- TRUE; remove_latex <- TRUE
K_final <- 14; run_K_search <- FALSE
source("02_stm_reanalysis.R")
source("03_similarity_reanalysis.R")     # same item_set, remove_persona, remove_latex
```

The first run of 02 needs `run_K_search <- TRUE` and `K_final <- NA`; it stops after the K search so you can choose K. Output goes to `Output/stm_lenient_nopersona_nolatex/`.

**Topic labels.** Labels are not produced by code. After the first run, review `topic_review_table.csv`, then save `topic_labels.csv` (columns `Topic`, `Label`, `Short`) in the same folder; a copy is included in `Output/`. Scripts 02 and 10 read it. The heatmaps in 02 order the topics by content and star the topics with a corrected model effect only when the `Short` labels match the primary K = 14 set; for any other run they fall back to topic-number order. 

If you want to modify the topic labels, edit `topic_labels.csv`, then run `02b_redraw_heatmaps.R` to redraw the figures. From a fresh R session, run `02c_variance_table.R` and `10_topic_concentration_table.R` to refresh the tables, without refitting the topic model. `02b` orders the topics by content using topic numbers (the `content_groups` list at the top of the script), so changing the short labels does not change the order. If you refit with a different K, edit `content_groups`.

**Sensitivity analyses.** `03a_run_grid.R` repeats the analysis for the strict item set and with persona phrasing and LaTeX left in. Only the primary run's folders are included here; the other seven runs are summarized in `Output/grid_summary.csv` and `Output/grid_vendor_pairs.csv`, and `03a` regenerates all of them. The strict set is not analyzed beyond this summary.

**Rerun models.** The six rerun models use the same `K_final` (10) for `corpus_source <- "rerun"` and `"original6"`; see the recipe at the top of `07_stm_rerun6.R`. Run 07 and 08 for both sources before 09, each in a fresh R session.

**Seeds.** STM `2026`; similarity bootstrap and permutation `2026`; accuracy bootstrap `2026` with 10,000 resamples (04 and 05); rerun draw `seed_runs = 20261105` (`00_config.R`).

## Scoring conventions

- Outcomes are Correct, Incorrect or No conclusion. A missing response ("NR") is not recoded, so it is scored Incorrect. 18 of 1,095 first-collection responses are NR (Gemini 2.0: 15, GPT-5: 3).
- `pct_correct` = correct / all items in the set; its Wilson 95% interval is for that proportion. `n_answered` excludes only No conclusion.
- The no-response placeholder text ("No response generated.") is removed from the text corpora, so the STM and similarity analyses use 559 documents (lenient) and 369 (strict), not 570 and 375.
- The similarity analysis for Gemini 2.0 rests on 29 of 38 questions, because its no-response documents are excluded.
- Vendor-effect tests permute vendor labels across the 15 models and are one-sided; the bootstrap interval resamples questions with the models fixed.

## Files made by hand

These are inputs, not outputs, and are not generated by the code:

- `CorrectAnswers.xlsx`, `item_status.xlsx`: the answer key and the item audit (restricted).
- `rerun_keys.csv`: answer keys for the rerun in the corrected numbering (restricted). Script 06 writes a template if it is missing.
- `rerun_review_resolved.csv`: answer letters (A to E, or NC) for the responses the extractor could not settle. Script 06 writes `rerun_review_to_resolve.csv`; fill `choice_manual` and save under the new name.
- `topic_labels.csv`: see above (included).

## Item sets and numbering

- 73 MC items: CAOS 40, ACTM 25, Graduate Exam 8. CAOS item 5 is excluded from every set.
- Strict set (25): unchanged items. Primary / lenient set (38): unchanged plus minor edits. Expanded set (45): lenient plus seven CAOS items whose only change was a framing sentence (used in 05 only).
- ACTM renumbering in the corrected file: original 19 becomes 20; original 20 (a duplicate of 21) is dropped; a new item 19 has no original counterpart. Script 06 holds the item map.

## Citation

## Citation

If you use this code or these results, please cite the paper and the archived code.

**Paper** (under revision; update with volume, pages and DOI when published):
McGee, M., Langston Smith, M., and Cabrera, J. (2026). Beyond Accuracy: A Multidimensional Evaluation of Statistical Reasoning in Large Language Models. 

**Code and results** (Zenodo archive, version 2.2):
McGee, M., Langston Smith, M., and Cabrera, J. (2026). AIplatformComparisons: code and results for evaluating statistical reasoning in large language models (v2.2). Zenodo. https://doi.org/10.5281/zenodo.24884606