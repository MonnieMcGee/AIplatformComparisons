# Code for "Beyond Accuracy: A Multidimensional Evaluation of Content and Similarity in Large Language Models"

R scripts that reproduce the analyses in the paper (submitted to *Stat*): scoring of multiple-choice (MC) answers, accuracy inference, TF-IDF similarity, structural topic models (STM), the rerun of six models on the corrected exam questions, and the figures and tables built from them.

Short-answer items are not analyzed anywhere in this code.

Release: `<tag / Zenodo DOI to be added>`

## Folder layout

The scripts assume this layout and must be run with the working directory set to `Code-LLMs`.

```
JSM2026/
  Code-LLMs/     these scripts (and load_caos_runs.R)
  Data/
    Results1/    first collection: one folder per model (15), .docx responses
    Results2/    rerun: JSON files for the six rerun models
    CorrectAnswers.xlsx          graded letters, 73 MC items
    item_status.xlsx             item audit (status, retain strict / lenient)
    AllExamQuestions.xlsx                  original exam file
    AllExamQuestions_Updated_Verified.xlsx corrected exam file
    AllExamQuestions_SummerRun.xlsx        file the models saw (used by 00b)
    Images_Old/, Images_New/
  Output/        everything the scripts write
```

Paths and the random seed for the rerun draw (`seed_runs`) are set only in `00_config.R`. Do not `source()` any analysis script from the config.

## Software

R 4.x with: dplyr, tidyr, stringr, purrr, tibble, readr, readxl, writexl, openxlsx, readtext, fs, stm, quanteda, Matrix, MASS, ggplot2, knitr (for the LaTeX table), lme4 (optional, for one check in 04), tidyverse (used by 00b and 06). Record versions with `sessionInfo()`; script 01 saves it to `Output/session_info.txt`.

## Order of the scripts

Scripts are numbered in the order they should be run. Part A uses the first collection (15 models). Part B uses the rerun (6 models). Part C builds tables and figures for the paper.

### Setup

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `00_config.R` | Paths and seed, loaded by every script | | |
| `00a_change_log.R` | Compares the original and corrected exam files (text changes, renumbered items, changed images) | `AllExamQuestions*.xlsx`, `Images_Old/`, `Images_New/` | `change_log.xlsx` |
| `00b_image_counts.R` | Counts MC items with an image, by exam and item set | `item_status.xlsx`, `AllExamQuestions_SummerRun.xlsx` | printed table |

### Part A: first collection (15 models)

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `01_read_score_explanations.R` | Flags retained items (strict 25, lenient 38 of 73), scores the 15 models, reads the .docx explanations | `item_status.xlsx`, `CorrectAnswers.xlsx`, `Results1/` | `original_outcomes_long.csv`, `accuracy_behavior_by_model*_{lenient,strict}.csv`, `corpus_original_{lenient,strict}.csv`, `item_counts_by_exam.csv`, `input_md5.csv`, `session_info.txt` |
| `02_stm_reanalysis.R` | Structural topic model, topic review table, variance decomposition, topic concentration, heatmap data | `corpus_original_<set>.csv` | folder `stm_<set>[_nopersona][_nolatex]/` |
| `02b_redraw_heatmaps.R` | Redraws the two topic-by-model heatmaps from saved results after `topic_labels.csv` is edited; nothing is refit | `topic_labels.csv`, `topic_by_model_mean.csv`, `topic_by_model_within_question.csv`, `variance_decomposition_by_topic.csv` (primary STM folder) | `figure_topic_prevalence_by_model.pdf`, `figure_topic_prevalence_within_question.pdf` |
| `02c_variance_table.R` | Writes the variance-decomposition table (question and model R², BH-adjusted p) as a LaTeX fragment | `variance_decomposition_by_topic.csv`, `topic_labels.csv` | `Supp_Table_variance_decomposition.tex` and `.csv` |
| `03_similarity_reanalysis.R` | TF-IDF cosine similarity, MDS, vendor comparison, bootstrap and permutation | `corpus_clean_<set>.rds` from 02 | folder `similarity_<set>[...]/` |
| `03a_run_grid.R` | Runs 02 and 03 for every combination of item set (lenient, strict), persona removal and LaTeX removal and collects the key results into `grid_summary.csv` (sensitivity table). Step 1 with `K_choice <- NA` runs the primary setting up to the K search | `corpus_original_<set>.csv` | `grid_summary.csv`, `grid_vendor_pairs.csv`, and the folders of 02 and 03 |
| `04_accuracy_paired.R` | Cochran's Q, exact McNemar with Holm (105 pairs), bootstrap rank intervals, optional mixed model | `original_outcomes_long.csv` | folder `accuracy_paired_<set>/` |
| `05_expanded_set_sensitivity.R` | Repeats the accuracy tests on the 38-question primary set and a 45-question expanded set (adds CAOS 1, 3, 4, 8, 10, 14, 15) | `original_outcomes_long.csv` | `Expanded_set_sensitivity.xlsx` |

### Part B: rerun (6 models, corrected questions)

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `load_caos_runs.R` | Loader and answer-letter extractor for the rerun JSON files (sourced by 06) | | |
| `06_rerun_letters_and_comparison.R` | Loads the rerun JSON files, draws one replication per model per exam (seeded), scores against the corrected keys, compares with the first run | `Results2/`, `original_outcomes_long.csv`, `rerun_keys.csv`, `rerun_review_resolved.csv` | `rerun_draw_log.csv`, `rerun_selected_scored.csv`, `corpus_rerun_{all,lenient,strict}.csv`, `old_vs_new_*.csv`, figure |
| `07_stm_rerun6.R` | STM for the six models, from the rerun corpus or from the six models' original explanations | `corpus_rerun_<set>.csv`, `corpus_original_<set>.csv` | folder `stm6_<source>_<set>[...]/` |
| `08_similarity_rerun6.R` | Similarity for the six models (vendor tests are not interpretable with six models) | `corpus_clean_<set>.rds` from 07 | folder `similarity6_<source>_<set>[...]/` |
| `09_compare_original_rerun6.R` | Original versus rerun for the same six models and items | outputs of 07 and 08 for both sources | folder `compare6_<set>[...]/` |

### Command log for the rerun analysis

`run_log_rerun6.R` is a log of the console commands, in the order they were run, for the six-model analysis (keys, scoring, K search, K = 6 primary, K = 14 sensitivity, explanation-length correlations, and the vendor-gap check without ACTM 2). It is **not** a script to source from top to bottom: some steps stop by design and several need a fresh R session. Sections 2, 7 and 8 were first checked in Python and have not yet been run in R.

### Part C: paper tables and figures

| Script | Purpose | Reads | Writes |
|---|---|---|---|
| `10_topic_concentration_table.R` | Share of each topic that comes from its largest question; questions needed for 80% | `topic_question_concentration.csv`, `topic_labels.csv` (primary STM folder) | `Supp_Table_topic_concentration.csv`, `.tex` |
| `11_figure1.R` | Figure 1 (question-centered topic prevalence, color-blind-safe) and a supplementary raw-prevalence heatmap | `topic_by_model_within_question.csv`, `topic_by_model_mean.csv`, `topic_labels.csv` | `figure1_question_centered.pdf/.png`, `figureS_mean_prevalence.pdf/.png` |

## Settings that reproduce the paper

**Primary STM configuration (15 models).** Persona phrasing and LaTeX markup removed, lenient item set, 14 topics. The defaults in 02 and 03 are `remove_persona <- FALSE` and `remove_latex <- FALSE`, so set them explicitly. In a fresh R session from `Code-LLMs`:

```r
item_set <- "lenient"; remove_persona <- TRUE; remove_latex <- TRUE
K_final <- 14; run_K_search <- FALSE
source("02_stm_reanalysis.R")
source("03_similarity_reanalysis.R")     # same item_set, remove_persona, remove_latex
```

The first run of 02 needs `run_K_search <- TRUE` and `K_final <- NA`; it stops after the K search so you can choose K. Output goes to `Output/stm_lenient_nopersona_nolatex/`.

**Topic labels.** Labels are not produced by code. After the first run, review `topic_review_table.csv`, then save `topic_labels.csv` (columns `Topic`, `Label`, `Short`) in the same folder. Scripts 02, 10 and 11 read it. Keep a copy: rerunning 02 does not overwrite it, but it must match `K_final`.

If you change topic labels, edit `topic_labels.csv`, then run `02b_redraw_heatmaps.R` to redraw the figures and `02c_variance_table.R` and `10_topic_concentration_table.R` to refresh the tables, without refitting the topic model. `02b` orders the topics by content using topic numbers (the `content_groups` list at the top of the script), so changing the short labels does not change the order. If you refit with a different K, edit `content_groups`.

**Strict item set (sensitivity).** Repeat with `item_set <- "strict"`.

**Rerun models.** The six rerun models use the same `K_final` for `corpus_source <- "rerun"` and `"original6"`; see the recipe at the top of `07_stm_rerun6.R`. Run 07 and 08 for both sources before 09.

**Seeds.** STM `2026`; similarity bootstrap and permutation `2026`; accuracy bootstrap `2026` with 10,000 resamples (04 and 05); rerun draw `seed_runs = 20261105` (00_config.R).

## Files made by hand

These are inputs, not outputs, and are not generated by the code:

- `CorrectAnswers.xlsx`, `item_status.xlsx`: the answer key and item audit.
- `Data/caos_key.csv`, `Data/actm_key.csv`, `Data/ge_key.csv`: answer keys for the rerun in the corrected numbering (columns `Question`, `Answer`). Section 2 of `run_log_rerun6.R` combines them into `Output/rerun_keys.csv`.
- `Output/rerun_review_resolved.csv`: answer letters (A to E, or NC) for the responses the extractor could not settle. Script 06 writes `rerun_review_to_resolve.csv`; fill `choice_manual` and save under the new name.
- `Output/<stm folder>/topic_labels.csv`: see above.

## Item sets and numbering

- 73 MC items: CAOS 40, ACTM 25, Graduate Exam 8. CAOS item 5 is excluded from every set.
- Strict set (25): unchanged items. Primary / lenient set (38): unchanged plus minor edits. Expanded set (45): lenient plus seven CAOS items whose only change was a framing sentence (used in 05 only).
- ACTM renumbering in the corrected file: original 19 becomes 20; original 20 (a duplicate of 21) is dropped; a new item 19 has no original counterpart. Script 06 holds the item map.

## Data collection scripts (`Collection/`)

These scripts sent the exam questions to the models. They are not part of the numbered analysis sequence and are kept as they were run.

- `pipeline_old.R`: first collection (15 models, Mar 2025 to May 2026), run locally. OpenAI and Grok models were called directly through their HTTP APIs; Claude and Gemini models through ellmer defaults. The MC choices were joined on one line, and failed image calls fell back silently to the text-only question.
- `pipeline.R`: rerun (six models, Oct 16 to Nov 2, 2026), run on the HPC. Every call is a new chat, caching is turned off where the API allows it (Claude `cache = "none"`, OpenAI `store = FALSE`), images are sent at full size, choices are on separate lines, and each API call is logged to a JSON file. Grok 4.3 was reached through OpenRouter (`x-ai/grok-4.3`).

No API keys are stored in either file. `pipeline.R` reads them from environment variables (`OPENAI_API_KEY`, `ANTHROPIC_API_KEY`, `GOOGLE_API_KEY` or `GEMINI_API_KEY`, `OPENROUTER_API_KEY`). Set `default_results_dir` in `pipeline.R` for your own system.

## Citation

`<citation and DOI to be added>`
