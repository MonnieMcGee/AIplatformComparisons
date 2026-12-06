# =============================================================================
# 01_read_score_explanations.R
#
# 1. Reads the item audit (item_status.xlsx) and flags retained MC items
#    (strict = unchanged items; lenient = unchanged + minor edits).
# 2. Scores the 15 original models on MC items (CorrectAnswers.xlsx) and
#    summarizes accuracy and response behavior for the lenient and strict sets.
# 3. Reads the explanation text (.docx) for the 15 original models, MC only.
# 4. Draws one run per model per exam (seeded) for the 6 rerun models and
#    reads that text, MC only.
#
# Short-answer (SA) items are not used anywhere in this script.
# Run from the Code folder. Edit paths in Section 0.
# =============================================================================

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(tibble)
library(readr)
library(readxl)
library(readtext)
library(fs)

# -----------------------------------------------------------------------------
# 0. Configuration (EDIT)
# -----------------------------------------------------------------------------
source("00_config.R")     # paths and seed
out_dir <- output_dir

# The 6 models rerun on the corrected benchmark (folder names as in the Data folder)
six_models <- c("claude-sonnet-4-6", "gemini-3.1-flash-lite-preview",
                "gpt-5-4", "gpt-5.4-mini", "gpt-5.4-nano", "grok-4.3")

# Folder name -> name used in CorrectAnswers.xlsx (same crosswalk as stmCorpusBuild.R)
model_crosswalk <- tribble(
  ~model_folder,                    ~Model_accuracy,
  "claude-3-7-sonnet",              "Claude37",
  "claude-sonnet-4",                "Claude4",
  "claude-sonnet-4-6",              "Claude46",
  "gemini-2.0-flash-lite",          "Gemini20",
  "gemini-2.5-flash-lite",          "Gemini25",
  "gemini-3.1-flash-lite-preview",  "Gemini31",
  "gpt-4o",                         "GPT4o",
  "gpt-5",                          "GPT5",
  "gpt-5-4",                        "GPT54",
  "gpt-5.1",                        "GPT51",
  "gpt-5.4-mini",                   "GPT54-mini",
  "gpt-5.4-nano",                   "GPT54-nano",
  "grok-2-vision",                  "Grok2-vision",
  "grok-4-1",                       "Grok41",
  "grok-4.3",                       "Grok43"
)

# -----------------------------------------------------------------------------
# 1. Item flags from the audit (MC items only)
# -----------------------------------------------------------------------------
exam_map <- c("CAOS Exam" = "CAOS", "ACTM MC Exam" = "ACTM", "Exam1fall2022" = "GE")

items <- read_excel(item_status_xlsx, sheet = "item_status") %>%
  filter(Type == "MC", `Exam sheet` %in% names(exam_map)) %>%
  transmute(
    Exam           = unname(exam_map[`Exam sheet`]),
    Question       = as.integer(`Question (original no.)`),
    item_status    = Status,
    retain_strict  = `Retain (strict)`  == "Y",
    retain_lenient = `Retain (lenient)` == "Y"
  )

stopifnot(nrow(items) == 73,
          sum(items$retain_strict)  == 25,
          sum(items$retain_lenient) == 38)

item_counts <- items %>%
  group_by(Exam) %>%
  summarise(n_mc_items = n(),
            n_strict   = sum(retain_strict),
            n_lenient  = sum(retain_lenient),
            .groups = "drop")
print(item_counts)
write_csv(item_counts, file.path(out_dir, "item_counts_by_exam.csv"))

# -----------------------------------------------------------------------------
# 2. Score the 15 original models
#    Outcome coding: Correct / Incorrect / No conclusion (NC) / No response (NR)
#    NC and NR cells in the workbook are literal text, so na = "" keeps them.
# -----------------------------------------------------------------------------
meta_cols  <- c("Question", "Options", "Image", "Cross_Reference", "Exam", "Truth")
# drop blank/summary rows below the answer grid
raw <- read_excel(answers_xlsx, sheet = "Correct Answers", na = "") %>%
  filter(!is.na(Exam), !is.na(Question))   
stopifnot(nrow(raw) == 73)
model_cols <- setdiff(names(raw), meta_cols)
stopifnot(length(model_cols) == 15)

clean_resp <- function(x) x %>% 
  as.character() %>% 
  str_squish() %>% str_to_lower()

responses <- raw %>%
  mutate(Question = as.integer(Question)) %>%
  pivot_longer(all_of(model_cols),
               names_to = "Model_accuracy", values_to = "Response") %>%
  mutate(
    resp  = clean_resp(Response),
    truth = clean_resp(Truth),
    outcome = case_when(
      is.na(resp)      ~ "Not graded",
      resp == "nc"     ~ "No conclusion",
      # NR (no response) is intentionally NOT recoded here: after str_to_lower() it
      # becomes "nr", falls through to "Incorrect", and is scored as an incorrect
      # answer, as in the original analysis. n_nr is therefore always 0.
      resp == truth    ~ "Correct",
      TRUE             ~ "Incorrect"
    )
  ) %>%
  left_join(items, by = c("Exam", "Question"))

stopifnot(!anyNA(responses$retain_lenient),           # every item matched the audit
          !any(responses$outcome == "Not graded"),    # no empty response cells
          nrow(responses) == 15 * 73)

responses <- responses %>%
  mutate(outcome = factor(outcome,
         levels = c("Correct", "Incorrect", "No conclusion", "No response")))

write_csv(responses %>% select(Exam, Question, Model_accuracy, Truth, Response,
                               outcome, item_status, retain_strict, retain_lenient),
          file.path(out_dir, "original_outcomes_long.csv"))

# -----------------------------------------------------------------------------
# 3. Accuracy and response behavior by item set
#    pct_correct             : n_correct / n_items (all retained items;
#                              NC and incorrect responses count as not correct)
#    pct_correct_of_answered : n_correct / n_answered, where
#                              n_answered = n_correct + n_incorrect (excludes NC only)
#    NR (no response) is not coded separately: it is scored as Incorrect,
#    so it is included in n_incorrect and n_answered, and n_nr is always 0.
#    pct_correct_lo95/hi95   : Wilson 95% CI for n_correct / n_items,
#                              i.e. the interval for pct_correct (not pct_correct_of_answered)
# -----------------------------------------------------------------------------
wilson_lo <- function(x, n, z = 1.96) {
  p <- x / n
  ((p + z^2 / (2 * n)) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / (1 + z^2 / n)
}
wilson_hi <- function(x, n, z = 1.96) {
  p <- x / n
  ((p + z^2 / (2 * n)) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / (1 + z^2 / n)
}

summarise_outcomes <- function(d, by) {
  d %>%
    group_by(across(all_of(by))) %>%
    summarise(
      n_items     = n(),
      n_correct   = sum(outcome == "Correct"),
      n_incorrect = sum(outcome == "Incorrect"),
      n_nc        = sum(outcome == "No conclusion"),
      n_nr        = sum(outcome == "No response"),
      .groups = "drop"
    ) %>%
    mutate(
      n_answered              = n_correct + n_incorrect,
      pct_correct             = 100 * n_correct   / n_items,
      pct_incorrect           = 100 * n_incorrect / n_items,
      pct_nc                  = 100 * n_nc        / n_items,
      pct_nr                  = 100 * n_nr        / n_items,
      pct_correct_of_answered = 100 * n_correct   / n_answered,
      pct_correct_lo95        = 100 * wilson_lo(n_correct, n_items),
      pct_correct_hi95        = 100 * wilson_hi(n_correct, n_items)
    ) %>%
    arrange(desc(pct_correct))
}

item_sets <- list(
  lenient = filter(responses, retain_lenient),
  strict  = filter(responses, retain_strict)
)

summaries <- imap(item_sets, function(d, set_name) {
  list(
    by_model      = summarise_outcomes(d, "Model_accuracy"),
    by_model_exam = summarise_outcomes(d, c("Model_accuracy", "Exam"))
  )
})

iwalk(summaries, function(s, set_name) {
  write_csv(s$by_model,      file.path(out_dir, paste0("accuracy_behavior_by_model_", set_name, ".csv")))
  write_csv(s$by_model_exam, file.path(out_dir, paste0("accuracy_behavior_by_model_exam_", set_name, ".csv")))
  cat("\n=== ", toupper(set_name), " item set: accuracy and response behavior ===\n", sep = "")
  print(s$by_model %>% select(Model_accuracy, n_items, n_correct, n_incorrect, n_nc, n_nr,
                              pct_correct, pct_correct_of_answered), n = Inf)
})

# -----------------------------------------------------------------------------
# 4. Read explanation text (.docx), original 15 models, MC items only
#    Layout: <data_dir>/<model_folder>/<exam folder>/P<q>_<MC|SA>_<Yes|No>_*.docx
#    Each file is read separately because file names repeat across exam folders.
# -----------------------------------------------------------------------------
parse_file_name <- function(file_name, exam_folder) {
  m <- str_match(file_name, "^P(\\d+)_(MC|SA)_(Yes|No)_")
  tibble(
    Question = as.integer(m[, 2]),
    qtype    = m[, 3],
    image    = m[, 4] == "Yes",
    Exam = case_when(
      str_starts(exam_folder, "ACTM")          ~ "ACTM",
      str_starts(exam_folder, "AP")            ~ "AP",
      str_starts(exam_folder, "CAOS")          ~ "CAOS",
      str_starts(exam_folder, "Exam1fall2022") ~ "GE",
      TRUE                                     ~ NA_character_
    )
  )
}

read_docx_text <- function(path) {
  txt <- tryCatch(readtext::readtext(path)$text, error = function(e) NA_character_)
  if (length(txt) == 0) NA_character_ else txt[1]
}

list_docx <- function(dir) {
  f <- list.files(dir, pattern = "\\.docx$", recursive = TRUE, full.names = TRUE)
  f[!str_detect(basename(f), "^~\\$")]          # skip Word lock files
}

parse_original_path <- function(path) {
  exam_folder <- basename(dirname(path))
  tibble(path        = path,
         model_folder = basename(dirname(dirname(path))),
         exam_folder  = exam_folder,
         file_name    = basename(path)) %>%
    bind_cols(parse_file_name(basename(path), exam_folder))
}

model_dirs <- list.dirs(data_dir, recursive = FALSE, full.names = TRUE)

inventory_all <- model_dirs %>%
  map(list_docx) %>% unlist() %>%
  map_dfr(parse_original_path)

# Folders with no .docx at all, and .docx files whose names do not look like
# P<q>_<MC|SA>_<Yes|No>_*.docx (these would otherwise be dropped silently)
no_docx <- setdiff(basename(model_dirs), unique(inventory_all$model_folder))
if (length(no_docx)) message("Model folders with NO .docx files: ", paste(no_docx, collapse = ", "))
unparsed <- filter(inventory_all, is.na(qtype))
if (nrow(unparsed)) {
  message(nrow(unparsed), " .docx files do not match the P<q>_<MC|SA>_<Yes|No>_ pattern:")
  print(count(unparsed, model_folder)); print(head(unparsed$file_name))
}

original_inventory <- filter(inventory_all, qtype == "MC")

found_models      <- unique(original_inventory$model_folder)
unexpected_models <- setdiff(found_models, model_crosswalk$model_folder)
missing_models    <- setdiff(model_crosswalk$model_folder, found_models)
if (length(unexpected_models)) {
  message("Ignoring folders not in model_crosswalk: ", paste(unexpected_models, collapse = ", "))
  original_inventory <- filter(original_inventory, model_folder %in% model_crosswalk$model_folder)
}
if (length(missing_models)) {
  stop("No MC documents found for: ", paste(missing_models, collapse = ", "),
       ". Check folder names against model_crosswalk (Section 0) and data_dir (", data_dir, ").")
}
stopifnot(!anyNA(original_inventory$Question), !anyNA(original_inventory$Exam),
          n_distinct(original_inventory$model_folder) == 15)

original_explanations <- original_inventory %>%
  mutate(explanation_text = map_chr(path, read_docx_text)) %>%
  left_join(model_crosswalk, by = "model_folder") %>%
  left_join(responses %>% select(Exam, Question, Model_accuracy, Truth, Response,
                                 outcome, item_status, retain_strict, retain_lenient),
            by = c("Exam", "Question", "Model_accuracy"))

# Checks
stopifnot(!anyNA(original_explanations$Model_accuracy),
          !anyDuplicated(original_explanations[c("model_folder", "Exam", "Question")]))
original_explanations %>% count(model_folder) %>% print(n = Inf)     # expect 73 each
cat("Missing text:", sum(is.na(original_explanations$explanation_text)),
    "| Empty text:", sum(str_squish(original_explanations$explanation_text) == "", na.rm = TRUE), "\n")

write_csv(original_explanations,
          file.path(out_dir, "original_mc_explanations_all_flags.csv"))
# Corpora for downstream text modeling (strict is a subset of lenient).
# No-response (NR) documents contain only the placeholder "No response generated."
# and are dropped here. NR is scored as Incorrect in the accuracy tables, so it is
# identified by the raw Response code, not by `outcome`.
# "No conclusion" documents contain reasoning text and are kept.
text_ok <- function(d) filter(d, str_to_lower(str_squish(Response)) != "nr",
                              !is.na(explanation_text), str_squish(explanation_text) != "")
corpus_lenient <- text_ok(filter(original_explanations, retain_lenient))
corpus_strict  <- text_ok(filter(original_explanations, retain_strict))

stopifnot(nrow(corpus_lenient) == 559, nrow(corpus_strict) == 369,
          !any(str_detect(corpus_lenient$explanation_text, "^No response generated\\.?$")),
          !any(str_detect(corpus_strict$explanation_text,  "^No response generated\\.?$")))

write_csv(corpus_lenient, file.path(out_dir, "corpus_original_lenient.csv"))
write_csv(corpus_strict,  file.path(out_dir, "corpus_original_strict.csv"))
# -----------------------------------------------------------------------------
# 5. Rerun models: draw one run per model per exam (seeded), read that text
#
# EDIT parse_new_path() if the rerun folders are organized differently.
# Assumed layout:
#   <new_runs_dir>/<model_folder>/<run_id>/<exam folder>/P<q>_<MC|SA>_<Yes|No>_*.docx
# -----------------------------------------------------------------------------
read_new_runs_docx <- FALSE   # Section 5 reads rerun .docx files; superseded by
                             # 06_rerun_letters_and_comparison.R (reads the JSON files)
if (!read_new_runs_docx) {
  message("Skipping Section 5 (rerun responses are handled by 06_rerun_letters_and_comparison.R).")
} else {

parse_new_path <- function(path) {
  parts <- str_split(as.character(path_rel(path, new_runs_dir)), "/")[[1]]
  model_folder <- parts[1]
  run_id       <- parts[2]
  exam_folder  <- parts[length(parts) - 1]
  file_name    <- parts[length(parts)]
  tibble(path = path, model_folder = model_folder, run_id = run_id,
         exam_folder = exam_folder, file_name = file_name) %>%
    bind_cols(parse_file_name(file_name, exam_folder))
}

new_inventory <- list_docx(new_runs_dir) %>%
  map_dfr(parse_new_path) %>%
  filter(model_folder %in% six_models, qtype == "MC")

stopifnot(!anyNA(new_inventory$Question), !anyNA(new_inventory$Exam),
          setequal(unique(new_inventory$model_folder), six_models))

# Runs available per model x exam (inspect before drawing)
runs_available <- new_inventory %>%
  distinct(model_folder, Exam, run_id) %>%
  arrange(model_folder, Exam, run_id)       # fixed order => the seeded draw is reproducible
runs_available %>% count(model_folder, Exam) %>% print(n = Inf)

set.seed(seed_runs)
run_draw <- runs_available %>%
  group_by(model_folder, Exam) %>%
  slice_sample(n = 1) %>%
  ungroup()

write_csv(run_draw, file.path(out_dir, "run_draw_log.csv"))   # archive with the paper

new_explanations <- new_inventory %>%
  semi_join(run_draw, by = c("model_folder", "Exam", "run_id")) %>%
  mutate(explanation_text = map_chr(path, read_docx_text)) %>%
  left_join(model_crosswalk, by = "model_folder") %>%
  left_join(items, by = c("Exam", "Question"))

stopifnot(!anyDuplicated(new_explanations[c("model_folder", "Exam", "Question")]))
new_explanations %>% count(model_folder) %>% print(n = Inf)  # expect 73 each (all MC items)

# All 73 MC items are kept for the rerun models; retain_* flags mark which
# items were unchanged / minor edits in the audit.
write_csv(new_explanations, file.path(out_dir, "new_runs_selected_mc.csv"))

}  # end of Section 5 (rerun models)

# -----------------------------------------------------------------------------
# 6. Reproducibility record
# -----------------------------------------------------------------------------
input_files <- c(answers_xlsx, item_status_xlsx)
write_csv(tibble(file = input_files, md5 = unname(tools::md5sum(input_files))),
          file.path(out_dir, "input_md5.csv"))
writeLines(capture.output(sessionInfo()), file.path(out_dir, "session_info.txt"))
cat("\nDone. Outputs written to", out_dir, "\n")
