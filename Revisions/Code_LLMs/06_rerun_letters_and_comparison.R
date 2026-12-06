# =============================================================================
# 06_rerun_letters_and_comparison.R
#
# Builds on load_caos_runs.R (JSON loader + letter extractor) for the 6 rerun
# models on the corrected benchmark. For CAOS, ACTM MC and Graduate Exam MC items:
#   1. loads every attempt, keeps multiple-choice items
#   2. draws one replication per model per exam (seeded)
#   3. lists the answers the extractor could not settle (resolve by hand)
#   4. scores against keys and compares with the original runs
#   5. writes corpora for the text analyses (02/03)
#
# Short-answer items are not used.
# Needs: load_caos_runs.R (same folder), Output/original_outcomes_long.csv (from 01),
#        Output/rerun_keys.csv and Output/rerun_review_resolved.csv (made by hand; see README).
# =============================================================================

library(tidyverse)
library(fs)
source("load_caos_runs.R")      # keep next to this script

# -----------------------------------------------------------------------------
# 0. Configuration (EDIT)
# -----------------------------------------------------------------------------
source("00_config.R")     # paths and seed
root <- new_runs_dir      # all rerun JSONs (Data/Results2)
# Exam folder name prefixes under each model folder (check with dir_ls on one model)
exam_prefixes <- c(CAOS = "CAOS Exam", ACTM = "ACTM MC Exam", GE = "Exam1fall2022")

out_dir         <- output_dir
n_reps          <- 10             # replications available per model x question
key_file        <- file.path(out_dir, "rerun_keys.csv")        # Exam, Question (new numbering), key
overrides_file  <- file.path(out_dir, "rerun_review_resolved.csv")
dir.create(out_dir, showWarnings = FALSE)

expected_n <- c(CAOS = 40, ACTM = 25, GE = 8)    # MC items per exam

model_xw <- tribble(
  ~model_folder,                    ~Model_accuracy,
  "claude-sonnet-4-6",              "Claude46",
  "gemini-3.1-flash-lite-preview",  "Gemini31",
  "gpt-5-4",                        "GPT54",
  "gpt-5.4-mini",                   "GPT54-mini",
  "gpt-5.4-nano",                   "GPT54-nano",
  "grok-4.3",                       "Grok43"
)

# -----------------------------------------------------------------------------
# 1. Load attempts (slow: try one provider folder first), keep MC items
#    Each exam is loaded separately so replication indices are not mixed across
#    exams (question numbers repeat between exams).
# -----------------------------------------------------------------------------
cache_file <- file.path(out_dir, "runs_all_cache.rds")
if (file.exists(cache_file)) {
  runs_all <- readRDS(cache_file)
} else {
  runs_all <- imap_dfr(exam_prefixes, function(prefix, exam) {
    load_exam_runs(root, exam_prefix = prefix) %>% mutate(Exam = exam, .before = 1)
  })
  saveRDS(runs_all, cache_file)
}

runs_mc <- runs_all %>%
  filter(qtype == "MC") %>%
  mutate(model_folder = case_when(
    str_detect(model_requested, "gpt-5\\.4-nano")    ~ "gpt-5.4-nano",
    str_detect(model_requested, "gpt-5\\.4-mini")    ~ "gpt-5.4-mini",
    str_detect(model_requested, "gpt-5\\.4")         ~ "gpt-5-4",
    str_detect(model_requested, "claude-sonnet-4-6") ~ "claude-sonnet-4-6",
    str_detect(model_requested, "gemini-3\\.1")      ~ "gemini-3.1-flash-lite-preview",
    str_detect(model_requested, "grok-4\\.3")        ~ "grok-4.3",
    TRUE                                             ~ NA_character_))
stopifnot(!anyNA(runs_mc$model_folder), n_distinct(runs_mc$model_folder) == 6)

# Validation, per exam: every model should have n_reps successes for every question
walk(split(runs_mc, runs_mc$Exam), function(d) {
  cat("\n---", d$Exam[1], "---\n")
  chk <- check_runs(d)
  print(chk$overview); print(chk$successes_per_cell)
  print(chk$prompt_consistency); print(chk$duplicate_attempts)
})

# -----------------------------------------------------------------------------
# 2. Draw one replication per model per exam (seeded)
#    The selected response for each question is its r-th successful response (in
#    time order). Because failed questions were rerun later, replication r is
#    "the r-th complete answer to each question", not necessarily one pass.
# -----------------------------------------------------------------------------
ok <- filter(runs_mc, success)

set.seed(seed_runs)
draw <- ok %>%
  distinct(model_folder, Exam) %>%
  arrange(model_folder, Exam) %>%
  mutate(rep_selected = sample.int(n_reps, n(), replace = TRUE))
write_csv(draw, file.path(out_dir, "rerun_draw_log.csv"))    # archive with the paper

selected <- ok %>%
  inner_join(draw, by = c("model_folder", "Exam")) %>%
  filter(rep == rep_selected)

stopifnot(!anyDuplicated(selected[c("model_folder", "Exam", "question")]))
sel_counts <- selected %>% count(model_folder, Exam)
print(sel_counts, n = Inf)
stopifnot(all(sel_counts$n == expected_n[sel_counts$Exam]))

# -----------------------------------------------------------------------------
# 3. Answers the extractor could not settle (selected responses only)
#    Fill choice_manual with A-E, or NC if the response reaches no conclusion,
#    save as output/rerun_review_resolved.csv, then re-run from Section 4.
# -----------------------------------------------------------------------------
to_review <- selected %>%
  filter(needs_review) %>%
  transmute(run_id, Exam, question, model_folder, answer_path,
            tail = str_squish(str_sub(response_text, -300)), choice_manual = NA_character_)
write_csv(to_review, file.path(out_dir, "rerun_review_to_resolve.csv"), na = "")
cat(nrow(to_review), "of", nrow(selected), "selected responses need review\n")


# -----------------------------------------------------------------------------
# 4. Keys (corrected numbering) and item map between original and corrected numbering
#    Corrected ACTM numbering differs from the original: original 19 -> new 20,
#    original 20 (duplicate of 21) is dropped, original 21 -> new 21, and new 19
#    (prediction item) has no original counterpart.
# -----------------------------------------------------------------------------
overrides <- read_csv(overrides_file, na = "", show_col_types = FALSE) %>%
  filter(!is.na(choice_manual)) %>% select(run_id, choice_manual) %>%
  mutate(choice_manual = str_to_upper(str_squish(choice_manual)))
stopifnot(all(overrides$choice_manual %in% c("A", "B", "C", "D", "E", "NC")))
overrides %>% count(choice_manual)     # should now have rows

orig <- read_csv(file.path(out_dir, "original_outcomes_long.csv"), show_col_types = FALSE) %>%
  mutate(Question = as.integer(Question))

item_map <- orig %>%
  distinct(Exam, Question, Truth, item_status) %>%
  transmute(Exam, Question_orig = Question, Question_new = Question,
            key_orig = str_to_upper(str_trim(Truth)), item_status) %>%
  mutate(Question_new = case_when(
    Exam == "ACTM" & Question_orig == 19 ~ 20L,
    Exam == "ACTM" & Question_orig == 20 ~ NA_integer_,
    TRUE                                  ~ Question_new))

if (!file.exists(key_file)) {
  # Template: keys for unchanged / minor-edit items come from the original key
  # (the letters did not move); fill in the rest from the verified workbook.
  template <- selected %>%
    distinct(Exam, Question = question) %>%
    left_join(item_map %>% filter(item_status %in% c("Unchanged", "Minor edit")) %>%
                transmute(Exam, Question = Question_new, key = key_orig),
              by = c("Exam", "Question")) %>%
    arrange(Exam, Question)
  write_csv(template, file.path(out_dir, "rerun_keys_template.csv"), na = "")
  stop("Fill the blank keys in output/rerun_keys_template.csv (corrected numbering), ",
       "save it as output/rerun_keys.csv, and re-run.")
}
keys <- read_csv(key_file, show_col_types = FALSE) %>%
  transmute(Exam, Question = as.integer(Question), key = str_to_upper(str_trim(key)))

# -----------------------------------------------------------------------------
# 5. Score the selected responses
# -----------------------------------------------------------------------------
scored <- selected %>%
  left_join(overrides, by = "run_id") %>%
  left_join(keys, by = c("Exam", "question" = "Question")) %>%
  mutate(choice_final = coalesce(str_to_upper(choice_manual), choice),
         outcome_new = case_when(
           is.na(choice_final)       ~ "Unresolved",
           choice_final == "NC"      ~ "No conclusion",
           choice_final == key       ~ "Correct",
           TRUE                      ~ "Incorrect"))
stopifnot(!anyNA(scored$key))
cat("Unresolved responses:", sum(scored$outcome_new == "Unresolved"), "(must be 0)\n")
stopifnot(!any(scored$outcome_new == "Unresolved"))

write_csv(scored %>% select(model_folder, Exam, question, has_image, rep_selected, choice,
                            choice_manual, choice_final, key, outcome_new, extract_method,
                            answer_changed, response_text),
          file.path(out_dir, "rerun_selected_scored.csv"))

# Check which answers changed
scored %>% filter(answer_changed) %>%
  select(model_folder, Exam, question, choice, key, extract_method) %>% print(width = Inf)
# -----------------------------------------------------------------------------
# 6. Old versus new, same six models, items matched through the item map
#    Group "Unchanged or minor edit" = baseline (run-to-run variation and any model
#    drift only). Group "Substantive change" adds the effect of the prompt corrections.
# -----------------------------------------------------------------------------
new6 <- scored %>%
  left_join(model_xw, by = "model_folder") %>%
  transmute(Exam, Question_new = question, Model_accuracy, outcome_new)

orig6 <- orig %>%
  filter(Model_accuracy %in% model_xw$Model_accuracy) %>%
  left_join(item_map %>% select(Exam, Question_orig, Question_new),
            by = c("Exam", "Question" = "Question_orig")) %>%
  transmute(Exam, Question_new, Model_accuracy, item_status, outcome_old = as.character(outcome))

comp <- inner_join(orig6, new6, by = c("Exam", "Question_new", "Model_accuracy")) %>%
  mutate(group = if_else(item_status %in% c("Unchanged", "Minor edit"),
                         "Unchanged or minor edit", "Substantive change"))

comparison_table <- comp %>%
  group_by(Model_accuracy, group) %>%
  summarise(n_items = n(),
            acc_old = mean(outcome_old == "Correct"), acc_new = mean(outcome_new == "Correct"),
            diff = acc_new - acc_old,
            nc_old = mean(outcome_old == "No conclusion"), nc_new = mean(outcome_new == "No conclusion"),
            .groups = "drop")
print(comparison_table, n = Inf)

rank_agreement <- comparison_table %>%
  group_by(group) %>%
  summarise(n_models = n(), spearman_old_vs_new = cor(acc_old, acc_new, method = "spearman"))
print(rank_agreement)

write_csv(comparison_table, file.path(out_dir, "old_vs_new_comparison_table.csv"))
write_csv(rank_agreement,   file.path(out_dir, "old_vs_new_rank_agreement.csv"))

plot_df <- comparison_table %>%
  pivot_longer(c(acc_old, acc_new), names_to = "version", values_to = "accuracy") %>%
  mutate(version = recode(version, acc_old = "Original prompts", acc_new = "Corrected prompts"))

plot_df <- plot_df %>%
  mutate(version = factor(version, levels = c("Original prompts", "Corrected prompts")))

ggplot(plot_df, aes(100 * accuracy, Model_accuracy, colour = version, shape = version)) +
  geom_line(aes(group = Model_accuracy), colour = "grey60") +
  geom_point(size = 3.2) +
  scale_colour_manual(values = c("Original prompts" = "#0072B2", "Corrected prompts" = "#D55E00")) +
  scale_shape_manual(values = c("Original prompts" = 16, "Corrected prompts" = 17)) +
  facet_wrap(~ group) +
  labs(x = "Accuracy (%)", y = NULL, colour = NULL, shape = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave(file.path(out_dir, "figure_old_vs_new_accuracy.pdf"), width = 9, height = 4.5)
# -----------------------------------------------------------------------------
# 7. Corpora for the text analyses (same columns as the original corpora)
#    Retention follows the audit; new item (ACTM 19) is excluded from the subsets.
# -----------------------------------------------------------------------------
status_new <- item_map %>% filter(!is.na(Question_new)) %>%
  distinct(Exam, Question = Question_new, item_status)

corpus_rerun <- scored %>%
  left_join(status_new, by = c("Exam", "question" = "Question")) %>%
  transmute(model_folder, Exam, Question = question, qtype, image = has_image,
            outcome = outcome_new, explanation_text = response_text,
            item_status = coalesce(item_status, "New item"),
            retain_strict  = item_status == "Unchanged",
            retain_lenient = item_status %in% c("Unchanged", "Minor edit"))

write_csv(corpus_rerun,                             file.path(out_dir, "corpus_rerun_all.csv"))
write_csv(filter(corpus_rerun, retain_lenient),     file.path(out_dir, "corpus_rerun_lenient.csv"))
write_csv(filter(corpus_rerun, retain_strict),      file.path(out_dir, "corpus_rerun_strict.csv"))
corpus_rerun %>% count(item_status) %>% print()

cat("\nDone. Outputs in", out_dir, "\n")
