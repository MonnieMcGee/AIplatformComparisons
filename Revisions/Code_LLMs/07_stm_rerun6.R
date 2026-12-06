# =============================================================================
# 07_stm_rerun6.R
# Structural topic model for the SIX models that were rerun, for the robustness
# comparison with the 15-model analysis. Copy of 02_stm_reanalysis.R with changes
# to the input corpus, the model-count check, the output folders and the K defaults.
# Cleaning, STM settings and diagnostics are unchanged.
#
# Two corpus sources (same six models in both):
#   corpus_source = "rerun"     -> output/corpus_rerun_<item_set>.csv  (written by 06)
#   corpus_source = "original6" -> the six models' ORIGINAL explanations, taken from
#                                  output/corpus_original_<item_set>.csv (written by 01)
#
# item_set:  "lenient" or "strict" for either source; "all" for "rerun" only.
#
# For a like-for-like comparison of original and rerun, the "original6" corpus is
#   (a) restricted to the six rerun models,
#   (b) renumbered to the corrected ACTM numbering used in 06 (original 19 -> 20;
#       original 20, a duplicate of 21, is dropped), and
#   (c) restricted to the items present in the rerun corpus for the same item_set.
#
# Recipe (fresh R session, from the Code-LLMs folder):
#   1. corpus_source <- "rerun"; item_set <- "lenient"; K_final <- NA
#      source("07_stm_rerun6.R")      # stops after the K search; review output
#   2. Choose K_final. Use the SAME K for "original6" and "rerun" within an item set.
#      K_final <- <K>; run_K_search <- FALSE
#      source("07_stm_rerun6.R")                      # rerun
#      corpus_source <- "original6"; source("07_stm_rerun6.R")   # original six
#   3. Run 08_similarity_rerun6.R with the same corpus_source and item_set.
# =============================================================================

library(dplyr)
library(stringr)
library(readr)
library(tidyr)
library(purrr)
library(tibble)
library(stm)
library(ggplot2)

source("00_config.R")     # paths (output_dir)

# -----------------------------------------------------------------------------
# 0. Configuration (EDIT)
# -----------------------------------------------------------------------------
six_models <- c("claude-sonnet-4-6", "gemini-3.1-flash-lite-preview",
                "gpt-5-4", "gpt-5.4-mini", "gpt-5.4-nano", "grok-4.3")

corpus_source   <- if (exists("corpus_source")) corpus_source else "rerun"      # "rerun" or "original6"
item_set        <- if (exists("item_set")) item_set else "lenient"               # "lenient", "strict", or "all" (rerun only)
# Defaults are the primary setting of the 15-model analysis (persona and LaTeX removed)
remove_persona  <- if (exists("remove_persona")) remove_persona else TRUE
remove_latex    <- if (exists("remove_latex")) remove_latex else TRUE
run_tag         <- if (exists("run_tag")) run_tag else ""
# Six models x 38 lenient items is about 228 documents (about 150 strict, about 440 all),
# so K = 14 (used for the 15-model analysis, about 570 documents) is probably too many.
# K = 14 can be run as a sensitivity check by setting K_final <- 14.
K_candidates    <- if (exists("K_candidates")) K_candidates else c(4, 6, 8, 10, 12)
run_K_search    <- if (exists("run_K_search")) run_K_search else TRUE
K_final         <- if (exists("K_final")) K_final else NA
K_stability     <- if (exists("K_stability")) K_stability else c(6, 8, 10)
min_doc_freq    <- 3
n_stability     <- 5
seed_main       <- 2026

stopifnot(corpus_source %in% c("rerun", "original6"),
          item_set %in% c("lenient", "strict", "all"),
          !(corpus_source == "original6" && item_set == "all"))

suffix  <- paste0(if (remove_persona) "_nopersona" else "", if (remove_latex) "_nolatex" else "", run_tag)
out_dir <- file.path(output_dir, paste0("stm6_", corpus_source, "_", item_set, suffix))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 1. Read corpus and build metadata
# -----------------------------------------------------------------------------
rerun_file <- file.path(output_dir, paste0("corpus_rerun_", item_set, ".csv"))

if (corpus_source == "rerun") {
  corpus_raw <- read_csv(rerun_file, show_col_types = FALSE)
} else {
  orig_file <- file.path(output_dir, paste0("corpus_original_", item_set, ".csv"))
  rerun_items <- read_csv(rerun_file, show_col_types = FALSE) %>%
    distinct(Exam, Question) %>% mutate(Question = as.integer(Question))

  corpus_raw <- read_csv(orig_file, show_col_types = FALSE) %>%
    filter(model_folder %in% six_models) %>%
    mutate(Question = as.integer(Question)) %>%
    filter(!(Exam == "ACTM" & Question == 20L)) %>%                    # duplicate of 21, dropped
    mutate(Question = if_else(Exam == "ACTM" & Question == 19L, 20L, Question))  # corrected numbering
  n_before <- nrow(corpus_raw)
  corpus_raw <- semi_join(corpus_raw, rerun_items, by = c("Exam", "Question"))
  cat("Original six: kept", nrow(corpus_raw), "of", n_before,
      "documents (items matched to the rerun corpus)\n")
}

needed <- c("model_folder", "Exam", "Question", "image", "outcome", "explanation_text")
stopifnot(all(needed %in% names(corpus_raw)))

# image may be logical or text ("Yes"/"No") depending on the source
to_logical <- function(x) if (is.logical(x)) x else tolower(as.character(x)) %in% c("true", "yes", "t", "1")

corpus <- corpus_raw %>%
  filter(model_folder %in% six_models) %>%
  mutate(
    Model      = factor(model_folder),
    Exam       = factor(Exam, levels = c("ACTM", "CAOS", "GE")),
    image      = factor(if_else(to_logical(image), "Image", "No image"),
                        levels = c("No image", "Image")),
    outcome    = factor(outcome, levels = c("Correct", "Incorrect", "No conclusion")),
    QuestionID = paste(Exam, "MC", Question, sep = "_")
  )

cat("Source:", corpus_source, "| item set:", item_set,
    "| documents:", nrow(corpus), "| models:", n_distinct(corpus$Model),
    "| questions:", n_distinct(corpus$QuestionID), "\n")
stopifnot(setequal(as.character(unique(corpus$Model)), six_models))   # replaces the 15-model check
corpus %>% count(outcome) %>% print()
corpus %>% count(Model) %>% print()

# -----------------------------------------------------------------------------
# 2. Clean explanation text (identical to 02_stm_reanalysis.R)
# -----------------------------------------------------------------------------
clean_explanation_text <- function(x) {
  x %>%
    str_replace_all("\r\n|\r", "\n") %>%
    str_replace_all("(?m)^#+\\s*", " ") %>%
    str_replace_all("(?i)multiple choice question response", " ") %>%
    str_replace_all("(?i)short answer question response", " ") %>%
    str_replace_all("(?i)final answer", " ") %>%
    str_replace_all("(?i)answer:", " ") %>%
    str_replace_all("(?i)explanation:", " ") %>%
    str_replace_all("(?i)reasoning:", " ") %>%
    str_replace_all("(?i)solution:", " ") %>%
    str_replace_all("(?i)let'?s solve this step by step", " ") %>%
    str_replace_all("(?i)let me work through this", " ") %>%
    str_replace_all("(?i)we need to determine", " ") %>%
    str_replace_all("(?i)the correct answer is", " ") %>%
    str_replace_all("(?i)therefore,? the answer is", " ") %>%
    str_replace_all("(?i)thus,? the answer is", " ") %>%
    str_replace_all("(?i)\\boption\\s+[a-e]\\b", " ") %>%
    str_replace_all("(?i)\\bchoice\\s+[a-e]\\b", " ") %>%
    str_replace_all("(?i)\\banswer\\s+[a-e]\\b", " ") %>%
    str_replace_all("(?m)^\\s*[-*+]\\s+", " ") %>%
    str_replace_all("(?m)^\\s*\\d+\\.\\s+", " ") %>%
    str_replace_all("[`*_]", " ") %>%
    str_replace_all("https?://\\S+|www\\.\\S+", " ") %>%
    str_replace_all("\\s+", " ") %>%
    str_squish()
}

persona_pattern <- "(?i)[^.!?\\n]*\\b(graduate|rigor|high[- ]quality)\\b[^.!?\\n]*[.!?:]?"
strip_persona   <- function(x) str_replace_all(x, persona_pattern, " ")

strip_latex <- function(x) {
  x %>%
    str_replace_all("\\\\\\(|\\\\\\)|\\\\\\[|\\\\\\]", " ") %>%
    str_replace_all("\\\\[A-Za-z]+", " ") %>%
    str_replace_all("\\$", " ")
}

persona_fragments <- corpus %>%
  mutate(fragment = str_extract(explanation_text, persona_pattern)) %>%
  filter(!is.na(fragment)) %>%
  select(Model, Exam, Question, fragment)
write_csv(persona_fragments, file.path(out_dir, "persona_fragments_found.csv"))
cat("Documents containing persona phrasing:", nrow(persona_fragments), "of", nrow(corpus), "\n")

corpus <- corpus %>%
  mutate(
    explanation_clean = clean_explanation_text(
      explanation_text %>%
        { if (remove_persona) strip_persona(.) else . } %>%
        { if (remove_latex) strip_latex(.) else . }) %>%
      str_replace_all("[“”‘’]", "'") %>%
      str_replace_all("\\b\\w*'ll\\b", " ") %>%
      str_replace_all("\\b\\w*n't\\b", " not ") %>%
      str_replace_all("(?<=\\s)-(?=\\w)", " ") %>%
      str_replace_all("\\s+", " ") %>%
      str_squish(),
    n_words_raw   = str_count(explanation_text, "\\S+"),
    n_words_clean = str_count(explanation_clean, "\\S+")
  )

corpus %>%
  summarise(n_docs = n(),
            n_empty_clean = sum(explanation_clean == "" | is.na(explanation_clean)),
            mean_words_raw = mean(n_words_raw), mean_words_clean = mean(n_words_clean)) %>%
  print()

stopifnot(sum(corpus$explanation_clean == "" | is.na(corpus$explanation_clean)) == 0)

# Shared by 08_similarity_rerun6.R, so both analyses use identical text
saveRDS(corpus, file.path(out_dir, paste0("corpus_clean_", item_set, ".rds")))

# -----------------------------------------------------------------------------
# 3. STM preprocessing
# -----------------------------------------------------------------------------
custom_stopwords <- c("a", "b", "c", "d", "e", "frac", "we", "i",
                      "this", "would", "also", "alreadi", "alright")

processed <- textProcessor(
  documents = corpus$explanation_clean,
  metadata  = corpus,
  lowercase = TRUE,
  removestopwords = TRUE,
  customstopwords = custom_stopwords,
  removenumbers = TRUE,
  removepunctuation = TRUE,
  stem = TRUE,
  wordLengths = c(3, Inf)
)

out <- prepDocuments(processed$documents, processed$vocab, processed$meta,
                     lower.thresh = min_doc_freq)

docs  <- out$documents
vocab <- out$vocab
meta  <- out$meta
cat("Documents kept:", length(docs), "| vocabulary:", length(vocab),
    "| documents removed:", length(out$docs.removed), "\n")

prev_formula <- ~ Model + Exam + image

# -----------------------------------------------------------------------------
# 4. Search K, and check stability across random initializations
# -----------------------------------------------------------------------------
if (run_K_search) {
  set.seed(seed_main)
  k_result <- searchK(documents = docs, vocab = vocab, K = K_candidates,
                      prevalence = prev_formula, data = meta, init.type = "Spectral")

  k_table <- as.data.frame(lapply(k_result$results, unlist))
  print(k_table)
  write_csv(k_table, file.path(out_dir, "searchK_results.csv"))
  pdf(file.path(out_dir, "searchK_diagnostics.pdf"), width = 8, height = 6)
  plot(k_result)
  dev.off()
}

fit_stm <- function(K, seed, init = "Spectral") {
  stm(documents = docs, vocab = vocab, K = K, prevalence = prev_formula,
      data = meta, init.type = init, seed = seed, max.em.its = 100, verbose = FALSE)
}

topic_alignment <- function(m1, m2) {
  b1 <- exp(m1$beta$logbeta[[1]]); b2 <- exp(m2$beta$logbeta[[1]])
  C <- cor(t(b1), t(b2))
  mean(c(apply(C, 1, max), apply(C, 2, max)))
}

if (run_K_search) {
  stability <- map_dfr(K_stability, function(K) {
    fits <- map(seq_len(n_stability), ~ fit_stm(K, seed = seed_main + .x, init = "Random"))
    prs  <- combn(n_stability, 2)
    al   <- map_dbl(seq_len(ncol(prs)), ~ topic_alignment(fits[[prs[1, .x]]], fits[[prs[2, .x]]]))
    tibble(K = K, n_fits = n_stability, mean_alignment = mean(al), min_alignment = min(al))
  })
  print(stability)
  write_csv(stability, file.path(out_dir, "stability_across_initializations.csv"))
}

if (is.na(K_final)) {
  stop("Review searchK_results.csv, searchK_diagnostics.pdf and ",
       "stability_across_initializations.csv, set K_final, then re-run from the top ",
       "(with run_K_search <- FALSE). Use the same K_final for corpus_source 'original6' and 'rerun'.")
}

# -----------------------------------------------------------------------------
# 5. Final model and topic inspection
# -----------------------------------------------------------------------------
stm_final <- fit_stm(K_final, seed = seed_main, init = "Spectral")
saveRDS(stm_final, file.path(out_dir, "stm_final.rds"))

rand_fits  <- map(seq_len(n_stability), ~ fit_stm(K_final, seed = seed_main + .x, init = "Random"))
b_final    <- exp(stm_final$beta$logbeta[[1]])
best_match <- sapply(rand_fits, function(f)
  apply(cor(t(b_final), t(exp(f$beta$logbeta[[1]]))), 1, max))
topic_stability <- tibble(Topic = seq_len(K_final),
                          mean_best_corr = rowMeans(best_match),
                          min_best_corr  = apply(best_match, 1, min))
print(topic_stability, n = Inf)
write_csv(topic_stability, file.path(out_dir, "topic_stability.csv"))

lab   <- labelTopics(stm_final, n = 12)
words <- tibble(
  Topic        = seq_len(K_final),
  Highest_Prob = apply(lab$prob, 1, paste, collapse = ", "),
  FREX         = apply(lab$frex, 1, paste, collapse = ", ")
)

thoughts <- findThoughts(stm_final, texts = meta$explanation_clean, n = 3)
examples <- map_dfr(seq_len(K_final), function(k) {
  tibble(Topic = k, Example = str_trunc(thoughts$docs[[k]], 500))
}) %>%
  group_by(Topic) %>% mutate(i = row_number()) %>% ungroup() %>%
  pivot_wider(names_from = i, values_from = Example, names_prefix = "Example_")

review_table <- words %>% left_join(examples, by = "Topic") %>% mutate(Proposed_Label = "")
write_csv(review_table, file.path(out_dir, "topic_review_table.csv"))

# Optional: save labels as <out_dir>/topic_labels.csv with columns Topic, Label, Short
label_file <- file.path(out_dir, "topic_labels.csv")
labels <- if (file.exists(label_file)) read_csv(label_file, show_col_types = FALSE) else
  tibble(Topic = seq_len(K_final), Label = paste("Topic", seq_len(K_final)),
         Short = paste("T", seq_len(K_final)))
stopifnot(nrow(labels) == K_final)

# -----------------------------------------------------------------------------
# 6. Document-topic proportions, question validation
# -----------------------------------------------------------------------------
theta <- as.data.frame(stm_final$theta)
colnames(theta) <- paste0("Topic_", seq_len(K_final))
doc_topics <- bind_cols(meta, theta)

question_topics <- doc_topics %>%
  group_by(Exam, Question, QuestionID) %>%
  summarise(across(starts_with("Topic_"), mean), .groups = "drop")

question_topics_long <- question_topics %>%
  pivot_longer(starts_with("Topic_"), names_to = "Topic", values_to = "Mean_Probability") %>%
  mutate(Topic = as.integer(str_remove(Topic, "Topic_")))

topic_validation <- question_topics_long %>%
  filter(Mean_Probability >= 0.25) %>%
  group_by(Topic) %>%
  summarise(N_questions = n(), N_exams = n_distinct(Exam),
            Questions = paste(QuestionID, collapse = "; "), .groups = "drop") %>%
  right_join(tibble(Topic = seq_len(K_final)), by = "Topic") %>%
  mutate(across(c(N_questions, N_exams), ~ replace_na(.x, 0L))) %>%
  left_join(labels, by = "Topic") %>%
  arrange(Topic)
print(topic_validation, n = Inf)
write_csv(topic_validation, file.path(out_dir, "topic_validation_threshold_25.csv"))

# -----------------------------------------------------------------------------
# 7. How much of topic prevalence is the question, and how much is the model?
# -----------------------------------------------------------------------------
var_decomp <- map_dfr(seq_len(K_final), function(k) {
  d <- doc_topics %>% mutate(y = .data[[paste0("Topic_", k)]])
  m_q   <- lm(y ~ QuestionID, data = d)
  m_m   <- lm(y ~ Model, data = d)
  m_qm  <- lm(y ~ QuestionID + Model, data = d)
  r2_q  <- summary(m_q)$r.squared
  r2_m  <- summary(m_m)$r.squared
  r2_qm <- summary(m_qm)$r.squared
  tibble(Topic = k, R2_question = r2_q, R2_model = r2_m,
         R2_question_plus_model = r2_qm, R2_model_added_to_question = r2_qm - r2_q,
         p_model_given_question = anova(m_q, m_qm)$`Pr(>F)`[2])
}) %>%
  mutate(p_model_given_question_BH = p.adjust(p_model_given_question, method = "BH"))
print(var_decomp %>% summarise(across(-c(Topic, starts_with("p_")), mean)))
print(var_decomp %>% select(Topic, R2_model_added_to_question, p_model_given_question,
                            p_model_given_question_BH), n = Inf)
write_csv(var_decomp, file.path(out_dir, "variance_decomposition_by_topic.csv"))

# -----------------------------------------------------------------------------
# 8. Estimated model effects and heatmaps
# -----------------------------------------------------------------------------
effects <- estimateEffect(seq_len(K_final) ~ Model + Exam + image,
                          stmobj = stm_final, metadata = meta, uncertainty = "Global")
saveRDS(effects, file.path(out_dir, "topic_effects.rds"))

short_label <- setNames(labels$Short, labels$Topic)

topic_by_model <- doc_topics %>%
  group_by(Model) %>%
  summarise(across(starts_with("Topic_"), mean), .groups = "drop") %>%
  pivot_longer(starts_with("Topic_"), names_to = "Topic", values_to = "Mean_Prevalence") %>%
  mutate(Topic_Num = as.integer(str_remove(Topic, "Topic_")),
         Topic_Label = short_label[as.character(Topic_Num)])

topic_by_model_centered <- doc_topics %>%
  group_by(QuestionID) %>%
  mutate(across(starts_with("Topic_"), ~ .x - mean(.x))) %>%
  group_by(Model) %>%
  summarise(across(starts_with("Topic_"), mean), .groups = "drop") %>%
  pivot_longer(starts_with("Topic_"), names_to = "Topic", values_to = "Deviation") %>%
  mutate(Topic_Num = as.integer(str_remove(Topic, "Topic_")),
         Topic_Label = short_label[as.character(Topic_Num)])

write_csv(topic_by_model, file.path(out_dir, "topic_by_model_mean.csv"))
write_csv(topic_by_model_centered, file.path(out_dir, "topic_by_model_within_question.csv"))

ggplot(topic_by_model, aes(Topic_Label, Model, fill = Mean_Prevalence)) +
  geom_tile() + scale_fill_viridis_c(name = "Mean\nprevalence", option = "C") +
  labs(x = "STM topic", y = "Model", title = "Mean STM topic prevalence by LLM") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
ggsave(file.path(out_dir, "figure_topic_prevalence_by_model.pdf"), width = 10, height = 6)

# Color-blind-safe diverging scale (Okabe-Ito blue to orange) with the signed value
# printed in each cell, so the sign is still readable in black and white.
dev_df <- topic_by_model_centered %>% mutate(Deviation_pp = 100 * Deviation)   # percentage points
dev_lim <- max(abs(dev_df$Deviation_pp))
ggplot(dev_df, aes(Topic_Label, Model, fill = Deviation_pp)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%+.1f", Deviation_pp),
                colour = Deviation_pp < -0.55 * dev_lim), size = 2.8) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +
  scale_fill_gradient2(name = "Deviation\n(percentage\npoints)",
                       low = "#0072B2", mid = "white", high = "#E69F00",
                       midpoint = 0, limits = c(-dev_lim, dev_lim)) +
  labs(x = "STM topic", y = "Model",
       title = "Topic prevalence relative to the question average") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
ggsave(file.path(out_dir, "figure_topic_prevalence_within_question.pdf"), width = 10, height = 6)

cat("\nDone. Outputs in", out_dir, "\n")
