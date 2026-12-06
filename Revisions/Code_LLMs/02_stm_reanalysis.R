# =============================================================================
# 02_stm_reanalysis.R
# Structural topic model on the retained MC explanations (15 original models).
# Input: output/corpus_original_<set>.csv
# written by 01_read_score_explanations.R (no-response documents already dropped).
#
# Run once with item_set <- "lenient" (primary) and once with "strict" (sensitivity).
# Workflow: run to the K search -> inspect -> set K_final -> run the rest.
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
# Reference settings
# item_set <- "lenient"
# remove_persona <- TRUE
# remove_latex <- TRUE
# K_final <- 14
# run_K_search <- FALSE

# For the K = 12 sensitivity, restart and repeat with 
# K_final <- 12
# item_set <- "lenient"
# remove_persona <- TRUE
# remove_latex <- TRUE
# run_K_search <- FALSE
# run_tag <- "_K12" 
# so it writes to its own folder.
# -----------------------------------------------------------------------------
# 0. Configuration (EDIT)
# -----------------------------------------------------------------------------
item_set        <- if (exists("item_set")) item_set else "lenient"            # "lenient" or "strict"
remove_persona  <- if (exists("remove_persona")) remove_persona else FALSE                # TRUE strips sentences mentioning "graduate" (persona phrasing) before cleaning
remove_latex    <- if (exists("remove_latex")) remove_latex else FALSE                # TRUE strips LaTeX markup (\\frac, \\cdot, $...$) before cleaning
run_tag        <- if (exists("run_tag")) run_tag else ""   # e.g. "_K8" to keep a sensitivity run in its own folder
K_candidates    <- if (exists("K_candidates")) K_candidates else c(4, 6, 8, 10, 12, 14)  # ~570 docs (lenient) / ~375 (strict): K = 20 is too many
run_K_search    <- if (exists("run_K_search")) run_K_search else TRUE                 # FALSE skips the K search and the stability check (K already chosen)
K_final         <- if (exists("K_final")) K_final else NA                   # set after reviewing the K search and stability
K_stability     <- if (exists("K_stability")) K_stability else c(10, 12, 14)         # shortlist from the K search to check for stability
min_doc_freq    <- 3                    # a word must appear in >= this many documents
n_stability     <- 5                    # random-initialization fits per K for stability
seed_main       <- 2026

corpus_file <- file.path(output_dir, paste0("corpus_original_", item_set, ".csv"))
suffix      <- paste0(if (remove_persona) "_nopersona" else "", if (remove_latex) "_nolatex" else "", run_tag)
out_dir     <- file.path(output_dir, paste0("stm_", item_set, suffix))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 1. Read corpus and build metadata
# -----------------------------------------------------------------------------
corpus <- read_csv(corpus_file, show_col_types = FALSE) %>%
  mutate(
    Model      = factor(model_folder),
    Exam       = factor(Exam, levels = c("ACTM", "CAOS", "GE")),
    image      = factor(if_else(image, "Image", "No image"),
                        levels = c("No image", "Image")),
    outcome    = factor(outcome, levels = c("Correct", "Incorrect", "No conclusion")),
    QuestionID = paste(Exam, "MC", Question, sep = "_")
  )

cat("Documents:", nrow(corpus), "| models:", n_distinct(corpus$Model),
    "| questions:", n_distinct(corpus$QuestionID), "\n")
corpus %>% count(outcome) %>% print()

# -----------------------------------------------------------------------------
# 2. Clean explanation text (same rules as the original analysis)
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

# Persona phrasing ("as a graduate statistics student ...") is echoed by some models
# and not others. This removes any sentence or line fragment containing "graduate",
# "rigor" or "high-quality" (e.g. "Alright, let's tackle this question with the rigor it deserves.").
# Audit the removed fragments in persona_fragments_found.csv.
persona_pattern <- "(?i)[^.!?\\n]*\\b(graduate|rigor|high[- ]quality)\\b[^.!?\\n]*[.!?:]?"
strip_persona   <- function(x) str_replace_all(x, persona_pattern, " ")

# LaTeX commands such as \frac and \cdot survive punctuation removal as the words
# "frac" and "cdot", so models that write equations in LaTeX look different for
# formatting reasons. This strips the commands, \( \) \[ \] delimiters and $ signs.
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
persona_fragments %>% slice_sample(n = min(10, nrow(persona_fragments))) %>% print()

corpus <- corpus %>%
  mutate(
    explanation_clean = clean_explanation_text(
      explanation_text %>%
        { if (remove_persona) strip_persona(.) else . } %>%
        { if (remove_latex) strip_latex(.) else . }) %>%
      str_replace_all("[\u201c\u201d\u2018\u2019]", "'") %>%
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

# Shared by the similarity script, so both analyses use identical text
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

prev_formula <- ~ Model + Exam + image   # prevalence covariates (qtype dropped: MC only)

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

# Alignment between two fits: mean over topics of the best topic-word correlation
# with the other fit, averaged over both directions (1 = identical topics)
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
       "stability_across_initializations.csv, set K_final, then re-run from the top.")
}

# -----------------------------------------------------------------------------
# 5. Final model and topic inspection
# -----------------------------------------------------------------------------
stm_final <- fit_stm(K_final, seed = seed_main, init = "Spectral")
saveRDS(stm_final, file.path(out_dir, "stm_final.rds"))

# Topic-level stability: for each topic in the final model, the best topic-word
# correlation with any topic in each random-start fit (1 = reproduced exactly)
rand_fits  <- map(seq_len(n_stability), ~ fit_stm(K_final, seed = seed_main + .x, init = "Random"))
b_final    <- exp(stm_final$beta$logbeta[[1]])
best_match <- sapply(rand_fits, function(f)
  apply(cor(t(b_final), t(exp(f$beta$logbeta[[1]]))), 1, max))   # topics x fits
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

# Fill in labels after inspecting topic_review_table.csv, save as
# output/stm_<set>/topic_labels.csv with columns Topic, Label, Short
label_file <- file.path(out_dir, "topic_labels.csv")
labels <- if (file.exists(label_file)) read_csv(label_file, show_col_types = FALSE) else
  tibble(Topic = seq_len(K_final), Label = paste("Topic", seq_len(K_final)),
         Short = paste("T", seq_len(K_final)))
stopifnot(nrow(labels) == K_final)

# -----------------------------------------------------------------------------
# 6. Document-topic proportions, question validation (Table 4 style)
# -----------------------------------------------------------------------------
theta <- as.data.frame(stm_final$theta)
colnames(theta) <- paste0("Topic_", seq_len(K_final))
doc_topics <- bind_cols(meta, theta)

share <- doc_topics %>%
  group_by(QuestionID) %>%
  summarise(across(starts_with("Topic_"), sum), .groups = "drop") %>%
  pivot_longer(starts_with("Topic_"), names_to = "Topic", values_to = "mass") %>%
  group_by(Topic) %>%
  mutate(share = mass / sum(mass)) %>%
  arrange(Topic, desc(share)) %>%
  summarise(top_question = QuestionID[1], top_share = share[1],
            n_for_80pct = which(cumsum(share) >= 0.8)[1], .groups = "drop") %>%
  mutate(Topic_Num = as.integer(str_remove(Topic, "Topic_"))) %>%
  arrange(Topic_Num)
print(share, n = Inf)
write_csv(share, file.path(out_dir, "topic_question_concentration.csv"))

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
#    R2 from document-level regressions of each topic proportion.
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
         p_model_given_question = anova(m_q, m_qm)$`Pr(>F)`[2])   # F-test: does model add to question?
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

# -----------------------------------------------------------------------------
# 1. Content order. Edit group membership if the topic labels change.
#    Used only when every Short label in topic_labels.csv appears exactly once here;
#    otherwise the code below falls back to topic-number order.
# -----------------------------------------------------------------------------
content_groups <- list(
  "Descriptive statistics and graphs"      = c("Shape", "Routes", "Freq table", "Scatter"),
  "Probability and sampling distributions" = c("Z calc", "Simulation", "Samp var"),
  "Study design and sampling"              = c("Samp/Bias", "Param/Design", "Causal/Exp"),
  "Statistical inference"                  = c("Hyp tests", "P/CI"),
  "Association, risk and regression"       = c("Regression", "Seatbelt")
)
content_order <- unlist(content_groups, use.names = FALSE)

# The content order applies only when topic_labels.csv holds the reference K = 14 labels.
# For any other run (other settings, default "T 1" labels) fall back to topic-number order
# with no group dividers, so the pipeline never stops here.
use_content_order <- !anyDuplicated(content_order) && setequal(content_order, labels$Short)
if (use_content_order) {
  group_breaks <- head(cumsum(lengths(content_groups)), -1) + 0.5   # boundaries between groups
} else {
  message("Topic labels differ from the reference K=14 set; ",
          "using topic-number order and no group dividers.")
  content_order <- labels$Short[order(labels$Topic)]
  group_breaks  <- numeric(0)
}

# Axis labels: topic number + short label, in plotting order
num_label         <- setNames(paste0(labels$Topic, ". ", labels$Short), labels$Short)
content_order_num <- unname(num_label[content_order])

# -----------------------------------------------------------------------------
# 2. Topics with a corrected model effect get an asterisk
# -----------------------------------------------------------------------------
sig_topics <- var_decomp %>%
  filter(p_model_given_question_BH < 0.05) %>%
  pull(Topic)
sig_short <- unname(short_label[as.character(sig_topics)])
cat("Topics with a BH-corrected model effect:", paste(sig_short, collapse = ", "), "\n")

sig_label  <- unname(num_label[sig_short])
axis_label <- function(x) ifelse(x %in% sig_label, paste0(x, "*"), x)

# -----------------------------------------------------------------------------
# 3. Heatmap data
# -----------------------------------------------------------------------------
topic_by_model <- doc_topics %>%
  group_by(Model) %>%
  summarise(across(starts_with("Topic_"), mean), .groups = "drop") %>%
  pivot_longer(starts_with("Topic_"), names_to = "Topic", values_to = "Mean_Prevalence") %>%
  mutate(Topic_Num   = as.integer(str_remove(Topic, "Topic_")),
         Topic_Label = factor(unname(num_label[short_label[as.character(Topic_Num)]]),
                              levels = content_order_num))

# Prevalence relative to the question average: removes question content so that
# what remains is how a model departs from the other models on the same question
topic_by_model_centered <- doc_topics %>%
  group_by(QuestionID) %>%
  mutate(across(starts_with("Topic_"), ~ .x - mean(.x))) %>%
  group_by(Model) %>%
  summarise(across(starts_with("Topic_"), mean), .groups = "drop") %>%
  pivot_longer(starts_with("Topic_"), names_to = "Topic", values_to = "Deviation") %>%
  mutate(Topic_Num   = as.integer(str_remove(Topic, "Topic_")),
         Topic_Label = factor(unname(num_label[short_label[as.character(Topic_Num)]]),
                              levels = content_order_num))

write_csv(topic_by_model,          file.path(out_dir, "topic_by_model_mean.csv"))
write_csv(topic_by_model_centered, file.path(out_dir, "topic_by_model_within_question.csv"))

# -----------------------------------------------------------------------------
# 4. Figures
# -----------------------------------------------------------------------------
heat_layers <- list(
  geom_vline(xintercept = group_breaks, colour = "grey30", linewidth = 0.3),
  scale_x_discrete(labels = axis_label),
  theme_minimal(base_size = 11),
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank(),
        plot.title = element_text(hjust = 0.5),
        legend.position = "top",
        legend.key.width = unit(2.5, "cm"),
        legend.key.height = unit(0.35, "cm"))
)

# Raw mean prevalence (cividis)
ggplot(topic_by_model, aes(Topic_Label, Model, fill = Mean_Prevalence)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_c(name = NULL, option = "E") +
  labs(x = "STM topic", y = "Model", title = "Mean STM topic prevalence by LLM") +
  heat_layers
ggsave(file.path(out_dir, "figure_topic_prevalence_by_model.pdf"), width = 10, height = 6)

# Prevalence relative to the question average (PuOr; white = the question average)
dev_lim <- max(abs(topic_by_model_centered$Deviation))
ggplot(topic_by_model_centered, aes(Topic_Label, Model, fill = Deviation)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_distiller(palette = "PuOr", direction = 1, limits = c(-dev_lim, dev_lim), name = NULL) +
  labs(x = "STM topic", y = "Model",
       title = "Topic prevalence relative to the question average") +
  heat_layers
ggsave(file.path(out_dir, "figure_topic_prevalence_within_question.pdf"), width = 10, height = 6)

cat("\nDone. Outputs in", out_dir, "\n")
