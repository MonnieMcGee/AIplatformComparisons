# =============================================================================
# 09_compare_original_rerun6.R
# Compares the ORIGINAL runs and the RERUNS of the same six models, using the
# outputs of 07_stm_rerun6.R and 08_similarity_rerun6.R.
#
# Run 07 and 08 first for BOTH corpus_source = "original6" and "rerun", with the
# same item_set, persona/LaTeX settings and (for 07) the same K_final.
# Run this script once per item_set ("lenient" is the like-for-like comparison).
#
# What it compares (original vs rerun, same models, same items):
#   1. The 15 model-pair similarities (correlation, mean absolute difference, and a
#      Mantel-style permutation test over the six model labels)
#   2. Each model's mean similarity to the other five
#   3. Question-level mean similarity (25 to 38 questions)
#   4. Pair x question similarities, raw and with the question mean removed
#   5. Topic structure: R2 of question and of model, number of topics with a model
#      effect, topic stability, and alignment of the two topic models
#   6. Mean explanation length per model
#
# Interpretation: both runs are single draws, so any difference mixes run-to-run
# variability and model drift. Judge the size of the differences against the spread
# between models and, if available, against repeated-run variability.
# =============================================================================

library(dplyr)
library(stringr)
library(readr)
library(tidyr)
library(purrr)
library(tibble)
library(ggplot2)

source("00_config.R")     # paths (output_dir)

# -----------------------------------------------------------------------------
# 0. Configuration (EDIT)
# -----------------------------------------------------------------------------
item_set       <- if (exists("item_set")) item_set else "lenient"      # "lenient" or "strict"
remove_persona <- if (exists("remove_persona")) remove_persona else TRUE
remove_latex   <- if (exists("remove_latex")) remove_latex else TRUE
stm_tag        <- if (exists("stm_tag")) stm_tag else ""   # run_tag used in 07 (both sources)
sim_tag        <- if (exists("sim_tag")) sim_tag else ""   # run_tag used in 08, e.g. "_T50" (both sources)
n_perm         <- 10000
seed           <- 2026

stopifnot(item_set %in% c("lenient", "strict"))

base_suffix <- paste0(if (remove_persona) "_nopersona" else "", if (remove_latex) "_nolatex" else "")
stm_dir <- function(src) file.path(output_dir, paste0("stm6_", src, "_", item_set, base_suffix, stm_tag))
sim_dir <- function(src) file.path(output_dir, paste0("similarity6_", src, "_", item_set, base_suffix, sim_tag))
out_dir <- file.path(output_dir, paste0("compare6_", item_set, base_suffix, stm_tag, sim_tag))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

rd <- function(dir, f) {
  p <- file.path(dir, f)
  if (!file.exists(p)) stop("Missing file: ", p, "\nRun 07/08 for both sources first.")
  read_csv(p, show_col_types = FALSE)
}

# -----------------------------------------------------------------------------
# 1. Model-pair similarities (15 pairs)
# -----------------------------------------------------------------------------
pairs <- inner_join(
  rd(sim_dir("original6"), "model_pair_similarity.csv") %>%
    rename(sim_orig = Mean_Similarity, n_orig = N_pairs),
  rd(sim_dir("rerun"), "model_pair_similarity.csv") %>%
    rename(sim_new = Mean_Similarity, n_new = N_pairs),
  by = c("Model_A", "Model_B")) %>%
  mutate(diff = sim_new - sim_orig)
stopifnot(nrow(pairs) == 15)
write_csv(pairs, file.path(out_dir, "pair_similarity_comparison.csv"))

cor_pair_pearson  <- cor(pairs$sim_orig, pairs$sim_new)
cor_pair_spearman <- cor(pairs$sim_orig, pairs$sim_new, method = "spearman")
mean_abs_diff     <- mean(abs(pairs$diff))
mean_diff         <- mean(pairs$diff)
sd_pair_orig      <- sd(pairs$sim_orig)     # spread between model pairs, for scale

# Mantel-style test: permute the six model labels of one similarity matrix
read_matrix <- function(dir) {
  m <- as.matrix(read.csv(file.path(dir, "model_similarity_matrix.csv"),
                          row.names = 1, check.names = FALSE))
  m[order(rownames(m)), order(colnames(m))]
}
M_o <- read_matrix(sim_dir("original6")); M_n <- read_matrix(sim_dir("rerun"))
stopifnot(identical(rownames(M_o), rownames(M_n)))
up <- upper.tri(M_o)
obs_r <- cor(M_o[up], M_n[up])
set.seed(seed)
perm_r <- replicate(n_perm, { p <- sample(nrow(M_n)); cor(M_o[up], M_n[p, p][up]) })
mantel_p <- (1 + sum(perm_r >= obs_r)) / (n_perm + 1)

# -----------------------------------------------------------------------------
# 2. Each model's mean similarity to the other five
# -----------------------------------------------------------------------------
model_mean <- tibble(Model = rownames(M_o),
                     sim_orig = (rowSums(M_o) - 1) / (nrow(M_o) - 1),
                     sim_new  = (rowSums(M_n) - 1) / (nrow(M_n) - 1)) %>%
  mutate(diff = sim_new - sim_orig,
         rank_orig = rank(-sim_orig), rank_new = rank(-sim_new))
write_csv(model_mean, file.path(out_dir, "model_mean_similarity_comparison.csv"))
cor_model_spearman <- cor(model_mean$sim_orig, model_mean$sim_new, method = "spearman")

# -----------------------------------------------------------------------------
# 3. Question-level mean similarity
# -----------------------------------------------------------------------------
questions <- inner_join(
  rd(sim_dir("original6"), "question_similarity_summary.csv") %>%
    select(Exam, Question, QuestionID, sim_orig = Mean_Similarity),
  rd(sim_dir("rerun"), "question_similarity_summary.csv") %>%
    select(QuestionID, sim_new = Mean_Similarity),
  by = "QuestionID") %>%
  mutate(diff = sim_new - sim_orig)
write_csv(questions, file.path(out_dir, "question_similarity_comparison.csv"))
cor_question_pearson  <- cor(questions$sim_orig, questions$sim_new)
cor_question_spearman <- cor(questions$sim_orig, questions$sim_new, method = "spearman")

# -----------------------------------------------------------------------------
# 4. Pair x question similarities (not independent: pairs share models)
# -----------------------------------------------------------------------------
pq <- function(src) {
  rd(sim_dir(src), "pairwise_similarity_by_question.csv") %>%
    mutate(Model_A = pmin(Model_1, Model_2), Model_B = pmax(Model_1, Model_2)) %>%
    select(QuestionID, Model_A, Model_B, Similarity)
}
pq_both <- inner_join(pq("original6"), pq("rerun"),
                      by = c("QuestionID", "Model_A", "Model_B"),
                      suffix = c("_orig", "_new")) %>%
  group_by(QuestionID) %>%
  mutate(orig_c = Similarity_orig - mean(Similarity_orig),     # question mean removed
         new_c  = Similarity_new  - mean(Similarity_new)) %>%
  ungroup()
cor_pq_raw      <- cor(pq_both$Similarity_orig, pq_both$Similarity_new)
cor_pq_centered <- cor(pq_both$orig_c, pq_both$new_c)

# -----------------------------------------------------------------------------
# 5. Topic structure
# -----------------------------------------------------------------------------
topic_summary <- map_dfr(c(original6 = "original6", rerun = "rerun"), function(src) {
  vd <- rd(stm_dir(src), "variance_decomposition_by_topic.csv")
  ts <- rd(stm_dir(src), "topic_stability.csv")
  tibble(K = nrow(vd),
         mean_R2_question     = mean(vd$R2_question),
         mean_R2_model_only   = mean(vd$R2_model),
         mean_R2_model_added  = mean(vd$R2_model_added_to_question),
         n_topics_model_effect_BH = sum(vd$p_model_given_question_BH < 0.05),
         mean_topic_stability = mean(ts$mean_best_corr),
         min_topic_stability  = min(ts$mean_best_corr))
}, .id = "Source")
print(topic_summary)
write_csv(topic_summary, file.path(out_dir, "topic_summary_comparison.csv"))
if (n_distinct(topic_summary$K) > 1)
  warning("The two topic models have different K; use the same K_final for a fair comparison.")

# Alignment of the two topic models: for each topic, the best topic-word correlation
# with any topic in the other model, over the shared vocabulary. Compare with
# mean_topic_stability above, which is the same measure between random-start refits
# of ONE model on ONE corpus.
m_o <- readRDS(file.path(stm_dir("original6"), "stm_final.rds"))
m_n <- readRDS(file.path(stm_dir("rerun"), "stm_final.rds"))
shared <- intersect(m_o$vocab, m_n$vocab)
b_o <- exp(m_o$beta$logbeta[[1]])[, match(shared, m_o$vocab), drop = FALSE]
b_n <- exp(m_n$beta$logbeta[[1]])[, match(shared, m_n$vocab), drop = FALSE]
C <- cor(t(b_o), t(b_n))                       # topics(original) x topics(rerun)
topic_alignment <- bind_rows(
  tibble(Direction = "original -> rerun", Topic = seq_len(nrow(C)),
         best_corr = apply(C, 1, max), matched_topic = apply(C, 1, which.max)),
  tibble(Direction = "rerun -> original", Topic = seq_len(ncol(C)),
         best_corr = apply(C, 2, max), matched_topic = apply(C, 2, which.max)))
write_csv(topic_alignment, file.path(out_dir, "topic_alignment.csv"))
mean_alignment <- mean(topic_alignment$best_corr)
cat("Shared vocabulary:", length(shared), "of", length(m_o$vocab), "(original) and",
    length(m_n$vocab), "(rerun) | mean topic alignment:", round(mean_alignment, 3), "\n")

# -----------------------------------------------------------------------------
# 6. Explanation length by model
# -----------------------------------------------------------------------------
len <- function(src) {
  readRDS(file.path(stm_dir(src), paste0("corpus_clean_", item_set, ".rds"))) %>%
    group_by(Model = as.character(Model)) %>%
    summarise(mean_words = mean(n_words_clean), sd_words = sd(n_words_clean),
              n_docs = n(), .groups = "drop")
}
length_cmp <- inner_join(len("original6"), len("rerun"), by = "Model",
                         suffix = c("_orig", "_new")) %>%
  mutate(ratio_new_to_orig = mean_words_new / mean_words_orig)
write_csv(length_cmp, file.path(out_dir, "length_by_model_comparison.csv"))
print(length_cmp)

# -----------------------------------------------------------------------------
# 7. One-row summary and figures
# -----------------------------------------------------------------------------
summary_row <- tibble(
  item_set = item_set,
  cor_pair_pearson = cor_pair_pearson, cor_pair_spearman = cor_pair_spearman,
  mantel_p_one_sided = mantel_p,
  mean_abs_diff_pair = mean_abs_diff, mean_diff_pair_new_minus_orig = mean_diff,
  sd_pair_similarity_orig = sd_pair_orig,
  cor_model_mean_spearman = cor_model_spearman,
  cor_question_pearson = cor_question_pearson, cor_question_spearman = cor_question_spearman,
  n_questions = nrow(questions),
  cor_pair_by_question_raw = cor_pq_raw, cor_pair_by_question_centered = cor_pq_centered,
  mean_topic_alignment = mean_alignment,
  mean_topic_stability_orig = topic_summary$mean_topic_stability[topic_summary$Source == "original6"],
  mean_topic_stability_new  = topic_summary$mean_topic_stability[topic_summary$Source == "rerun"],
  mean_R2_question_orig = topic_summary$mean_R2_question[topic_summary$Source == "original6"],
  mean_R2_question_new  = topic_summary$mean_R2_question[topic_summary$Source == "rerun"],
  mean_length_ratio_new_to_orig = mean(length_cmp$ratio_new_to_orig)
)
print(t(summary_row))
write_csv(summary_row, file.path(out_dir, "comparison_summary.csv"))

lim <- range(c(pairs$sim_orig, pairs$sim_new))
ggplot(pairs, aes(sim_orig, sim_new)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60") +
  geom_point(size = 2.5) +
  coord_equal(xlim = lim, ylim = lim) +
  labs(x = "Original run: mean pair similarity", y = "Rerun: mean pair similarity",
       title = "Model-pair similarity, original vs rerun (same six models)") +
  theme_minimal(base_size = 12)
ggsave(file.path(out_dir, "figure_pair_similarity_orig_vs_rerun.pdf"), width = 6, height = 6)

qlim <- range(c(questions$sim_orig, questions$sim_new))
ggplot(questions, aes(sim_orig, sim_new, colour = Exam, shape = Exam)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60") +
  geom_point(size = 2.6) +
  scale_colour_manual(values = c(ACTM = "#E69F00", CAOS = "#0072B2", GE = "#009E73")) +  # Okabe-Ito
  scale_shape_manual(values = c(ACTM = 16, CAOS = 17, GE = 15)) +                         # distinct in black and white
  coord_equal(xlim = qlim, ylim = qlim) +
  labs(x = "Original run: question mean similarity", y = "Rerun: question mean similarity",
       title = "Question-level similarity, original vs rerun") +
  theme_minimal(base_size = 12)
ggsave(file.path(out_dir, "figure_question_similarity_orig_vs_rerun.pdf"), width = 6.5, height = 6)

cat("\nDone. Outputs in", out_dir, "\n")
