# =============================================================================
# 03_similarity_reanalysis.R
# TF-IDF cosine similarity of explanations (15 original models, retained MC items).
# Adapted from semanticSimilarity.R and semanticSimilarityInference.R.
# Input: the cleaned corpus saved by 02_stm_reanalysis.R, so the similarity
# analysis uses exactly the same text and documents as the STM.
#
# Run once with item_set <- "lenient" (primary) and once with "strict" (sensitivity).
# =============================================================================

library(dplyr)
library(stringr)
library(tidyr)
library(purrr)
library(tibble)
library(readr)
library(ggplot2)
library(quanteda)
library(Matrix)

source("00_config.R")     # paths (output_dir)

# -----------------------------------------------------------------------------
# 0. Configuration (EDIT)
# -----------------------------------------------------------------------------
item_set     <- if (exists("item_set")) item_set else "lenient"          # "lenient" or "strict"
remove_persona <- if (exists("remove_persona")) remove_persona else FALSE            # must match the setting used in 02_stm_reanalysis.R
remove_latex   <- if (exists("remove_latex")) remove_latex else FALSE            # must match the setting used in 02_stm_reanalysis.R
run_tag        <- if (exists("run_tag")) run_tag else ""   # must match 02 (e.g. "_K8")
truncate_words <- if (exists("truncate_words")) truncate_words else NA   # e.g. 50: compare only the first 50 words of each explanation (length sensitivity)
min_termfreq <- 5                  # as in the original analysis
B            <- 5000               # bootstrap resamples of questions
n_perm       <- 10000              # permutations of vendor labels across models
seed         <- 2026

base_suffix <- paste0(if (remove_persona) "_nopersona" else "", if (remove_latex) "_nolatex" else "")
suffix  <- paste0(base_suffix, run_tag)      # outputs go to a folder with the run tag; input does not
in_file <- file.path(output_dir, paste0("stm_", item_set, base_suffix),
                     paste0("corpus_clean_", item_set, ".rds"))
out_dir <- file.path(output_dir, paste0("similarity_", item_set, suffix))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

model_labels <- c(
  "claude-3-7-sonnet" = "Claude 3.7 Sonnet", "claude-sonnet-4" = "Claude Sonnet 4",
  "claude-sonnet-4-6" = "Claude Sonnet 4.6", "gemini-2.0-flash-lite" = "Gemini 2.0",
  "gemini-2.5-flash-lite" = "Gemini 2.5", "gemini-3.1-flash-lite-preview" = "Gemini 3.1",
  "gpt-4o" = "GPT-4o", "gpt-5" = "GPT-5", "gpt-5-4" = "GPT-5.4",
  "gpt-5.1" = "GPT-5.1", "gpt-5.4-mini" = "GPT-5.4-mini", "gpt-5.4-nano" = "GPT-5.4-nano",
  "grok-2-vision" = "Grok 2-Vision", "grok-4-1" = "Grok 4.1", "grok-4.3" = "Grok 4.3"
)

get_vendor <- function(model) {
  case_when(
    str_detect(model, "claude") ~ "Anthropic",
    str_detect(model, "gemini") ~ "Google",
    str_detect(model, "gpt")    ~ "OpenAI",
    str_detect(model, "grok")   ~ "xAI",
    TRUE                        ~ "Other"
  )
}

# -----------------------------------------------------------------------------
# 1. Document metadata
# -----------------------------------------------------------------------------
# First n words of each text; texts shorter than n are kept whole
truncate_to_words <- function(x, n) {
  vapply(strsplit(x, "\\s+"), function(w) paste(head(w, n), collapse = " "), character(1))
}

sim_meta <- readRDS(in_file) %>%
  mutate(doc_index = row_number(),
         Model = as.character(Model),
         text_for_similarity = if (is.na(truncate_words)) explanation_clean
                               else truncate_to_words(explanation_clean, truncate_words))

cat("Documents:", nrow(sim_meta), "| models:", n_distinct(sim_meta$Model),
    "| questions:", n_distinct(sim_meta$QuestionID), "\n")
stopifnot(n_distinct(sim_meta$Model) == 15, !anyNA(sim_meta$text_for_similarity))

# -----------------------------------------------------------------------------
# 2. TF-IDF matrix and cosine similarity
# -----------------------------------------------------------------------------
corp <- corpus(sim_meta, text_field = "text_for_similarity")

toks <- tokens(corp, remove_punct = TRUE, remove_numbers = TRUE, remove_symbols = TRUE) %>%
  tokens_tolower() %>%
  tokens_remove(stopwords("en"))

dfm_tfidf_mat <- dfm(toks) %>% dfm_trim(min_termfreq = min_termfreq) %>% dfm_tfidf()
X <- as(dfm_tfidf_mat, "dgCMatrix")

row_norms <- sqrt(rowSums(X^2))
row_norms[row_norms == 0] <- 1
X_norm <- X / row_norms
doc_similarity <- as.matrix(tcrossprod(X_norm))

# -----------------------------------------------------------------------------
# 3. Pairwise similarity between models, within each question
#    (comparing explanations of the same question removes question content)
# -----------------------------------------------------------------------------
get_question_pairs <- function(df_q) {
  if (nrow(df_q) < 2) return(NULL)
  idx <- df_q$doc_index
  pr  <- combn(seq_along(idx), 2)
  tibble(
    Exam = df_q$Exam[1], Question = df_q$Question[1], QuestionID = df_q$QuestionID[1],
    Model_1 = df_q$Model[pr[1, ]], Model_2 = df_q$Model[pr[2, ]],
    Similarity = doc_similarity[cbind(idx[pr[1, ]], idx[pr[2, ]])]
  )
}

pairwise_by_question <- sim_meta %>%
  group_by(QuestionID) %>%
  group_split() %>%
  map_dfr(get_question_pairs)

stopifnot(!any(pairwise_by_question$Model_1 == pairwise_by_question$Model_2))
pairwise_by_question %>% count(QuestionID) %>% count(n, name = "n_questions") %>% print()

question_similarity_summary <- pairwise_by_question %>%
  group_by(Exam, Question, QuestionID) %>%
  summarise(Mean_Similarity = mean(Similarity), SD_Similarity = sd(Similarity),
            N_pairs = n(), .groups = "drop") %>%
  arrange(Mean_Similarity)

model_pair_similarity <- pairwise_by_question %>%
  mutate(Model_A = pmin(Model_1, Model_2), Model_B = pmax(Model_1, Model_2)) %>%
  group_by(Model_A, Model_B) %>%
  summarise(Mean_Similarity = mean(Similarity), N_pairs = n(), .groups = "drop")

models <- sort(unique(sim_meta$Model))
similarity_matrix <- matrix(NA_real_, length(models), length(models),
                            dimnames = list(models, models))
diag(similarity_matrix) <- 1
for (i in seq_len(nrow(model_pair_similarity))) {
  m1 <- model_pair_similarity$Model_A[i]; m2 <- model_pair_similarity$Model_B[i]
  similarity_matrix[m1, m2] <- similarity_matrix[m2, m1] <- model_pair_similarity$Mean_Similarity[i]
}
stopifnot(!anyNA(similarity_matrix))
round(similarity_matrix, 3)

# -----------------------------------------------------------------------------
# 4. Heatmap, dendrogram, MDS (with stress)
# -----------------------------------------------------------------------------
sim_long <- as.data.frame(as.table(similarity_matrix)) %>%
  rename(Model_1 = Var1, Model_2 = Var2, Similarity = Freq) %>%
  mutate(across(c(Model_1, Model_2), ~ recode(as.character(.x), !!!model_labels)))

ggplot(sim_long, aes(Model_1, Model_2, fill = Similarity)) +
  geom_tile() +
  scale_fill_viridis_c(option = "C", limits = c(min(sim_long$Similarity), 1),
                       name = "Cosine\nsimilarity") +
  coord_equal() +
  labs(x = "Model", y = "Model", title = "Average pairwise similarity of explanations") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
ggsave(file.path(out_dir, "figure_model_similarity_heatmap.pdf"), width = 7, height = 6)

model_distance <- as.dist(1 - similarity_matrix)

pdf(file.path(out_dir, "figure_model_similarity_dendrogram.pdf"), width = 7, height = 5)
plot(hclust(model_distance, method = "average"),
     labels = recode(models, !!!model_labels),
     main = "Hierarchical clustering of LLM explanations",
     xlab = "", sub = "", ylab = "Distance = 1 - cosine similarity")
dev.off()

# --- Classical (metric) MDS: kept only to document its fit; NOT the plotted solution ---
mds   <- cmdscale(model_distance, k = 2, eig = TRUE)
d_fit <- as.vector(dist(mds$points))
d_obs <- as.vector(model_distance)

# --- Nonmetric MDS (Kruskal): this is the solution plotted below ---
mds_nm <- MASS::isoMDS(model_distance, k = 2, trace = FALSE)  # starts from the classical solution; deterministic
stopifnot(!is.null(rownames(mds_nm$points)))                  # model names must carry through to the figure

mds_fit <- tibble(
  stress_1         = sqrt(sum((d_obs - d_fit)^2) / sum(d_obs^2)),  # raw-distance stress of the classical 2-D solution (not plotted)
  stress_nonmetric = mds_nm$stress / 100,                          # Kruskal stress-1 of the plotted nonmetric solution (proportion)
  GOF_1            = mds$GOF[1],                                   # classical MDS goodness of fit (not plotted)
  GOF_2            = mds$GOF[2]
)
print(mds_fit)
write_csv(mds_fit, file.path(out_dir, "mds_fit.csv"))

mds_df <- as_tibble(mds_nm$points, .name_repair = ~ c("Dim1", "Dim2")) %>%
  mutate(Model       = rownames(mds_nm$points),
         Company     = get_vendor(Model),
         Model_short = recode(Model, !!!model_labels))
write_csv(mds_df, file.path(out_dir, "mds_nonmetric_coordinates.csv"))

ggplot(mds_df, aes(Dim1, Dim2, label = Model_short)) +
  geom_point(aes(shape = Company), size = 3) +
  { if (requireNamespace("ggrepel", quietly = TRUE))
      ggrepel::geom_text_repel(size = 3.3, seed = 1, min.segment.length = Inf,
                               box.padding = 0.35, max.overlaps = Inf)
    else geom_text(vjust = -0.7, size = 3.3) } +
  labs(x = "MDS dimension 1", y = "MDS dimension 2", shape = "Company") +
  coord_cartesian(xlim = range(mds_df$Dim1) + c(-0.03, 0.03),
                  ylim = range(mds_df$Dim2) + c(-0.03, 0.03)) +
  theme_minimal(base_size = 11) + theme(panel.grid = element_blank())
ggsave(file.path(out_dir, "figure_model_similarity_mds.pdf"), width = 7, height = 5)

# -----------------------------------------------------------------------------
# 5. Within-vendor versus between-vendor similarity (descriptive)
# -----------------------------------------------------------------------------
model_pair_vendor <- model_pair_similarity %>%
  mutate(Vendor_A = get_vendor(Model_A), Vendor_B = get_vendor(Model_B),
         Comparison = if_else(Vendor_A == Vendor_B, "Within vendor", "Between vendors"))

vendor_similarity_summary <- model_pair_vendor %>%
  group_by(Comparison) %>%
  summarise(N_model_pairs = n(), Mean = mean(Mean_Similarity),
            Median = median(Mean_Similarity), SD = sd(Mean_Similarity),
            Min = min(Mean_Similarity), Max = max(Mean_Similarity), .groups = "drop")
print(vendor_similarity_summary)

vendor_pair_similarity <- model_pair_vendor %>%
  mutate(Vendor_Pair = if_else(Vendor_A <= Vendor_B,
                               paste(Vendor_A, Vendor_B, sep = "-"),
                               paste(Vendor_B, Vendor_A, sep = "-"))) %>%
  group_by(Vendor_Pair) %>%
  summarise(N_model_pairs = n(), Mean = mean(Mean_Similarity),
            Median = median(Mean_Similarity), SD = sd(Mean_Similarity),
            Min = min(Mean_Similarity), Max = max(Mean_Similarity), .groups = "drop") %>%
  arrange(desc(Mean))
print(vendor_pair_similarity, n = Inf)

# Vendor-balanced within-vendor mean: average within each vendor first, so a
# vendor with many models (OpenAI) does not dominate the within-vendor pairs
vendor_balanced <- model_pair_vendor %>%
  filter(Comparison == "Within vendor") %>%
  group_by(Vendor_A) %>%
  summarise(Mean = mean(Mean_Similarity), N_model_pairs = n(), .groups = "drop")
cat("Vendor-balanced within-vendor mean:", round(mean(vendor_balanced$Mean), 3), "\n")

# -----------------------------------------------------------------------------
# 6. Uncertainty
#    (a) Bootstrap over questions: sampling uncertainty for the within-between
#        difference, as in the original analysis.
#    (b) Permutation of vendor labels across models: because only 15 models
#        contribute to every pair, this asks whether the observed gap is larger
#        than expected if vendor labels were assigned to the models at random.
# -----------------------------------------------------------------------------
question_vendor <- pairwise_by_question %>%
  mutate(Comparison = if_else(get_vendor(Model_1) == get_vendor(Model_2),
                              "Within vendor", "Between vendors")) %>%
  group_by(QuestionID, Comparison) %>%
  summarise(m = mean(Similarity), .groups = "drop") %>%
  pivot_wider(names_from = Comparison, values_from = m)
stopifnot(!anyNA(question_vendor))

set.seed(seed)
idx_mat      <- replicate(B, sample.int(nrow(question_vendor), replace = TRUE))
boot_within  <- apply(idx_mat, 2, function(i) mean(question_vendor$`Within vendor`[i]))
boot_between <- apply(idx_mat, 2, function(i) mean(question_vendor$`Between vendors`[i]))
boot_diff    <- boot_within - boot_between

boot_ci <- tibble(
  Quantity = c("Within vendor", "Between vendors", "Difference"),
  Observed = c(mean(question_vendor$`Within vendor`), mean(question_vendor$`Between vendors`),
               mean(question_vendor$`Within vendor`) - mean(question_vendor$`Between vendors`)),
  Lower = c(quantile(boot_within, 0.025), quantile(boot_between, 0.025), quantile(boot_diff, 0.025)),
  Upper = c(quantile(boot_within, 0.975), quantile(boot_between, 0.975), quantile(boot_diff, 0.975))
)
print(boot_ci)

vendors <- get_vendor(rownames(similarity_matrix))
upper   <- upper.tri(similarity_matrix)
gap_stat <- function(v) {
  same <- outer(v, v, "==")
  mean(similarity_matrix[same & upper]) - mean(similarity_matrix[!same & upper])
}
obs_gap  <- gap_stat(vendors)
set.seed(seed)
perm_gap <- replicate(n_perm, gap_stat(sample(vendors)))
perm_p   <- (1 + sum(perm_gap >= obs_gap)) / (n_perm + 1)
perm_res <- tibble(observed_gap = obs_gap, perm_p_one_sided = perm_p, n_perm = n_perm)
print(perm_res)

ggplot(filter(boot_ci, Quantity != "Difference"), aes(Observed, Quantity)) +
  geom_point(size = 3) + geom_errorbar(aes(xmin = Lower, xmax = Upper), width = 0.15) +
  labs(x = "Mean TF-IDF cosine similarity", y = NULL) + theme_minimal(base_size = 12)
ggsave(file.path(out_dir, "figure_vendor_similarity_bootstrap_ci.pdf"), width = 6, height = 3.5)

# -----------------------------------------------------------------------------
# 7. Save outputs
# -----------------------------------------------------------------------------
write_csv(pairwise_by_question,        file.path(out_dir, "pairwise_similarity_by_question.csv"))
write_csv(question_similarity_summary, file.path(out_dir, "question_similarity_summary.csv"))
write_csv(model_pair_similarity,       file.path(out_dir, "model_pair_similarity.csv"))
write.csv(similarity_matrix,           file.path(out_dir, "model_similarity_matrix.csv"))
write_csv(vendor_similarity_summary,   file.path(out_dir, "vendor_similarity_summary.csv"))
write_csv(vendor_pair_similarity,      file.path(out_dir, "vendor_pair_similarity.csv"))
write_csv(vendor_balanced,             file.path(out_dir, "vendor_balanced_within.csv"))
write_csv(boot_ci,                     file.path(out_dir, "vendor_bootstrap_ci.csv"))
write_csv(perm_res,                    file.path(out_dir, "vendor_permutation_test.csv"))

cat("\nDone. Outputs in", out_dir, "\n")
