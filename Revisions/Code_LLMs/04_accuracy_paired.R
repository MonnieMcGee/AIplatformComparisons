# =============================================================================
# 04_accuracy_paired.R
# Paired (question-adjusted) comparison of accuracy across the 15 first-collection models.
# Input:  Output/original_outcomes_long.csv   (one row per model x question)
# Output: output/accuracy_paired_<item_set>/  (cochran_q.csv, pairwise_mcnemar.csv,
#         rank_bootstrap.csv, glmm_lr_test.csv)
#
# Correct = 1; Incorrect, No conclusion and No response = 0 (the same convention as the
# main accuracy table). All models answer the same questions, so every test below is paired
# by question. Status: written in base R; the numbers in the comments were computed in
# Python from the same file and have not been reproduced in R yet. Run and compare.
# =============================================================================
library(dplyr); library(tidyr); library(readr); library(tibble)
source("00_config.R")

item_set <- if (exists("item_set")) item_set else "lenient"      # "lenient" (primary) or "strict"
B        <- 10000   # as reported in Methods
set.seed(2026)

d <- read_csv(file.path(output_dir, "original_outcomes_long.csv"), show_col_types = FALSE)
keep <- if (item_set == "lenient") d$retain_lenient else d$retain_strict
a <- d[keep, ] %>%
  mutate(qid = paste(Exam, Question, sep = "_"), correct = as.integer(outcome == "Correct"))

W <- a %>% select(qid, Model_accuracy, correct) %>%
  pivot_wider(names_from = Model_accuracy, values_from = correct) %>%
  column_to_rownames("qid") %>% as.matrix()
# Fixed row order (exam, then numeric question) so results do not depend on file order
q_order <- a %>% distinct(Exam, Question) %>% arrange(Exam, Question) %>%
  mutate(qid = paste(Exam, Question, sep = "_")) %>% pull(qid)
W <- W[q_order, , drop = FALSE]
stopifnot(!anyNA(W), ncol(W) == 15, nrow(W) == if (item_set == "lenient") 38 else 25)
out_dir <- file.path(output_dir, paste0("accuracy_paired_", item_set)); dir.create(out_dir, showWarnings = FALSE)

# ---- 1. Cochran's Q: do the models differ in accuracy, pairing by question? ----
cochran_q <- function(W) {
  k <- ncol(W); T <- colSums(W); R <- rowSums(W); N <- sum(W)
  Q <- (k - 1) * (k * sum(T^2) - N^2) / (k * N - sum(R^2))
  c(Q = Q, df = k - 1, p = pchisq(Q, k - 1, lower.tail = FALSE))
}
q_all   <- cochran_q(W)                                   # lenient: Q = 44.79, df = 14, p = 4.4e-05
q_no_g2 <- cochran_q(W[, colnames(W) != "Gemini20"])      # lenient: Q = 16.00, df = 13, p = 0.249
cq <- tibble(set = c("all 15 models", "without Gemini20"),
             Q  = c(q_all[["Q"]],  q_no_g2[["Q"]]),
             df = c(q_all[["df"]], q_no_g2[["df"]]),
             p  = c(q_all[["p"]],  q_no_g2[["p"]]))
print(cq); write_csv(cq, file.path(out_dir, "cochran_q.csv"))
cat("Questions answered correctly by every model:", sum(rowSums(W) == ncol(W)), "of", nrow(W), "\n")  # lenient: 17 of 38

# ---- 2. Pairwise exact McNemar tests with Holm adjustment (105 pairs) ----
pr <- combn(colnames(W), 2, simplify = FALSE)
pw <- bind_rows(lapply(pr, function(x) {
  b <- sum(W[, x[1]] == 1 & W[, x[2]] == 0); c <- sum(W[, x[1]] == 0 & W[, x[2]] == 1)
  tibble(model_A = x[1], model_B = x[2], A_only_correct = b, B_only_correct = c,
         p = if (b + c == 0) 1 else binom.test(b, b + c, 0.5)$p.value)
})) %>% mutate(p_holm = p.adjust(p, "holm"))
cat("Pairs with unadjusted p < 0.05:", sum(pw$p < 0.05),          # lenient: 12
    "; after Holm:", sum(pw$p_holm < 0.05), "\n")                 # lenient: 0
write_csv(pw, file.path(out_dir, "pairwise_mcnemar.csv"))

# ---- 3. Bootstrap over questions: interval for each model's rank ----
n <- nrow(W)
rk <- t(replicate(B, rank(-colMeans(W[sample.int(n, n, replace = TRUE), , drop = FALSE]), ties.method = "average")))
colnames(rk) <- colnames(W)
rb <- tibble(model = colnames(W), accuracy = colMeans(W),
             rank = rank(-colMeans(W), ties.method = "average"),
             rank_lo = apply(rk, 2, quantile, 0.025), rank_hi = apply(rk, 2, quantile, 0.975)) %>%
  arrange(rank)
print(rb, n = 15)      # lenient: e.g. GPT4o rank 3 (1 to 10); Gemini20 rank 15 (14 to 15)
write_csv(rb, file.path(out_dir, "rank_bootstrap.csv"))

# ---- 4. Mixed logistic model (optional check): correct ~ model + (1 | question) ----
if (requireNamespace("lme4", quietly = TRUE)) {
  res <- tryCatch({
    m1 <- lme4::glmer(correct ~ Model_accuracy + (1 | qid), family = binomial, data = a,
                      control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
    m0 <- lme4::glmer(correct ~ 1 + (1 | qid), family = binomial, data = a,
                      control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
    an <- anova(m0, m1)
    tibble(chisq = an$Chisq[2], df = an$Df[2], p = an$`Pr(>Chisq)`[2])
  }, error = function(e) tibble(chisq = NA, df = NA, p = NA, note = conditionMessage(e)))
  print(res); write_csv(res, file.path(out_dir, "glmm_lr_test.csv"))
}
