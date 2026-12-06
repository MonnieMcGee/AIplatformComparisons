# 05_expanded_set_sensitivity.R
# Sensitivity analysis of the paired accuracy results on an expanded question set.
#   Primary set  : 38 MC questions (retain_lenient == TRUE)
#   Expanded set : 45 = primary + CAOS 1, 3, 4, 8, 10, 14, 15
#                  (their only change was a framing sentence over a figure that was
#                   supplied in both versions of the exam)
# Input : original_outcomes_long.csv  (first run, 15 models; one row per question x model)
# Output: Expanded_set_sensitivity.xlsx  (model accuracy, global tests, 105 pairwise tests)
# Packages: readr, dplyr, openxlsx

library(readr)
library(dplyr)
library(openxlsx)
library(tibble)

# ---- paths: EDIT to match the repository layout -----------------------------------
source("00_config.R")
in_file  <- file.path(output_dir, "original_outcomes_long.csv")      # written by 01
out_file <- file.path(output_dir, "Expanded_set_sensitivity.xlsx")

B    <- 10000   # bootstrap resamples of questions
seed <- 2026   # same seed as 04_accuracy_paired.R, so the 38-question rank intervals agree

# ---- data -------------------------------------------------------------------------
dat <- read_csv(in_file, show_col_types = FALSE) %>%
  mutate(Exam = as.character(Exam), Question = as.character(Question),
         retain_lenient = as.logical(retain_lenient))

models <- unique(dat$Model_accuracy)   # order of first appearance

extra_caos <- c(1, 3, 4, 8, 10, 14, 15)
set38 <- dat %>% filter(retain_lenient) %>% distinct(Exam, Question)
set45 <- bind_rows(set38, tibble(Exam = "CAOS", Question = as.character(extra_caos))) %>%
  distinct()

# ---- helpers ----------------------------------------------------------------------
# Returns question x model 0/1 matrices for correct, no conclusion, no response
build <- function(items) {
  items <- items %>% arrange(Exam, as.integer(Question))
  d <- dat %>% inner_join(items, by = c("Exam", "Question"))
  qid <- paste(d$Exam, d$Question)
  mk <- function(flag) {
    m <- matrix(0L, nrow = nrow(items), ncol = length(models),
                dimnames = list(paste(items$Exam, items$Question), models))
    m[cbind(match(qid, rownames(m)), match(d$Model_accuracy, models))] <- as.integer(flag)
    m
  }
  list(items = items,
       C  = mk(d$outcome == "Correct"),
       NC = mk(d$outcome == "No conclusion"),
       NR = mk(tolower(trimws(as.character(d$Response))) %in% "nr"))
}

wilson <- function(k, n, z = 1.96) {
  p <- k / n; d <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / d
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  100 * c(ctr - h, ctr + h)
}

cochran_q <- function(C) {
  k <- ncol(C); Tj <- colSums(C); Li <- rowSums(C); N <- sum(C)
  Q <- (k - 1) * (k * sum(Tj^2) - N^2) / (k * N - sum(Li^2))
  c(Q = Q, df = k - 1, p = pchisq(Q, k - 1, lower.tail = FALSE))
}

fmt_ci <- function(x, digits = 1) sprintf(paste0("%.", digits, "f to %.", digits, "f"), x[1], x[2])
fmt_q  <- function(r) sprintf("Q = %.1f, p = %s", r["Q"], format(signif(r["p"], 2)))

analyze <- function(items) {
  b <- build(items); C <- b$C; n <- nrow(C); k <- ncol(C)

  # global tests
  g <- cochran_q(C)
  j <- match("Gemini20", models)
  g2 <- cochran_q(C[, -j, drop = FALSE])

  # exact McNemar for all pairs, Holm-adjusted across the 105 pairs
  pr <- t(combn(k, 2))
  pv <- apply(pr, 1, function(ix) {
    x <- sum(C[, ix[1]] == 1 & C[, ix[2]] == 0)
    y <- sum(C[, ix[1]] == 0 & C[, ix[2]] == 1)
    if (x + y == 0) 1 else binom.test(x, x + y, 0.5)$p.value
  })
  adj <- p.adjust(pv, method = "holm")

  # question-level bootstrap of ranks (average ranks for ties)
  set.seed(seed)
  rk <- t(replicate(B, {
    s <- colMeans(C[sample.int(n, n, replace = TRUE), , drop = FALSE])
    rank(-s, ties.method = "average")
  }))
  colnames(rk) <- models
  rank_ci <- apply(rk, 2, quantile, probs = c(0.025, 0.975))

  acc <- tibble(Model = models,
                Correct = colSums(C),
                Accuracy = 100 * colSums(C) / n,
                Wilson = vapply(colSums(C), function(c) fmt_ci(wilson(c, n)), ""),
                Rank_CI = apply(rank_ci, 2, fmt_ci),
                NC = colSums(b$NC), NR = colSums(b$NR))

  pairs <- tibble(`Model A` = models[pr[, 1]], `Model B` = models[pr[, 2]],
                  `Correct A` = colSums(C)[pr[, 1]], `Correct B` = colSums(C)[pr[, 2]],
                  `Exact McNemar p` = signif(pv, 4), `Holm-adjusted p` = signif(adj, 4)) %>%
    arrange(`Exact McNemar p`)

  list(n = n, acc = acc, pairs = pairs, g = g, g2 = g2,
       all_correct = sum(rowSums(C) == k),
       p_raw = sum(pv < 0.05), p_holm = sum(adj < 0.05),
       resp = n * k, NR = sum(b$NR), NC = sum(b$NC))
}

r38 <- analyze(set38)
r45 <- analyze(set45)

# ---- sheet 1: model accuracy ------------------------------------------------------
sheet_acc <- r38$acc %>%
  select(Model, `Correct (of 38)` = Correct, `Accuracy % (38)` = Accuracy,
         `Wilson 95% (38)` = Wilson, `Rank 95% interval (38)` = Rank_CI) %>%
  left_join(r45$acc %>%
              select(Model, `Correct (of 45)` = Correct, `Accuracy % (45)` = Accuracy,
                     `Wilson 95% (45)` = Wilson, `Rank 95% interval (45)` = Rank_CI,
                     `NC (45)` = NC, `NR (45)` = NR), by = "Model") %>%
  mutate(across(starts_with("Accuracy"), ~ round(.x, 1))) %>%
  arrange(desc(`Correct (of 45)`), desc(`Correct (of 38)`))

# ---- sheet 2: global tests --------------------------------------------------------
sheet_global <- tibble(
  Statistic = c("Cochran's Q, 15 models (df 14)",
                "Cochran's Q without Gemini20 (df 13)",
                "Questions answered correctly by all 15 models",
                "Pairs with unadjusted p < 0.05 (of 105)",
                "Pairs with Holm-adjusted p < 0.05",
                "Responses / NR / NC"),
  `Primary set (38 questions)` = c(fmt_q(r38$g), fmt_q(r38$g2), r38$all_correct,
                                   r38$p_raw, r38$p_holm,
                                   sprintf("%d / %d / %d", r38$resp, r38$NR, r38$NC)),
  `Expanded set (45 questions)` = c(fmt_q(r45$g), fmt_q(r45$g2), r45$all_correct,
                                    r45$p_raw, r45$p_holm,
                                    sprintf("%d / %d / %d", r45$resp, r45$NR, r45$NC))
) %>% mutate(across(everything(), as.character))

# ---- write ------------------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Model accuracy");        writeData(wb, 1, sheet_acc)
addWorksheet(wb, "Global tests");          writeData(wb, 2, sheet_global)
addWorksheet(wb, "Pairwise tests (45)");   writeData(wb, 3, r45$pairs)
addWorksheet(wb, "Pairwise tests (38)");   writeData(wb, 4, r38$pairs)
hdr <- createStyle(textDecoration = "bold")
for (i in 1:4) { addStyle(wb, i, hdr, rows = 1, cols = 1:20, gridExpand = TRUE); setColWidths(wb, i, cols = 1:12, widths = "auto") }
saveWorkbook(wb, out_file, overwrite = TRUE)

cat("Primary (38):  ", fmt_q(r38$g), "| without Gemini20:", fmt_q(r38$g2), "\n")
cat("Expanded (45): ", fmt_q(r45$g), "| without Gemini20:", fmt_q(r45$g2), "\n")
cat("Wrote", out_file, "\n")
