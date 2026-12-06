# =============================================================================
# 02c_variance_table.R
# Writes the variance-decomposition table (primary STM) as a LaTeX fragment from
# SAVED results. Nothing is refit. Labels come from your edited topic_labels.csv, so
# the table always matches the figures.
#
# Reads (STM output folder): variance_decomposition_by_topic.csv, topic_labels.csv
# Writes: Supp_Table_variance_decomposition.tex and .csv (same folder)
# Run from Code-LLMs in a fresh R session. In the manuscript:
#     \input{Supp_Table_variance_decomposition.tex}      % needs \usepackage{booktabs}
# =============================================================================
source("00_config.R")
suppressPackageStartupMessages({ library(dplyr); library(readr) })

stm_dir <- file.path(output_dir, "stm_lenient_nopersona_nolatex")   # edit if needed
vd  <- read_csv(file.path(stm_dir, "variance_decomposition_by_topic.csv"), show_col_types = FALSE)
lab <- read_csv(file.path(stm_dir, "topic_labels.csv"), show_col_types = FALSE)

tab <- vd %>% left_join(lab, by = "Topic") %>% arrange(Topic) %>%
  transmute(Topic, Short,
            R2_question, R2_model_added_to_question, p_BH = p_model_given_question_BH,
            sig = p_BH < 0.05)
stopifnot(!anyNA(tab$Short), nrow(tab) == nrow(vd))
write_csv(tab, file.path(stm_dir, "Supp_Table_variance_decomposition.csv"))

esc   <- function(x) gsub("([&%$#_{}])", "\\\\\\1", gsub("/", "/", x))   # escape LaTeX specials
fmt_p <- function(p) ifelse(p < 0.001, "$<$0.001", formatC(p, format = "f", digits = 3))
rows <- with(tab, sprintf("%d & %s & %.3f & %.4f & %s%s \\\\",
                          Topic, esc(Short), R2_question, R2_model_added_to_question,
                          fmt_p(p_BH), ifelse(sig, "$^{*}$", "")))

tex <- c(
  "\\begin{table}[ht]", "\\centering", "\\small",
  "\\caption{Variance in topic prevalence explained by question and by model, primary STM (lenient item set, 14 topics). $R^2_{\\text{question}}$ is the share of variance in each document's topic proportion explained by the question alone; $\\Delta R^2_{\\text{model}}$ is the additional share explained by adding LLM identity to the question. The last column gives the Benjamini--Hochberg-adjusted $p$-value of the $F$ test for the model effect given question (14 topics). An asterisk marks adjusted $p<0.05$.}",
  "\\label{tab:variance_decomposition}",
  "\\begin{tabular}{rlccc}", "\\toprule",
  "Topic & Label & $R^2_{\\text{question}}$ & $\\Delta R^2_{\\text{model}}$ & Adjusted $p$ \\\\",
  "\\midrule", rows, "\\bottomrule", "\\end{tabular}", "\\end{table}")
writeLines(tex, file.path(stm_dir, "Supp_Table_variance_decomposition.tex"))
message("Wrote ", file.path(stm_dir, "Supp_Table_variance_decomposition.tex"))
