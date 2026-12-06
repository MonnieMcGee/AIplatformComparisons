# 10_topic_concentration_table.R
# Supplementary table: how concentrated each STM topic is in individual questions.
# Inputs (primary configuration folder written by 02_stm_reanalysis.R):
#   topic_question_concentration.csv  (from the `share` block run after doc_topics is built)
#   topic_labels.csv
# Outputs: Supp_Table_topic_concentration.csv and .tex in the same folder.

library(readr); library(dplyr); library(stringr)

source("00_config.R")
out_dir <- file.path(output_dir, "stm_lenient_nopersona_nolatex")

conc   <- read_csv(file.path(out_dir, "topic_question_concentration.csv"), show_col_types = FALSE)
labels <- read_csv(file.path(out_dir, "topic_labels.csv"), show_col_types = FALSE)

tab <- conc %>%
  left_join(labels, by = c("Topic_Num" = "Topic")) %>%
  transmute(Topic = Topic_Num,
            Label,
            `Question with largest share` = str_replace(top_question, "_MC_", " "),
            `Share of topic from that question (%)` = round(100 * top_share),
            `Questions needed for 80% of topic` = n_for_80pct) %>%
  arrange(Topic)

write_csv(tab, file.path(out_dir, "Supp_Table_topic_concentration.csv"))

# LaTeX version (needs the knitr package)
tex <- knitr::kable(tab, format = "latex", booktabs = TRUE, escape = TRUE,
                    caption = "Concentration of each topic in individual questions.")
writeLines(tex, file.path(out_dir, "Supp_Table_topic_concentration.tex"))
print(tab, n = Inf)
