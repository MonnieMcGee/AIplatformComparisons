# =============================================================================
# 02b_redraw_heatmaps.R
# Redraws the two topic-by-model heatmaps from SAVED results after topic_labels.csv
# is edited. Nothing is refit: the STM and the tests are not rerun.
#
# Reads (all in the STM output folder):
#   topic_labels.csv                  Topic, Label, Short 
#   topic_by_model_mean.csv           mean prevalence by model and topic
#   topic_by_model_within_question.csv  question-centered deviations
#   variance_decomposition_by_topic.csv  BH-corrected model effects (for asterisks)
# Writes (same folder):
#   figure_topic_prevalence_by_model.pdf
#   figure_topic_prevalence_within_question.pdf
#
# Run from Code-LLMs in a fresh R session. Topic groups are defined by topic NUMBER
# (not by label text), so editing the Short labels does not break the ordering.
# If you rerun 02 with a different K or a new fit, the numbering changes: edit
# content_groups below.
# =============================================================================
source("00_config.R")
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(readr)
                                 library(stringr); library(ggplot2) })

stm_dir <- file.path(output_dir, "stm_lenient_nopersona_nolatex")   # edit if needed
# if 00_config.R names its output folder differently, change `output_dir` above
stopifnot(dir.exists(stm_dir))

labels  <- read_csv(file.path(stm_dir, "topic_labels.csv"), show_col_types = FALSE)
mean_df <- read_csv(file.path(stm_dir, "topic_by_model_mean.csv"), show_col_types = FALSE)
cent_df <- read_csv(file.path(stm_dir, "topic_by_model_within_question.csv"), show_col_types = FALSE)
vd      <- read_csv(file.path(stm_dir, "variance_decomposition_by_topic.csv"), show_col_types = FALSE)
stopifnot(!anyDuplicated(labels$Short), nrow(labels) == n_distinct(mean_df$Topic_Num))

# ---- content order, by topic number (reference K = 14 numbering) -------------
content_groups <- list(
  "Descriptive statistics and graphs"      = c("Desc Stats", "Histogram", "Freq table", "Scatter"),
  "Probability and sampling distributions" = c("Z-scores", "Simulation", "Proportions"),
  "Study design and sampling"              = c("Samp/Bias", "Definitions", "Validity"),
  "Statistical inference"                  = c("Error Types", "Inference"),
  "Association, risk and regression"       = c("Regression", "Risk")
)
order_num <- unlist(content_groups, use.names = FALSE)
if (setequal(order_num, labels$Topic) && !anyDuplicated(order_num)) {
  group_breaks <- head(cumsum(lengths(content_groups)), -1) + 0.5
} else {
  message("content_groups do not match the topic numbers; using topic-number order, no dividers.")
  order_num <- sort(labels$Topic); group_breaks <- numeric(0)
}

num_label  <- setNames(paste0(labels$Topic, ". ", labels$Short), labels$Topic)
level_text <- unname(num_label[as.character(order_num)])

sig_num   <- vd %>% filter(p_model_given_question_BH < 0.05) %>% pull(Topic)
sig_text  <- unname(num_label[as.character(sig_num)])
cat("Topics with a BH-corrected model effect:", paste(sig_text, collapse = ", "), "\n")
axis_label <- function(x) ifelse(x %in% sig_text, paste0(x, "*"), x)

relabel <- function(d) d %>%
  mutate(Topic_Label = factor(unname(num_label[as.character(Topic_Num)]), levels = level_text))
mean_df <- relabel(mean_df); cent_df <- relabel(cent_df)

heat_layers <- list(
  geom_vline(xintercept = group_breaks, colour = "grey30", linewidth = 0.3),
  scale_x_discrete(labels = axis_label),
  theme_minimal(base_size = 11),
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank(),
        plot.title = element_text(hjust = 0.5), legend.position = "top",
        legend.key.width = unit(2.5, "cm"), legend.key.height = unit(0.35, "cm")))

p1 <- ggplot(mean_df, aes(Topic_Label, Model, fill = Mean_Prevalence)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_c(name = NULL, option = "E") +
  labs(x = "STM topic", y = "Model", title = "Mean STM topic prevalence by LLM") + heat_layers
ggsave(file.path(stm_dir, "figure_topic_prevalence_by_model.pdf"), p1, width = 10, height = 6)

dev_lim <- max(abs(cent_df$Deviation))
p2 <- ggplot(cent_df, aes(Topic_Label, Model, fill = Deviation)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_distiller(palette = "PuOr", direction = 1, limits = c(-dev_lim, dev_lim), name = NULL) +
  labs(x = "STM topic", y = "Model", title = "Topic prevalence relative to the question average") + heat_layers
ggsave(file.path(stm_dir, "figure_topic_prevalence_within_question.pdf"), p2, width = 10, height = 6)
message("Figures written to ", stm_dir)
