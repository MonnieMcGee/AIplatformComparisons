# =============================================================================
# 03a_run_grid.R
# Runs 02_stm_reanalysis.R and 03_similarity_reanalysis.R for every combination of
#   item set (lenient, strict) x remove_persona (F, T) x remove_latex (F, T)
# and collects the key results into one table.
#
# Start from a fresh R session (Session > Restart R) so no old settings are left over.
# Run 01_read_score_explanations.R first (it writes the corpora).
# =============================================================================

library(tidyverse)

source("00_config.R")     # paths (output_dir)

# Step 1: leave K_choice as NA. Only the primary setting runs, and it stops after the
#         K search and stability check. Review output/stm_lenient_nopersona_nolatex/
#         (searchK_results.csv, stability_across_initializations.csv).
# Step 2: set K_choice to the K you picked (e.g. 14) and run again for the full grid.
K_choice <- 14
out_root <- output_dir

grid <- expand_grid(item_set       = c("lenient", "strict"),
                    remove_persona = c(TRUE, FALSE),
                    remove_latex   = c(TRUE, FALSE)) %>%
  arrange(desc(item_set == "lenient" & remove_persona & remove_latex))   # primary first
if (is.na(K_choice)) {
  grid <- grid[1, ]                 # step 1: primary setting only
  message("K_choice is NA: running the primary setting only, up to the K check.")
}
# To run fewer combinations, filter the grid here, e.g.:
# grid <- grid %>% filter(item_set == "lenient" | (remove_persona & remove_latex))

collect_summary <- function(item_set, remove_persona, remove_latex, status) {
  suffix  <- paste0(if (remove_persona) "_nopersona" else "", if (remove_latex) "_nolatex" else "")
  stm_dir <- file.path(out_root, paste0("stm_", item_set, suffix))
  sim_dir <- file.path(out_root, paste0("similarity_", item_set, suffix))
  rd <- function(f) read_csv(f, show_col_types = FALSE)
  tryCatch({
    ci   <- rd(file.path(sim_dir, "vendor_bootstrap_ci.csv")) %>% filter(Quantity == "Difference")
    perm <- rd(file.path(sim_dir, "vendor_permutation_test.csv"))
    mds  <- rd(file.path(sim_dir, "mds_fit.csv"))
    ts   <- rd(file.path(stm_dir,  "topic_stability.csv"))
    vd   <- rd(file.path(stm_dir,  "variance_decomposition_by_topic.csv"))
    tibble(item_set, remove_persona, remove_latex, status,
           vendor_gap = ci$Observed, gap_lo = ci$Lower, gap_hi = ci$Upper,
           perm_p = perm$perm_p_one_sided,
           mds_stress_nonmetric = mds$stress_nonmetric,   # plotted solution (reported)
           mds_stress_classical = mds$stress_1,           # classical solution, kept for reference
           mds_GOF_classical    = mds$GOF_1,              # optional: classical goodness of fit           mean_topic_stability = mean(ts$mean_best_corr), min_topic_stability = min(ts$mean_best_corr),
           mean_R2_question = mean(vd$R2_question),
           mean_R2_model_added = mean(vd$R2_model_added_to_question),
           n_topics_model_effect = sum(vd$p_model_given_question_BH < 0.05),
           n_topics = nrow(vd))
  }, error = function(e) tibble(item_set, remove_persona, remove_latex, status = paste(status, "| summary failed:", conditionMessage(e))))
}

collect_pairs <- function(item_set, remove_persona, remove_latex) {
  suffix  <- paste0(if (remove_persona) "_nopersona" else "", if (remove_latex) "_nolatex" else "")
  f <- file.path(out_root, paste0("similarity_", item_set, suffix), "vendor_pair_similarity.csv")
  if (!file.exists(f)) return(NULL)
  read_csv(f, show_col_types = FALSE) %>% mutate(item_set, remove_persona, remove_latex, .before = 1)
}

.summ <- vector("list", nrow(grid))
.pairs <- vector("list", nrow(grid))

for (.r in seq_len(nrow(grid))) {
  .g <- grid[.r, ]
  # settings read by 02 and 03
  item_set       <- .g$item_set
  remove_persona <- .g$remove_persona
  remove_latex   <- .g$remove_latex
  run_tag        <- ""
  truncate_words <- NA
  K_final        <- K_choice
  run_K_search   <- is.na(K_choice)                                            # K check happens in step 1 only
  K_candidates   <- c(6, 8, 10, 14)
  K_stability    <- c(8, 14)

  cat("\n=====", .r, "of", nrow(grid), ":", item_set, "| persona removed:", remove_persona,
      "| LaTeX removed:", remove_latex, "=====\n")
  .t0 <- Sys.time()
  .status <- tryCatch({
    source("02_stm_reanalysis.R")
    source("03_similarity_reanalysis.R")
    "ok"
  }, error = function(e) paste("ERROR:", conditionMessage(e)))
  cat("Status:", .status, "| minutes:", round(as.numeric(difftime(Sys.time(), .t0, units = "mins")), 1), "\n")

  .summ[[.r]]  <- collect_summary(.g$item_set, .g$remove_persona, .g$remove_latex, .status)
  .pairs[[.r]] <- collect_pairs(.g$item_set, .g$remove_persona, .g$remove_latex)
}

grid_summary <- bind_rows(.summ)
print(grid_summary, width = Inf)
write_csv(grid_summary,          file.path(out_root, "grid_summary.csv"))
write_csv(bind_rows(.pairs),     file.path(out_root, "grid_vendor_pairs.csv"))
cat("\nWrote grid_summary.csv and grid_vendor_pairs.csv to", out_root, "\n")
if (is.na(K_choice)) {
  cat("Step 1 done. Review the K search and stability in",
      file.path(out_root, "stm_lenient_nopersona_nolatex"),
      "\nthen set K_choice and run again for the full grid.\n")
}
