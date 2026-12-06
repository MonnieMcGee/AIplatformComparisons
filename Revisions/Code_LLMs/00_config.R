# =============================================================================
# 00_config.R -- project paths, shared by every script. Edit only here.
#
# Run from the Code-LLMs folder (setwd("<...>/Code-LLMs")).
#
# Layout:
#   Code-LLMs   these scripts (and load_caos_runs.R)
#   Data        Results1/ (15 original models, .docx)
#                       Results2/ (rerun JSON files for the 6 models)
#                       CorrectAnswers.xlsx, item_status.xlsx, Images_Old/, Images_New/
#   Output      everything the scripts write
# =============================================================================

if (basename(normalizePath(getwd())) != "Code-LLMs") {
  warning("Working directory is ", getwd(), ". Paths below assume you are in the Code-LLMs folder; ",
          "use setwd() or edit data_root and output_dir.")
}

data_root  <- file.path("..", "Data")
output_dir <- file.path("..", "Output")

data_dir         <- file.path(data_root, "Results1")            # 15 original model folders
new_runs_dir     <- file.path(data_root, "Results2")            # rerun outputs (6 models)
answers_xlsx     <- file.path(data_root, "CorrectAnswers.xlsx") # graded letters, 73 MC items
item_status_xlsx <- file.path(data_root, "item_status.xlsx")    # item audit workbook

seed_runs <- 20261105   # report this seed in Methods

dir.create(output_dir, showWarnings = FALSE)

