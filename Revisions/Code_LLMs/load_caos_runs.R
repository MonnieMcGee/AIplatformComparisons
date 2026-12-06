## load_caos_runs.R
## Loads LLM exam runs (one JSON per attempt) into one row per attempt.
## Written against the structure of P1_MC_Yes_openai_gpt-5.4-2026-03-05_attempt1.json
## (not yet run on the full Box folder).
##
## Folder layout assumed:
##   root/<provider>/<model_dir>/<exam_dir>/<P#_MC|SA_Yes|No_model>/*_attempt#.json
## The .docx duplicates response_text and *_model_info.json holds only the model
## lookup + software versions, so neither is read here.

library(tidyverse)
library(fs)
library(jsonlite)
library(lubridate)

pl <- function(x, ...) purrr::pluck(x, ..., .default = NA)

# ---- read one attempt JSON ------------------------------------------------
read_attempt <- function(f) {
  j <- read_json(f, simplifyVector = FALSE)
  imgs <- j$images
  tibble(
    q_json           = pl(j, "question"),
    attempt          = pl(j, "attempt"),
    started          = pl(j, "started"),
    finished         = pl(j, "finished"),
    platform         = pl(j, "platform"),
    model_requested  = pl(j, "model_requested"),
    model_returned   = pl(j, "model_returned"),
    status           = pl(j, "status"),
    http_status      = pl(j, "http_status"),
    error_message    = pl(j, "error_message"),
    n_images         = length(imgs),
    image_sha256     = paste(map_chr(imgs, \(i) as.character(pl(i, "sha256"))), collapse = ";"),
    system_prompt    = pl(j, "system_prompt"),
    prompt           = pl(j, "prompt"),
    response_text    = pl(j, "response_text"),
    input_tokens     = pl(j, "tokens", "input_tokens"),
    output_tokens    = pl(j, "tokens", "output_tokens"),
    reasoning_tokens = pl(j, "tokens", "reasoning_tokens"),
    total_tokens     = pl(j, "tokens", "total_tokens"),
    # inference settings: explicit params (empty = provider defaults) and
    # whatever the provider echoed back (structure differs by provider)
    params_json      = as.character(toJSON(j$params, auto_unbox = TRUE)),
    extra_args_json  = as.character(toJSON(j$extra_args, auto_unbox = TRUE)),
    reasoning_effort = as.character(pl(j, "raw_response", "reasoning", "effort")),
    temperature      = suppressWarnings(as.numeric(pl(j, "raw_response", "temperature"))),
    top_p            = suppressWarnings(as.numeric(pl(j, "raw_response", "top_p")))
  )
}

# ---- pull the chosen letter out of free text ------------------------------
# Commitments = explicit letter claims, in text order: the answer given at the very start
# (lead) followed by every "answer / correct choice / best match ... (X)" phrase (stated).
#   final_answer (= choice) : last stated answer; else lead; else closing (weak fallback)
#   first_answer            : first commitment
#   answer_changed          : more than one distinct letter was committed to
#   answer_path             : letters in order, repeats collapsed, e.g. "C>B"
# `closing` (only used when there are no commitments) reads the last verdict in the final
# 250 characters ("Therefore ... is **(A)**", "**(D) Graph D**", a short closing "(B) Not Valid.").
# A change can only be detected between explicit commitments, so models that state their
# answer once, at the end, will show no changes. Treat answer_changed as a lower bound.
extract_choice <- function(text) {
  empty <- tibble(choice = NA_character_, first_answer = NA_character_,
                  lead_choice = NA_character_, stated_choice = NA_character_,
                  closing_choice = NA_character_, n_distinct_answers = 0L,
                  answer_path = NA_character_, answer_changed = FALSE,
                  extract_method = NA_character_)
  if (is.na(text)) return(empty)

  lead_paren  <- "^[\\s*_#>]*(?:(?i:the\\s+)?(?i:best|correct|right)\\s+(?i:choice|answer|option)\\s*(?:is|:)?\\s*|(?i:final\\s+)?(?i:answer)\\s*[:=]?\\s*)?[*_\\s]*\\(([A-E])\\)"
  lead_phrase <- "^[\\s*_#>]*(?:(?i:the\\s+)?(?i:best|correct|right)\\s+(?i:choice|answer|option)\\s*(?:is|:)?|(?i:final\\s+)?(?i:answer)\\s*[:=])\\s*[*_\\s]*([A-E])(?![A-Za-z])"
  lead <- coalesce(str_match(text, lead_paren)[, 2], str_match(text, lead_phrase)[, 2])

  stated_pat <- "(?i:(?:best|correct|right|final)\\s+(?:choice|answer|option|match|selection)|answer)(?:\\s+is)?[\\s*_:=#]*\\(?([A-E])\\)?(?![A-Za-z])"
  s_all  <- str_match_all(text, stated_pat)[[1]][, 2]
  stated <- if (length(s_all)) last(s_all) else NA_character_

  commitments <- c(lead, s_all)
  commitments <- commitments[!is.na(commitments)]

  closing <- NA_character_
  if (length(commitments) == 0) {
    # drop LaTeX wrappers so "\\boxed{\\text{(B)}}" reads as "(B)"
    tl <- str_trim(str_remove_all(str_sub(text, -250),
            "\\\\(?:boxed|text)|\\\\[\\[\\](){}]|[{}]"))
    p_bold  <- "\\*\\*[✅\\s]*\\(([A-E])\\)[^*]{2,}\\*\\*"
    p_cue   <- "\\b(?i:therefore|thus|hence|so|consequently|conclusion|best|answer|choice|option|selection|is|are|to)\\b[^A-Za-z(]{0,25}\\(([A-E])\\)"
    p_short <- "(?:^|[.!?]\\s*[*_✅\\s]*)\\(([A-E])\\)[^()]{0,40}(?:\\([^)]*\\))?\\s*$"
    hits <- map(c(p_bold, p_cue), \(p) {
      m <- str_match_all(tl, p)[[1]]
      if (nrow(m) == 0) return(tibble(letter = character(), end = integer()))
      tibble(letter = m[, 2], end = str_locate_all(tl, p)[[1]][, "end"])
    }) |> bind_rows()
    closing <- if (nrow(hits)) hits$letter[which.max(hits$end)] else str_match(tl, p_short)[, 2]
  }

  choice <- coalesce(stated, lead, closing)
  tibble(choice = choice,
         first_answer       = if (length(commitments)) commitments[1] else closing,
         lead_choice = lead, stated_choice = stated, closing_choice = closing,
         n_distinct_answers = n_distinct(commitments),
         answer_path        = if (length(commitments)) paste(rle(commitments)$values, collapse = ">") else closing,
         answer_changed     = n_distinct(commitments) > 1,
         extract_method = case_when(!is.na(stated) ~ "stated", !is.na(lead) ~ "lead",
                                    !is.na(closing) ~ "closing", TRUE ~ NA_character_))
}

# ---- load everything under root -------------------------------------------
# skip_conflicted: Dropbox leaves "... (<name>'s conflicted copy <date>)" folders when two syncs collide.
# They duplicate real replications, so they are skipped (and reported) unless skip_conflicted = FALSE.
load_exam_runs <- function(root, exam_prefix = "CAOS Exam", skip_conflicted = TRUE) {
  q_dirs <- dir_ls(root, recurse = TRUE, type = "directory",
                   regexp = paste0("/", exam_prefix, "[^/]*/P[0-9]+_(MC|SA)_(Yes|No)_[^/]+$"))

  # Take provider/model/exam from the folders above each question folder, so `root`
  # can be Results2, one provider folder, or one model folder.
  meta <- tibble(q_path = as.character(q_dirs)) |>
    mutate(q_dir     = path_file(q_path),
           exam_dir  = path_file(path_dir(q_path)),
           model_dir = path_file(path_dir(path_dir(q_path))),
           provider  = path_file(path_dir(path_dir(path_dir(q_path))))) |>
    filter(startsWith(exam_dir, exam_prefix))
  if (nrow(meta) == 0) stop("No '", exam_prefix, "' question folders found under: ", root)

  meta$is_conflicted_copy <- str_detect(meta$q_path, "conflicted copy")
  if (any(meta$is_conflicted_copy)) {
    message(sum(meta$is_conflicted_copy), " question folders are inside Dropbox 'conflicted copy' folders: ",
            if (skip_conflicted) "skipping them." else "KEEPING them, so duplicates are likely.")
    if (skip_conflicted) meta <- filter(meta, !is_conflicted_copy)
  }

  files <- meta |>
    mutate(file = map(q_path, \(p) as.character(dir_ls(p, regexp = "_attempt[0-9]+\\.json$")))) |>
    unnest(file)
  if (nrow(files) == 0) stop("Found ", nrow(meta), " question folders but no *_attempt#.json files; ",
                             "check that the files are downloaded/available offline.")

  runs <- files |>
    mutate(d = map(file, read_attempt, .progress = TRUE)) |>
    unnest(d)

  runs |>
    mutate(
      question   = as.integer(str_match(q_dir, "^P([0-9]+)_")[, 2]),
      qtype      = str_match(q_dir, "^P[0-9]+_(MC|SA)_")[, 2],
      has_image  = str_match(q_dir, "^P[0-9]+_(?:MC|SA)_(Yes|No)_")[, 2] == "Yes",
      exam_start = str_extract(exam_dir, "[0-9]{4}-[0-9]{2}-[0-9]{2}.*$"),
      started    = ymd_hms(started, quiet = TRUE),
      finished   = ymd_hms(finished, quiet = TRUE),
      duration_s = as.numeric(difftime(finished, started, units = "secs")),
      success    = status %in% "success" & !is.na(response_text) & nzchar(response_text)
    ) |>
    # replication index 1..n among SUCCESSFUL attempts, in time order, per model x question.
    # `attempt` keeps the pipeline's original numbering (e.g. Gemini's 11-13).
    group_by(provider, model_requested, question) |>
    arrange(started, .by_group = TRUE) |>
    mutate(rep = if_else(success, cumsum(success), NA_integer_)) |>
    ungroup() |>
    mutate(run_id = paste(model_requested, exam_dir, question, attempt, sep = "|"),
           ext = map(if_else(success, response_text, NA_character_), extract_choice)) |>
    unnest(ext) |>
    mutate(needs_review = success & (is.na(choice) | answer_changed))
}

# ---- scoring --------------------------------------------------------------
# key_csv: one row per question with a question column and an answer column. Column names are
#   matched case-insensitively ("question"/"Question", "key"/"answer"/"Answer") and letters
#   are upper-cased, so Excel-exported keys work as they are.
# overrides (optional tibble): `run_id`, `choice_manual` for hand-resolved responses.
# A response with no resolvable answer is scored incorrect (correct = FALSE, resolved = FALSE).
read_key <- function(key_csv) {
  k <- read_csv(key_csv, show_col_types = FALSE) |> rename_with(\(x) str_to_lower(str_trim(x)))
  ans <- intersect(c("key", "answer"), names(k))[1]
  if (is.na(ans) || !"question" %in% names(k))
    stop("Key file needs a question column and a key/answer column; found: ", paste(names(k), collapse = ", "))
  k <- tibble(question = as.integer(k$question), key = str_to_upper(str_trim(k[[ans]])))
  if (anyDuplicated(k$question) || anyNA(k$question) || !all(k$key %in% LETTERS[1:5]))
    stop("Key file has duplicate/missing question numbers or answers outside A-E.")
  k
}

score_runs <- function(runs, key_csv, overrides = NULL) {
  key <- read_key(key_csv)
  if (is.null(overrides)) overrides <- tibble(run_id = character(), choice_manual = character())
  missing_q <- setdiff(unique(runs$question), key$question)
  if (length(missing_q)) stop("No key for question(s): ", paste(missing_q, collapse = ", "))
  runs |>
    left_join(key, by = "question") |>
    left_join(overrides, by = "run_id") |>
    mutate(choice_final   = coalesce(str_to_upper(choice_manual), choice),
           resolved       = if_else(success, !is.na(choice_final), NA),
           correct        = if_else(success, coalesce(choice_final == key, FALSE), NA),
           first_correct  = if_else(success, coalesce(first_answer == key, FALSE), NA),
           change_type    = case_when(!success ~ NA_character_,
                                      !answer_changed ~ "no_change",
                                      first_correct & correct ~ "right_to_right",
                                      first_correct & !correct ~ "right_to_wrong",
                                      !first_correct & correct ~ "wrong_to_right",
                                      TRUE ~ "wrong_to_wrong"))
}

# ---- validation -----------------------------------------------------------
check_runs <- function(runs) {
  list(
    overview = runs |> summarise(models = n_distinct(model_requested),
                                 questions = n_distinct(question),
                                 attempts = n(), successes = sum(success)),
    # expect only n = 10 for every model
    successes_per_cell = runs |> filter(success) |>
      count(model_requested, question) |> count(model_requested, n, name = "n_cells"),
    attempts_and_failures = runs |> group_by(model_requested) |>
      summarise(attempts = n(), successes = sum(success), failure_rate = 1 - mean(success)),
    failures_by_question = runs |> filter(!success) |>
      count(model_requested, question, has_image, status, error_message, sort = TRUE),
    # expect 1 and 1 for every question: same corrected prompt and image for all models/attempts
    prompt_consistency = runs |> group_by(question) |>
      summarise(n_prompts = n_distinct(prompt), n_image_hashes = n_distinct(image_sha256)) |>
      filter(n_prompts > 1 | n_image_hashes > 1),
    folder_vs_json = runs |>
      filter(question != q_json | has_image != (n_images > 0)) |>
      select(file, question, q_json, has_image, n_images),
    duplicate_attempts = runs |> count(model_requested, exam_dir, question, attempt) |> filter(n > 1),
    exam_folders_per_model = runs |> distinct(model_requested, exam_dir, exam_start),
    model_returned = runs |> count(model_requested, model_returned),
    settings = runs |> filter(success) |>
      group_by(model_requested, params_json, reasoning_effort, temperature, top_p) |>
      summarise(n = n(), median_reasoning_tokens = median(reasoning_tokens, na.rm = TRUE),
                .groups = "drop"),
    extraction = runs |> filter(success) |> group_by(model_requested) |>
      summarise(needs_review = sum(needs_review),
                answer_changed = sum(answer_changed),
                stated = sum(extract_method %in% "stated"),
                lead = sum(extract_method %in% "lead"),
                closing = sum(extract_method %in% "closing"),
                none = sum(is.na(choice)))
  )
}

# ---- usage ----------------------------------------------------------------
# root <- "PATH/TO/Box/results"
# runs <- load_exam_runs(root)           # try one provider subfolder first to check timing
# chk  <- check_runs(runs); chk
# runs |> filter(needs_review) |> with(cat(sprintf("Q%d [path=%s] ...%s\n", question, answer_path,
#   str_squish(str_sub(response_text, -100))), sep = ""))   # resolve by hand -> overrides
# runs <- score_runs(runs, "caos_key.csv")
# write_rds(runs, "caos_runs.rds")
