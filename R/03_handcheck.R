# 03_handcheck.R ---------------------------------------------------------------
# Part A: draws a random sample of events per statement type for the hand-check
#         -> data/handcheck/handcheck_sample.csv
#         Open it, read each SOURCEURL, fill in "correct" (1/0) and "note".
#         Save the filled file as data/handcheck/handcheck_filled.csv
# Part B: if the filled file exists, computes precision per type
#         -> output/handcheck_precision.csv
# Input: data/handcheck/handcheck_events_raw.rds (pulled by 01b_handcheck.R)
# The sample is reproducible: rows are sorted by event ID before sampling, so the
# same events are drawn whatever order BigQuery returned them in.
# Run from the project root.
# -----------------------------------------------------------------------------

library(dplyr)
library(readr)
source("R/functions.R")   # match_cameo_row(): same longest-prefix mapping as 02_analysis.R

n_per_type <- 20
seed       <- 2025

# --- Part A: sample ----------------------------------------------------------
sample_file <- "data/handcheck/handcheck_sample.csv"
if (!file.exists(sample_file)) {
  hc <- readRDS("data/handcheck/handcheck_events_raw.rds") |>
    mutate(row = match_cameo_row(event_code),
           type = cameo$type[row], code_label = cameo$label[row]) |>
    filter(type %in% c("supportive", "appeal", "critical"), root_event) |>  # root events = main measure
    arrange(event_id) |>                          # fixed order -> reproducible sample
    distinct(type, source_url, .keep_all = TRUE)  # one article = one check per type (lowest event ID kept)

  avail <- count(hc, type)
  print(avail)
  short <- avail |> filter(n < n_per_type)
  if (nrow(short) > 0)
    warning("Fewer than ", n_per_type, " articles for: ",
            paste(short$type, collapse = ", "), " - all of them are taken.")

  set.seed(seed)
  sampled <- hc |>
    group_by(type) |>
    slice_sample(n = n_per_type) |>
    ungroup() |>
    transmute(type, event_id, event_code, code_label, sqldate, speaker, speaker_name,
              target, target_name, num_sources, source_url,
              correct = NA_integer_, note = "") |>
    arrange(type, sqldate, event_id)

  write_csv(sampled, sample_file, na = "")
  message("Wrote ", nrow(sampled), " events to ", sample_file)
  message("Fill in 'correct' (1 = the article really reports this statement type,",
          " speaker and target; 0 = not) and save as handcheck_filled.csv")
}

# --- Part B: precision -------------------------------------------------------
filled_file <- "data/handcheck/handcheck_filled.csv"
if (file.exists(filled_file)) {
  # Excel with a Belgian/Italian locale saves CSV with ";" - detect and read that too
  filled <- read_csv(filled_file, col_types = cols(event_id = "c", .default = "?"))
  if (!all(c("type", "correct") %in% names(filled)))
    filled <- read_csv2(filled_file, col_types = cols(event_id = "c", .default = "?"))
  stopifnot("handcheck_filled.csv needs the columns 'type' and 'correct' (check the separator)" =
              all(c("type", "correct") %in% names(filled)))
  if (any(grepl("E\\+", filled$event_id)))
    warning("Some event_id values look like 1.2E+09 (Excel rounding). Precision is still fine, ",
            "but format event_id as Text in Excel if you need to trace events back.")
  correct_raw <- trimws(as.character(filled$correct))
  stopifnot("'correct' must be 1, 0 or empty" =
              all(is.na(correct_raw) | correct_raw %in% c("", "0", "1")))
  filled$correct <- as.integer(ifelse(correct_raw %in% c("0", "1"), correct_raw, NA))
  precision <- filled |>
    filter(!is.na(correct)) |>
    group_by(type) |>
    summarise(checked = n(), precision = mean(correct), n_correct = sum(correct),
              .groups = "drop")
  print(precision)
  dir.create("output", showWarnings = FALSE)
  write_csv(precision, "output/handcheck_precision.csv")
}
