# 05_extra_checks.R -------------------------------------------------------------
# Extra checks added 14 Dec after review:
#   A. North Korea -> Russia hand-check sample (30 events, 10 per type,
#      war years 2-3, root events, one per article). Drawn once; delete the
#      file to draw again.
#   B. Appeal-share baseline: median appeal share per vote group.
#   C. Is each group median inside the focal country's 95% interval?
#   D. North Korea -> Ukraine census list (all typed root events; made 13 Dec)
# Outputs: data/handcheck/prk_rus_sample.csv, output/appeal_baseline.csv,
#          output/median_inside_ci.csv
# -----------------------------------------------------------------------------
library(dplyr)
library(readr)
source("R/functions.R")

# --- A. North Korea -> Russia sample -----------------------------------------
sample_file <- "data/handcheck/prk_rus_sample.csv"
if (!file.exists(sample_file)) {
  set.seed(2025)
  nk_rus <- readRDS("data/handcheck/handcheck_events_raw.rds") |>
    filter(speaker == "PRK", target == "RUS", root_event,
           sqldate >= 20230224, sqldate <= 20250223) |>          # war years 2-3
    mutate(type = map_type(event_code)) |>
    filter(type %in% c("supportive", "appeal", "critical")) |>
    arrange(event_id) |>                                          # reproducible order
    distinct(type, source_url, .keep_all = TRUE) |>               # one per article
    group_by(type) |>
    slice_sample(n = 10) |>
    ungroup() |>
    transmute(type, event_id = as.character(event_id), event_code, sqldate,
              speaker_name, target_name, source_url,
              correct = NA, true_label = "", note = "")
  # true_label: supportive / appeal / critical / wrong speaker / wrong target / irrelevant
  write_csv(nk_rus, sample_file, na = "")
  message("Drew ", nrow(nk_rus), " North Korea -> Russia events into ", sample_file)
  print(count(nk_rus, type))
} else {
  message(sample_file, " already exists: not redrawn.")
}

# --- D. North Korea -> Ukraine census (all typed root events, one per article) ---
# Recorded here for reproducibility: this list was first made in the console on
# 13 Dec. Every event is included (no sampling). The coded version is
# data/handcheck/prk_ukr_census_filled.csv. Never overwrites an existing file.
census_file <- "data/handcheck/prk_ukr_census.csv"
if (!file.exists(census_file)) {
  prk_ukr <- readRDS("data/handcheck/handcheck_events_raw.rds") |>
    filter(speaker == "PRK", target == "UKR", root_event) |>
    mutate(type = map_type(event_code)) |>
    filter(type %in% c("supportive", "appeal", "critical")) |>
    arrange(event_id) |>
    distinct(type, source_url, .keep_all = TRUE) |>
    transmute(type, event_id = as.character(event_id), event_code, sqldate,
              speaker_name, target_name, source_url, correct = NA, note = "")
  write_csv(prk_ukr, census_file, na = "")
  message("Wrote ", nrow(prk_ukr), " North Korea -> Ukraine events into ", census_file)
} else {
  message(census_file, " already exists: not rewritten.")
}

# --- B. Appeal-share baseline ------------------------------------------------
res <- readRDS("output/results.rds")
appeal_baseline <- res$measures |>
  filter(sufficient, !speaker %in% c("RUS", "UKR", "CHN", "IRN", "PRK"),
         group %in% c("pro-Ukrainian", "non-aligned", "pro-Russian")) |>
  group_by(target, period, group) |>
  summarise(median_appeal = median(share_appeal), n_countries = n(), .groups = "drop")
write_csv(appeal_baseline, "output/appeal_baseline.csv")
print(appeal_baseline, n = Inf)

# --- C. Group median inside the focal country's interval? ---------------------
median_inside_ci <- res$medians_loo |>
  filter(speaker %in% c("CHN", "IRN", "PRK")) |>
  left_join(res$measures |> select(speaker, target, period, net, ci_low, ci_high, ci_ok),
            by = c("speaker", "target", "period")) |>
  mutate(inside_ci = median_net >= ci_low & median_net <= ci_high) |>
  select(speaker, target, period, group, net, ci_low, ci_high, ci_ok,
         median_net, n_countries, inside_ci)
write_csv(median_inside_ci, "output/median_inside_ci.csv")
print(median_inside_ci, n = Inf)
