# 02_analysis.R ----------------------------------------------------------------
# Builds the numbers for the brief from the saved monthly pulls.
#   1. Load + clean (statement types, periods)
#   2. Measures per speaker x target x period (net score, appeal share, directional share)
#   3. Leave-one-out group medians
#   4. Validation checks (vote groups, Hungary)
#   5. Day-cluster bootstrap confidence intervals for the net scores
#   6. Robustness checks (all events instead of root events; >=1 vs >=2 sources;
#      010 in the denominator; state targets only; 036-039 typed the other way)
# Everything is saved to output/ as .rds (for the brief) and .csv (to look at).
#
# install.packages(c("dplyr", "tidyr", "readr", "purrr"))
# Run from the project root.
# -----------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(readr)
library(purrr)
source("R/functions.R")   # map_type(), recode_country()

min_volume     <- 10   # minimum typed statements for a country to enter the GROUP MEDIANS
# (every country is still measured and shown, with N and days)
min_volume_rob <- c(5, 25)  # robustness: group medians with these thresholds instead
min_days       <- 10   # minimum distinct days behind a bootstrap interval (fewer -> interval flagged)
n_boot         <- 2000 # bootstrap replicates
main_min_sources <- 1  # main measure: 1 = all events, 2 = only events with >= 2 sources
# (the other rule is reported as a robustness check)
main_root_only   <- TRUE  # main measure: TRUE = root events only (IsRootEvent = 1, events from
# the article's lead paragraph); FALSE = all events.
# The other rule is reported as a robustness check.
# Switched 12 Dec: with all events, North Korea looked pro-Ukrainian,
# because Ukraine is mentioned in background paragraphs of stories
# about North Korea backing Russia.
main_talks_as_appeal <- FALSE # main measure: TRUE = CAMEO 036-039 (express intent to negotiate,
# settle, accept mediation, mediate) count as APPEAL, like 045/046;
# FALSE = they stay supportive with the rest of 03x.
# The other rule is reported as a robustness check.
# Open question (14 Dec): 036 is talk about talks, and it is
# China's largest single code. Kept FALSE until decided.
talk_codes <- c("036", "037", "038", "039")
set.seed(2025)

parties <- c("RUS", "UKR")   # the two parties: benchmarks, never inside a group median
focal_codes <- c("CHN", "IRN", "PRK")   # the countries studied: never inside a comparison pool
groups3 <- c("pro-Ukrainian", "non-aligned", "pro-Russian")
dir.create("output", showWarnings = FALSE)

# =============================================================================
# 1. Load and clean
# =============================================================================
files <- list.files("data/raw", pattern = "^counts_.*\\.rds$", full.names = TRUE)
stopifnot("No data in data/raw - run 01_pull_data.R first" = length(files) > 0)

raw <- map_dfr(files, readRDS)
# target_state flag (added to the query on 12 Dec): stop if any old pull lacks it
# (map_dfr fills a missing column with NA, so check for NAs, not just the name)
stopifnot("Monthly files lack target_state - delete data/raw/counts_*.rds and re-run 01" =
            "target_state" %in% names(raw) && !anyNA(raw$target_state))
# root_event flag (IsRootEvent, added 12 Dec afternoon): same check
stopifnot("Monthly files lack root_event - delete data/raw/counts_*.rds and re-run 01" =
            "root_event" %in% names(raw) && !anyNA(raw$root_event))
raw <- raw |>
  # GDELT country codes -> ISO3 (e.g. ROM -> ROU), see data/lookup/country_recode.csv
  mutate(speaker = recode_country(speaker), target = recode_country(target)) |>
  # partitions do not overlap, but one event date appears in several monthly
  # files (events added late), so merge those rows
  group_by(sqldate, speaker, target, event_code, multi_source, target_state, root_event) |>
  summarise(n_events = sum(n_events), .groups = "drop")

# --- statement types: longest matching prefix in cameo_types.csv (R/functions.R)
code_map <- tibble(event_code = unique(raw$event_code)) |>
  mutate(type = map_type(event_code))

# --- periods by event date ---------------------------------------------------
periods <- read_csv("data/lookup/periods.csv", col_types = "cDD")
period_levels <- periods$period

events <- raw |>
  left_join(code_map, by = "event_code") |>
  mutate(date = as.Date(as.character(sqldate), "%Y%m%d"),
         period = cut(as.numeric(date),
                      breaks = c(as.numeric(periods$start), as.numeric(max(periods$end)) + 1),
                      labels = period_levels, right = FALSE)) |>
  filter(!is.na(period))

# Codes outside every type (e.g. 04x meetings, 050, 054-057) are dropped here.
dropped <- events |> filter(is.na(type)) |> count(event_code, wt = n_events, sort = TRUE)
message("Events outside all types (dropped): ", sum(dropped$n))
events <- events |> filter(!is.na(type)) |>
  mutate(talk = substr(event_code, 1, 3) %in% talk_codes)   # 036-039: talk about talks

# Type under the chosen 036-039 rule (used by build_measures and the bootstrap)
talk_type <- function(ev, talks_as_appeal) {
  ev |> mutate(type = if_else(talks_as_appeal & talk, "appeal", type))
}

# --- vote groups -------------------------------------------------------------
votes <- read_csv("data/lookup/un_vote_es11_1.csv", col_types = "cccciii")

# Speaker codes that do not match the vote list (non-state codes or CAMEO codes
# that differ from ISO3). Check the top of this list once and fix if needed.
unmatched <- events |> filter(!speaker %in% votes$country_code) |>
  count(speaker, wt = n_events, sort = TRUE)
# Print every 3-letter code (non-state codes such as EUR, AFR, IGO are expected)
message("Unmatched speaker codes (a real country here needs a line in country_recode.csv):")
print(unmatched |> filter(nchar(speaker) == 3), n = Inf)

# =============================================================================
# 2. Measures
# =============================================================================
type_cols <- c("supportive", "appeal", "critical", "other_010", "other_01x")

build_measures <- function(ev, min_sources = main_min_sources, state_targets_only = FALSE,
                           root_only = main_root_only, talks_as_appeal = main_talks_as_appeal) {
  ev |>
    talk_type(talks_as_appeal) |>
    filter(min_sources == 1 | multi_source) |>
    filter(!state_targets_only | target_state) |>
    filter(!root_only | root_event) |>
    group_by(speaker, target, period, type) |>
    summarise(n = sum(n_events), .groups = "drop") |>
    pivot_wider(names_from = type, values_from = n, values_fill = 0) |>
    (\(d) { for (cc in setdiff(type_cols, names(d))) d[[cc]] <- 0; d })() |>
    mutate(
      n_types        = supportive + appeal + critical,
      n_all          = n_types + other_010 + other_01x,
      share_support  = supportive / n_types,
      share_appeal   = appeal / n_types,     # appeal share (over the 3 types)
      share_critical = critical / n_types,
      net            = share_support - share_critical,
      net_with010    = (supportive - critical) / (n_types + other_010),  # robustness
      directional    = n_types / n_all,
      sufficient     = n_types >= min_volume   # enters group medians
    ) |>
    left_join(votes |> select(country_code, country_name, group, eu_member,
                              reference_label, focal),
              by = c("speaker" = "country_code")) |>
    filter(!is.na(group))   # keep UN member states only
}

measures <- build_measures(events, min_sources = main_min_sources, root_only = main_root_only)

# =============================================================================
# 3. Leave-one-out group medians
# =============================================================================
# For each speaker x target x period: median net score of each vote group,
# leaving the speaker itself out. Only countries with at least `min_n` typed
# statements count (main: min_volume). Russia and Ukraine are left out of every
# group: they are the benchmarks.
# Main version: EU members count as separate countries (the unit is the state,
# as in the UN vote). Robustness (eu_unit = TRUE): the EU members other than
# Hungary enter the pro-Ukrainian group as ONE unit (their median net).
eu_unit_members <- function(m) m$eu_member == 1 & m$speaker != "HUN"

# One row per target x period: median net of the EU members except Hungary
# with >= min_n typed statements (and except `drop`, for leave-one-out)
eu_unit_median <- function(m, min_n = min_volume, drop = character(0)) {
  m |> filter(n_types >= min_n, eu_unit_members(m), !speaker %in% drop) |>
    group_by(target, period) |>
    summarise(net = median(net), .groups = "drop")
}

median_pool <- function(m, min_n = min_volume, eu_unit = FALSE, drop = character(0)) {
  base <- m |> filter(n_types >= min_n, group %in% groups3, !speaker %in% parties,
                      !speaker %in% focal_codes, !speaker %in% drop)
  if (!eu_unit) return(base |> select(target, period, group, other = speaker, net))
  bind_rows(
    base |> filter(!eu_unit_members(base)) |>
      select(target, period, group, other = speaker, net),
    eu_unit_median(m, min_n, drop) |>
      transmute(target, period, group = "pro-Ukrainian", other = "EU26", net)
  )
}

loo_medians <- function(m, min_n = min_volume, eu_unit = FALSE, speakers = unique(m$speaker)) {
  map_dfr(speakers, function(s) {
    m |> filter(speaker == s) |> distinct(speaker, target, period) |>
      inner_join(median_pool(m, min_n, eu_unit, drop = s), by = c("target", "period"),
                 relationship = "many-to-many") |>
      group_by(speaker, target, period, group) |>
      summarise(median_net = median(net), n_countries = n(), .groups = "drop")
  })
}
medians_loo <- loo_medians(measures)

# Plain group medians (no one left out; parties and focal countries excluded) - for the validation check
medians_all <- median_pool(measures) |>
  group_by(target, period, group) |>
  summarise(median_net = median(net), n_countries = n(), .groups = "drop")

# Benchmark lines: Russia's net score toward Ukraine, Ukraine's toward Russia
ref_lines <- bind_rows(
  measures |> filter(speaker == "RUS", target == "UKR") |>
    transmute(period, line = "Russia toward Ukraine", axis = "x", value = net),
  measures |> filter(speaker == "UKR", target == "RUS") |>
    transmute(period, line = "Ukraine toward Russia", axis = "y", value = net)
)

# =============================================================================
# 4. Validation
# =============================================================================
# (a) pro-Ukrainian group should score highest toward Ukraine and lowest toward Russia
validation_groups <- medians_all |>
  select(target, period, group, median_net) |>
  pivot_wider(names_from = group, values_from = median_net) |>
  mutate(check_passed = if_else(
    target == "UKR",
    `pro-Ukrainian` > `non-aligned`,
    `pro-Ukrainian` < `non-aligned`))

# (b) Hungary vs the rest of the EU
validation_hungary <- measures |>
  filter(eu_member == 1, sufficient | speaker == "HUN") |>   # Hungary shown even if low volume
  mutate(who = if_else(speaker == "HUN", "Hungary", "Other EU (median)")) |>
  group_by(target, period, who) |>
  summarise(net = median(net), n = sum(n_types), n_countries = n(), .groups = "drop") |>
  pivot_wider(names_from = who, values_from = c(net, n, n_countries)) |>
  # Hungary: n = its typed statements; Other EU: n = total typed, n_countries = EU members >= min_volume
  select(target, period, any_of(c("net_Hungary", "n_Hungary",
                                  "net_Other EU (median)", "n_countries_Other EU (median)")))

print(validation_groups)
print(validation_hungary)

# =============================================================================
# 5. Day-cluster bootstrap
# =============================================================================
# Resample DAYS (with replacement) within each speaker x target x period, then
# recompute the net score. Days are the clusters because one summit can produce
# many coded events on the same day. 95% percentile interval.
# Run for every row with at least one typed statement. With very few days the
# percentile interval is too NARROW (one day -> zero width), so ci_ok = FALSE
# flags intervals resting on fewer than min_days days.
daily <- events |>
  talk_type(main_talks_as_appeal) |>                       # same 036-039 rule as the main measure
  filter(main_min_sources == 1 | multi_source,             # same source rule as the main measure
         !main_root_only | root_event,                     # same root rule as the main measure
         type %in% c("supportive", "appeal", "critical")) |>
  group_by(speaker, target, period, date, type) |>
  summarise(n = sum(n_events), .groups = "drop") |>
  pivot_wider(names_from = type, values_from = n, values_fill = 0) |>
  (\(d) { for (cc in c("supportive", "appeal", "critical")) if (!cc %in% names(d)) d[[cc]] <- 0; d })()

boot_net <- function(sup, crit, app, R = n_boot) {
  k <- length(sup)
  reps <- replicate(R, {
    i <- sample.int(k, k, replace = TRUE)
    s <- sum(sup[i]); c <- sum(crit[i])
    (s - c) / (s + c + sum(app[i]))
  })
  q <- quantile(reps, c(0.025, 0.975), names = FALSE)
  tibble(ci_low = q[1], ci_high = q[2], n_days = k)
}

to_boot <- measures |> filter(n_types > 0) |> select(speaker, target, period)
message("Bootstrapping ", nrow(to_boot), " country-target-periods (", n_boot, " reps each)...")

boot_ci <- daily |>
  semi_join(to_boot, by = c("speaker", "target", "period")) |>
  group_by(speaker, target, period) |>
  group_modify(~ boot_net(.x$supportive, .x$critical, .x$appeal)) |>
  ungroup()

measures <- measures |>
  left_join(boot_ci, by = c("speaker", "target", "period")) |>
  mutate(ci_ok = !is.na(n_days) & n_days >= min_days)

# Focal countries: check N (typed statements) and days. Cells below min_volume
# are still shown in the brief; intervals from < min_days days are flagged.
message("Focal countries under the main measure (N = typed statements):")
print(measures |> filter(focal == 1) |>
        select(speaker, target, period, n_types, n_days, net, ci_ok) |>
        arrange(speaker, target, period), n = Inf)

# =============================================================================
# 6. Robustness
# =============================================================================
# Each check changes ONE rule and keeps the other main rules (root events, source rule)
measures_ns1   <- build_measures(events, min_sources = 1, root_only = main_root_only)
measures_ns2   <- build_measures(events, min_sources = 2, root_only = main_root_only)
measures_state <- build_measures(events, min_sources = main_min_sources, root_only = main_root_only,
                                 state_targets_only = TRUE)
measures_root  <- build_measures(events, min_sources = main_min_sources, root_only = TRUE)   # root events only
measures_all   <- build_measures(events, min_sources = main_min_sources, root_only = FALSE)  # all events
measures_talk  <- build_measures(events, talks_as_appeal = !main_talks_as_appeal)  # other 036-039 rule

robustness <- measures |>
  filter(focal == 1 | reference_label == 1 | speaker %in% c("RUS", "UKR", "BLR")) |>
  select(speaker, country_name, target, period, n_types,
         net_main = net, net_with010) |>          # net_main, net_with010: main rules
  left_join(measures_ns1 |> select(speaker, target, period,
                                   n_types_ns1 = n_types, net_ns1 = net),
            by = c("speaker", "target", "period")) |>
  left_join(measures_ns2 |> select(speaker, target, period,
                                   n_types_ns2 = n_types, net_ns2 = net),
            by = c("speaker", "target", "period")) |>
  left_join(measures_state |> select(speaker, target, period,
                                     n_types_state = n_types, net_state = net),
            by = c("speaker", "target", "period")) |>
  left_join(measures_root |> select(speaker, target, period,
                                    n_types_root = n_types, net_root = net),
            by = c("speaker", "target", "period")) |>
  left_join(measures_all |> select(speaker, target, period,
                                   n_types_all = n_types, net_all = net),
            by = c("speaker", "target", "period")) |>
  left_join(measures_talk |> select(speaker, target, period, n_types_talk = n_types,
                                    net_talk = net, appeal_talk = share_appeal),
            by = c("speaker", "target", "period")) |>
  mutate(diff_sources = net_ns2 - net_ns1,
         diff_010     = net_with010 - net_main,
         diff_state   = net_state - net_main,
         diff_all     = net_all - net_root,
         diff_talk    = net_talk - net_main) |>   # > 0: all events look more supportive than root events
  arrange(speaker, target, period)

# Group-median robustness, focal countries only: threshold 5 and 25 instead of
# min_volume, and the EU (minus Hungary) as one unit instead of 27 countries
medians_robust <- bind_rows(
  medians_loo |> filter(speaker %in% focal_codes) |>
    mutate(variant = paste0("main (min ", min_volume, ")")),
  map_dfr(min_volume_rob, \(k) loo_medians(measures, min_n = k, speakers = focal_codes) |>
            mutate(variant = paste0("min ", k))),
  loo_medians(measures, eu_unit = TRUE, speakers = focal_codes) |>
    mutate(variant = "EU as one unit"),
  loo_medians(measures_talk, speakers = focal_codes) |>
    mutate(variant = if (main_talks_as_appeal) "036-039 supportive" else "036-039 as appeal")
) |>
  arrange(speaker, target, period, group, variant)

# =============================================================================
# Save
# =============================================================================
results <- list(
  measures = measures, measures_ns1 = measures_ns1, measures_ns2 = measures_ns2,
  measures_state = measures_state, measures_root = measures_root, measures_all = measures_all,
  measures_talk = measures_talk,
  medians_loo = medians_loo, medians_all = medians_all, ref_lines = ref_lines,
  medians_robust = medians_robust,
  validation_groups = validation_groups, validation_hungary = validation_hungary,
  robustness = robustness, dropped_codes = dropped, unmatched_speakers = unmatched,
  settings = list(min_volume = min_volume, min_volume_rob = min_volume_rob,
                  main_min_sources = main_min_sources, main_root_only = main_root_only,
                  main_talks_as_appeal = main_talks_as_appeal,
                  min_days = min_days, n_boot = n_boot, run_at = Sys.time(),
                  session = sessionInfo())
)
saveRDS(results, "output/results.rds")
write_csv(measures, "output/measures.csv")
write_csv(medians_loo, "output/medians_loo.csv")
write_csv(robustness, "output/robustness.csv")
write_csv(medians_robust, "output/medians_robust.csv")
message("Saved output/results.rds and CSVs.")
