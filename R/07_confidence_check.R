# 07_confidence_check.R --------------------------------------------------------
# Extra check, added on top of the existing analysis (no existing file changed):
# GDELT's own extraction confidence (Mentions table, Confidence 10-100).
#   A. Hand-check vs confidence: is precision higher for events GDELT extracted
#      with higher confidence? (sql/03_handcheck_confidence.sql, ~142 event IDs)
#      -> data/handcheck/handcheck_confidence.csv (cached; delete to query again)
#      -> output/handcheck_precision_by_conf.csv, output/handcheck_conf_correct_vs_wrong.csv
#   B. The 01_pull_data.R pull plus one column, conf_min = band of the event's best
#      mention (sql/04_daily_counts_conf.sql). Dry runs first; nothing is pulled while
#      dry_run_only is TRUE. -> data/raw_conf/counts_conf_YYYY_MM.rds (own folder, so
#      02_analysis.R never reads it; months already saved are skipped)
#   C. When every month is pulled: the main measure again from events with
#      best-mention confidence >= 50 and >= 70
#      -> output/confidence_retention.csv, confidence_robustness.csv,
#         confidence_medians.csv, confidence_position.csv
#
# Run from the project root after 02_analysis.R, 03_handcheck.R and 05_extra_checks.R.
# First source: runs A and prints the dry-run estimates for B. Check them, set
# dry_run_only <- FALSE, source again: pulls B, then runs C.
#
# Part A reports the three hand-check sets SEPARATELY: the general sample is
# stratified by type (20 per type), North Korea -> Russia is a sample and North
# Korea -> Ukraine a census, so pooling them estimates no single population.
# A pooled row is still written, labelled as such, for reference only.
# Part C repeats the ~30 lines of 02_analysis.R that build the measure instead of
# sourcing 02 (which would rerun the bootstrap and overwrite results.rds), and
# stops unless its all-events version reproduces output/results.rds exactly.
# -----------------------------------------------------------------------------

library(bigrquery)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(glue)
source("R/functions.R")   # map_type(), recode_country()

project_id       <- "fracture-exercise-application"   # Google Cloud project ID (as in 01_pull_data.R)
dry_run_only     <- FALSE  # TRUE: Part B prints the estimates and pulls nothing. Set FALSE to pull.
max_gb_handcheck <- 200   # safety stop, Part A dry-run estimate
max_month_gb     <- 25    # safety stop, Part B first month's estimate
max_total_gb     <- 300   # safety stop, Part B all months together
mentions_lag     <- 7     # Part B: days of mentions searched after each month's end
conf_file        <- "data/handcheck/handcheck_confidence.csv"
dir.create("output", showWarnings = FALSE)
dir.create("data/raw_conf", showWarnings = FALSE, recursive = TRUE)

bq_auth()   # big query authentication

# =============================================================================
# A. Hand-check precision by confidence
# =============================================================================

# Confidence bands used throughout (first mention and best mention)
conf_band <- function(x) {
  factor(case_when(is.na(x) ~ "no mention",
                   x >= 70  ~ "70+",
                   x >= 50  ~ "50-69",
                   TRUE     ~ "<50"),
         levels = c("<50", "50-69", "70+", "no mention"))
}

# 95% Wilson interval for a proportion (small cells)
wilson <- function(k, n, z = 1.96) {
  p <- k / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  tibble(ci_low = centre - half, ci_high = centre + half)
}

# --- A1. Hand-checked events --------------------------------------------------
# Same reading rules as 03_handcheck.R: comma or semicolon CSV (Excel), event_id as text
read_filled <- function(file, set) {
  d <- read_csv(file, col_types = cols(event_id = "c", .default = "c"))
  if (!all(c("event_id", "correct") %in% names(d)))
    d <- read_csv2(file, col_types = cols(event_id = "c", .default = "c"))
  stopifnot("A filled file lacks event_id/correct (check the separator)" =
              all(c("event_id", "correct") %in% names(d)))
  d |> transmute(set = set, type, event_id = trimws(event_id), sqldate,
                 correct = suppressWarnings(as.integer(trimws(correct))))
}

checked <- bind_rows(
  read_filled("data/handcheck/handcheck_filled.csv",        "General sample"),
  read_filled("data/handcheck/prk_rus_filled.csv",          "PRK -> RUS sample"),
  read_filled("data/handcheck/prk_ukr_census_filled.csv",   "PRK -> UKR census")
) |>
  filter(!is.na(correct))

bad_ids <- checked$event_id[!grepl("^[0-9]+$", checked$event_id)]
if (length(bad_ids) > 0)
  stop("Event IDs that are not plain integers (Excel 1.2E+09 rounding?): ",
       paste(head(bad_ids), collapse = ", "))
message("Hand-checked events with a 1/0: ", nrow(checked),
        " (", n_distinct(checked$event_id), " distinct IDs)")
print(count(checked, set))

# --- A2. Mentions lookup (cached) ----------------------------------------------
if (!file.exists(conf_file)) {
  sql <- glue(read_file("sql/03_handcheck_confidence.sql"),
              ids = paste(unique(checked$event_id), collapse = ", "),
              .open = "{", .close = "}")
  
  # Dry run first: free, returns how many bytes the query would scan
  gb <- as.numeric(bq_perform_query_dry_run(sql, billing = project_id)) / 1e9
  message(sprintf("Mentions lookup estimate: %.1f GB", gb))
  if (gb > max_gb_handcheck) stop("Estimate above max_gb_handcheck - narrow the partition window in the SQL.")
  
  tb   <- bq_project_query(project_id, sql)
  conf <- bq_table_download(tb)
  stopifnot("Download incomplete - run again" = nrow(conf) == bq_table_nrow(tb))
  conf <- conf |> mutate(event_id = as.character(event_id), est_gb = gb)
  write_csv(conf, conf_file)
  message("Saved ", nrow(conf), " events with mentions to ", conf_file)
}
conf <- read_csv(conf_file, col_types = cols(event_id = "c", first_mention_time = "c",
                                             .default = "d"))

hc <- checked |>
  left_join(conf, by = "event_id") |>
  mutate(first_band = conf_band(first_conf),
         max_band   = conf_band(max_conf),
         # days between event date and its first mention: large gaps flag date errors
         first_mention_date = as.Date(substr(first_mention_time, 1, 8), "%Y%m%d"),
         lag_days = as.numeric(first_mention_date - as.Date(sqldate, "%Y%m%d")))

message("Events without any mention in the window: ", sum(is.na(hc$first_conf)))
message("Events first mentioned 30+ days after their SQLDATE (possible date errors):")
print(hc |> filter(abs(lag_days) >= 30) |>
        select(set, event_id, sqldate, first_mention_date, lag_days, correct), n = Inf)

# --- A3. Precision by band, per set (plus a pooled row, for reference only) -----
by_band <- function(d, band_col, measure) {
  d |>
    group_by(set, band = .data[[band_col]], .drop = FALSE) |>
    summarise(checked = n(), n_correct = sum(correct), .groups = "drop") |>
    filter(checked > 0) |>
    mutate(precision = n_correct / checked,
           wilson(n_correct, checked), conf_measure = measure)
}
hc_pooled <- bind_rows(hc, hc |> mutate(set = "Pooled (unweighted, mixes samples and census)"))

precision_by_conf <- bind_rows(
  by_band(hc_pooled, "first_band", "first mention"),
  by_band(hc_pooled, "max_band",   "best mention")
) |>
  select(conf_measure, set, band, checked, n_correct, precision, ci_low, ci_high) |>
  arrange(conf_measure, set, band)

write_csv(precision_by_conf, "output/handcheck_precision_by_conf.csv")
print(precision_by_conf, n = Inf)

# Mean confidence of correct vs wrong codings (events with a mention only)
conf_correct_vs_wrong <- hc_pooled |>
  filter(!is.na(first_conf)) |>
  group_by(set, correct) |>
  summarise(n = n(), mean_first_conf = mean(first_conf), mean_max_conf = mean(max_conf),
            median_first_conf = median(first_conf), mean_mentions = mean(n_mentions),
            .groups = "drop")
write_csv(conf_correct_vs_wrong, "output/handcheck_conf_correct_vs_wrong.csv")
print(conf_correct_vs_wrong, n = Inf)
message("Saved output/handcheck_precision_by_conf.csv and output/handcheck_conf_correct_vs_wrong.csv")

# =============================================================================
# B. Monthly pull with confidence (same windows as 01_pull_data.R)
# =============================================================================
# --- B1. Month windows: identical to 01_pull_data.R ------------------------------
pull_start <- as.Date("2021-02-24")
pull_end   <- as.Date("2025-03-03")   # exclusive

month_starts <- seq(as.Date("2021-02-01"), as.Date("2025-03-01"), by = "month")
windows <- tibble(
  start = pmax(month_starts, pull_start),
  end   = pmin(seq(as.Date("2021-03-01"), by = "month", length.out = length(month_starts)), pull_end)
) |>
  filter(start < end) |>
  mutate(file     = sprintf("data/raw_conf/counts_conf_%s.rds", format(start, "%Y_%m")),
         raw_file = sprintf("data/raw/counts_%s.rds", format(start, "%Y_%m")))  # for the check in 09

sql_template <- read_file("sql/04_daily_counts_conf.sql")
make_query <- function(start, end) {
  m_end <- format(end + mentions_lag)   # computed first: inside glue(), `end` is already text
  glue(sql_template, start = format(start), end = format(end), mentions_end = m_end,
       .open = "{", .close = "}")
}
dry_gb <- function(i) {
  as.numeric(bq_perform_query_dry_run(make_query(windows$start[i], windows$end[i]),
                                      billing = project_id)) / 1e9
}

# --- B2. Dry runs (free) ------------------------------------------------------
first_gb <- dry_gb(1)
message(sprintf("First month (%s): %.1f GB", windows$start[1], first_gb))
if (first_gb > max_month_gb) stop("First month above max_month_gb - check the query.")

message("Dry-running all ", nrow(windows), " monthly queries...")
windows$gb <- vapply(seq_len(nrow(windows)), dry_gb, numeric(1))

total_gb <- sum(windows$gb)
message(sprintf("Estimated total scan: %.1f GB (largest month: %.1f GB, free tier: 1000 GB a month)",
                total_gb, max(windows$gb)))
if (total_gb > max_total_gb) stop("Estimate above max_total_gb - check the query before running.")
if (dry_run_only) {
  message("dry_run_only = TRUE: nothing pulled. Set it to FALSE and source again to pull (Part A is cached, so it is not queried again).")
} else {
  
  # --- B3. Monthly pulls ------------------------------------------------------
  log_file <- "data/raw_conf/pull_log_conf.csv"
  for (i in seq_len(nrow(windows))) {
    w <- windows[i, ]
    if (file.exists(w$file)) { message("skip (exists): ", w$file); next }
    
    message(sprintf("[%d/%d] %s to %s ...", i, nrow(windows), w$start, w$end))
    tb <- bq_project_query(project_id, make_query(w$start, w$end))
    df <- bq_table_download(tb)
    stopifnot("Download incomplete - run again" = nrow(df) == bq_table_nrow(tb))
    saveRDS(df, w$file)
    
    write_csv(tibble(file = w$file, rows = nrow(df), n_events = sum(df$n_events),
                     est_gb = w$gb, pulled_at = format(Sys.time())),
              log_file, append = file.exists(log_file))
  }
  message("Monthly pulls done.")
}

# =============================================================================
# C. Main measure from high-confidence events only
# =============================================================================
# No bootstrap here: the check is about point estimates and events kept.
conf_files <- list.files("data/raw_conf", pattern = "^counts_conf_.*\\.rds$", full.names = TRUE)
if (length(conf_files) < nrow(windows)) {
  message("Part C skipped: ", length(conf_files), " of ", nrow(windows),
          " months in data/raw_conf. Set dry_run_only <- FALSE and source again.")
} else {
  res <- readRDS("output/results.rds")
  st  <- res$settings        # main rules, as used for the brief
  talk_codes  <- c("036", "037", "038", "039")   # as in 02_analysis.R
  parties     <- c("RUS", "UKR")
  focal_codes <- c("CHN", "IRN", "PRK")
  groups3     <- c("pro-Ukrainian", "non-aligned", "pro-Russian")
  variants    <- c(all = 0, conf50 = 50, conf70 = 70)   # minimum best-mention confidence
  
  # =============================================================================
  # C1. Load and check against the original pull
  # =============================================================================
  
  month_check <- tibble(file = conf_files) |>
    mutate(raw_file = sub("raw_conf/counts_conf_", "raw/counts_", file, fixed = TRUE),
           n_conf   = map_dbl(file, \(f) sum(readRDS(f)$n_events)),
           n_raw    = map_dbl(raw_file, \(f) if (file.exists(f)) sum(readRDS(f)$n_events) else NA))
  print(month_check |> select(file, n_raw, n_conf), n = Inf)
  if (any(is.na(month_check$n_raw) | month_check$n_raw != month_check$n_conf))
    stop("Event totals differ from data/raw for some months (see the table above).")
  message("Sanity check passed: every month has the same number of events as data/raw.")
  
  # =============================================================================
  # C2. Clean exactly as 02_analysis.R does, keeping conf_min
  # =============================================================================
  raw <- map_dfr(conf_files, readRDS) |>
    mutate(speaker = recode_country(speaker), target = recode_country(target)) |>
    group_by(sqldate, speaker, target, event_code, multi_source, target_state, root_event,
             conf_min) |>
    summarise(n_events = sum(n_events), .groups = "drop")
  
  code_map <- tibble(event_code = unique(raw$event_code)) |>
    mutate(type = map_type(event_code))
  
  periods <- read_csv("data/lookup/periods.csv", col_types = "cDD")
  votes   <- read_csv("data/lookup/un_vote_es11_1.csv", col_types = "cccciii")
  
  events <- raw |>
    left_join(code_map, by = "event_code") |>
    mutate(date = as.Date(as.character(sqldate), "%Y%m%d"),
           period = cut(as.numeric(date),
                        breaks = c(as.numeric(periods$start), as.numeric(max(periods$end)) + 1),
                        labels = periods$period, right = FALSE)) |>
    filter(!is.na(period), !is.na(type)) |>
    mutate(talk = substr(event_code, 1, 3) %in% talk_codes,
           type = if_else(st$main_talks_as_appeal & talk, "appeal", type)) |>
    # main rules: source rule and root rule, as in the brief
    filter(st$main_min_sources == 1 | multi_source,
           !st$main_root_only | root_event)
  
  # Main measure (same formulas as build_measures() in 02), from events with
  # best-mention confidence >= min_conf (min_conf = 0 keeps every event, even with no mention)
  build_measures_conf <- function(ev, min_conf) {
    ev |>
      filter(min_conf == 0 | (!is.na(conf_min) & conf_min >= min_conf)) |>
      group_by(speaker, target, period, type) |>
      summarise(n = sum(n_events), .groups = "drop") |>
      pivot_wider(names_from = type, values_from = n, values_fill = 0) |>
      (\(d) { for (cc in c("supportive", "appeal", "critical", "other_010", "other_01x"))
        if (!cc %in% names(d)) d[[cc]] <- 0; d })() |>
      mutate(n_types      = supportive + appeal + critical,
             share_appeal = appeal / n_types,
             net          = (supportive - critical) / n_types) |>
      left_join(votes |> select(country_code, country_name, group, focal),
                by = c("speaker" = "country_code")) |>
      filter(!is.na(group))
  }
  
  m <- map(variants, \(k) build_measures_conf(events, k))
  
  # "all" must reproduce the main measure in results.rds
  cmp <- full_join(m$all |> mutate(period = as.character(period)) |>
                     select(speaker, target, period, n_types, net),
                   res$measures |> mutate(period = as.character(period)) |>
                     select(speaker, target, period, n_types_main = n_types, net_main = net),
                   by = c("speaker", "target", "period"),
                   relationship = "one-to-one") |>
    filter(is.na(n_types) | is.na(n_types_main) | n_types != n_types_main |
             (n_types > 0 & abs(net - net_main) > 1e-9))
  if (nrow(cmp) > 0) {
    print(cmp, n = 20)
    stop("All-events variant does not reproduce output/results.rds - rerun 02_analysis.R ",
         "on the current data/raw, then this script.")
  }
  message("Check passed: the all-events variant reproduces results.rds.")
  
  # =============================================================================
  # C3. Outputs
  # =============================================================================
  # (a) How many typed events fall in each confidence band
  retention <- events |>
    filter(type %in% c("supportive", "appeal", "critical")) |>
    mutate(band = case_when(is.na(conf_min) ~ "no mention", conf_min == 70 ~ "70+",
                            conf_min == 50 ~ "50-69", TRUE ~ "<50"),
           who  = if_else(speaker %in% focal_codes, speaker, "All other speakers")) |>
    count(who, band, wt = n_events, name = "n_events") |>
    group_by(who) |> mutate(share = n_events / sum(n_events)) |> ungroup()
  write_csv(retention, "output/confidence_retention.csv")
  print(retention, n = Inf)
  
  # (b) Focal countries per variant
  focal_wide <- imap(m, \(d, v) d |> filter(speaker %in% focal_codes) |>
                       select(speaker, target, period, n_types, net, share_appeal) |>
                       rename_with(\(x) paste0(x, "_", v), c(n_types, net, share_appeal))) |>
    reduce(left_join, by = c("speaker", "target", "period")) |>
    mutate(kept_conf50 = n_types_conf50 / n_types_all,
           kept_conf70 = n_types_conf70 / n_types_all,
           diff_conf50 = net_conf50 - net_all,
           diff_conf70 = net_conf70 - net_all,
           low_n_conf70 = is.na(n_types_conf70) | n_types_conf70 < st$min_volume) |>
    arrange(speaker, target, period)
  write_csv(focal_wide, "output/confidence_robustness.csv")
  print(focal_wide |> select(speaker, target, period, n_types_all, net_all,
                             kept_conf70, net_conf70, diff_conf70), n = Inf)
  
  # (c) Vote-group medians per variant (Russia, Ukraine and the focal countries
  #     never in a pool, so these equal the leave-one-out medians for the focal countries)
  medians_conf <- imap_dfr(m, \(d, v) d |>
                             filter(n_types >= st$min_volume, group %in% groups3,
                                    !speaker %in% parties, !speaker %in% focal_codes) |>
                             group_by(target, period, group) |>
                             summarise(median_net = median(net), n_countries = n(),
                                       .groups = "drop") |>
                             mutate(variant = v))
  write_csv(medians_conf, "output/confidence_medians.csv")
  
  # (d) Where each focal country sits relative to each group median, per variant.
  #     same_side_conf70: above/below the median the same way as with all events
  position <- imap_dfr(m, \(d, v) d |> filter(speaker %in% focal_codes) |>
                         select(speaker, target, period, n_types, net) |>
                         inner_join(medians_conf |> filter(variant == v),
                                    by = c("target", "period"),
                                    relationship = "many-to-many") |>
                         mutate(gap = net - median_net)) |>
    select(speaker, target, period, group, variant, n_types, net, median_net, gap) |>
    pivot_wider(names_from = variant, values_from = c(n_types, net, median_net, gap)) |>
    mutate(same_side_conf50 = sign(gap_conf50) == sign(gap_all),
           same_side_conf70 = sign(gap_conf70) == sign(gap_all)) |>
    arrange(speaker, target, period, group)
  write_csv(position, "output/confidence_position.csv")
  
  message("Focal cells where conf >= 70 flips the side of a group median: ",
          sum(!position$same_side_conf70, na.rm = TRUE), " of ",
          sum(!is.na(position$same_side_conf70)))
  message("Saved output/confidence_*.csv")
}
