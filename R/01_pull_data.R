# 01_pull_data.R ---------------------------------------------------------------
# Pulls GDELT 2.0 Events from the BigQuery sandbox, one month at a time.
#   1. Dry run for every month first -> total scan estimate (stops if too big)
#   2. Runs each month and saves data/raw/counts_YYYY_MM.rds
#      (months already saved are skipped)
# The hand-check events are pulled separately by 01b_handcheck.R.
#
# Before running put project ID of Google Cloud project below
# -----------------------------------------------------------------------------

#install.packages(c("bigrquery", "DBI", "dplyr", "readr", "glue"))

library(bigrquery)
library(dplyr)
library(readr)
library(glue)

project_id   <- "fracture-exercise-application"   # Google Cloud project ID
max_total_gb <- 300                     # safety stop

# Run from the project root (the folder that contains R/, sql/, data/)
dir.create("data/raw", showWarnings = FALSE, recursive = TRUE)

bq_auth()   # big query authentication

# --- Month windows (by partition = date added) -------------------------------
# Periods assigned later by event date (SQLDATE); it goes until a week after the end to catch events added a few days late.
pull_start <- as.Date("2021-02-24")
pull_end   <- as.Date("2025-03-03")   # exclusive

month_starts <- seq(as.Date("2021-02-01"), as.Date("2025-03-01"), by = "month")
windows <- tibble(
  start = pmax(month_starts, pull_start),
  end   = pmin(seq(as.Date("2021-03-01"), by = "month", length.out = length(month_starts)), pull_end)
) |>
  filter(start < end) |>
  mutate(file = sprintf("data/raw/counts_%s.rds", format(start, "%Y_%m")))

sql_template <- read_file("sql/01_daily_counts.sql")
make_query <- function(start, end) {
  glue(sql_template, start = format(start), end = format(end),
       .open = "{", .close = "}")
}

# --- 1. Dry runs -------------------------------------------------------------
# To check how many bytes it'd use
message("Dry-running ", nrow(windows), " monthly queries...")
windows$bytes <- vapply(seq_len(nrow(windows)), function(i) {
  as.numeric(bq_perform_query_dry_run(make_query(windows$start[i], windows$end[i]),
                                      billing = project_id))
}, numeric(1))

total_gb <- sum(windows$bytes) / 1e9
message(sprintf("Estimated total scan: %.1f GB (largest month: %.1f GB)",
                total_gb, max(windows$bytes) / 1e9))
if (total_gb > max_total_gb) stop("Estimate above max_total_gb - check the query before running.")

# --- 2. Monthly pulls --------------------------------------------------------
log_file <- "data/raw/pull_log.csv"
for (i in seq_len(nrow(windows))) {
  w <- windows[i, ]
  if (file.exists(w$file)) { message("skip (exists): ", w$file); next }

  message(sprintf("[%d/%d] %s to %s ...", i, nrow(windows), w$start, w$end))
  tb  <- bq_project_query(project_id, make_query(w$start, w$end))
  df  <- bq_table_download(tb)
  # NOTE: if saved a partial download, the month would have been skipped on re-runs
  stopifnot("Download incomplete - run again" = nrow(df) == bq_table_nrow(tb))
  saveRDS(df, w$file)

  write_csv(tibble(file = w$file, rows = nrow(df), est_gb = w$bytes / 1e9,
                   pulled_at = format(Sys.time())),
            log_file, append = file.exists(log_file))
}
message("Monthly pulls done.")
