# 01b_handcheck.R --------------------------------------------------------------
# Pulls event-level hand-check candidates (with SOURCEURL) from GDELT 2.0 Events:
# all PRC, Iran and DPRK government statements toward UA/RU with >= 2 sources -> data/handcheck/handcheck_events_raw.rds
# To run AFTER 01_pull_data.R, then run 03_handcheck.R to draw reproducible sample
# -----------------------------------------------------------------------------

library(bigrquery)
library(readr)

project_id   <- "fracture-exercise-application" # Google Cloud project ID
max_total_gb <- 300                              # safety stop

# Run from the project root (the folder that contains R/, sql/, data/)
dir.create("data/handcheck", showWarnings = FALSE, recursive = TRUE)

bq_auth()

hc_file <- "data/handcheck/handcheck_events_raw.rds"

if (file.exists(hc_file)) {
  message("Already pulled: ", hc_file, " (delete it to pull again)")
} else {
  hc_sql <- read_file("sql/02_handcheck_events.sql")

  # Dry run first: free, returns how many bytes the query would scan
  hc_gb <- as.numeric(bq_perform_query_dry_run(hc_sql, billing = project_id)) / 1e9
  message(sprintf("Hand-check query estimate: %.1f GB", hc_gb))
  if (hc_gb > max_total_gb) stop("Hand-check query too large - narrow the date range.")

  tb <- bq_project_query(project_id, hc_sql)
  hc <- bq_table_download(tb)
  stopifnot("Download incomplete - run again" = nrow(hc) == bq_table_nrow(tb))
  saveRDS(hc, hc_file)
  message("Saved ", nrow(hc), " hand-check candidate events. Next: R/03_handcheck.R")
}
