# functions.R ------------------------------------------------------------------
# Shared helpers, sourced by 02_analysis.R and 03_handcheck.R.
# -----------------------------------------------------------------------------

# Statement type lookup: CAMEO prefix -> type, longest matching prefix wins
cameo <- readr::read_csv("data/lookup/cameo_types.csv", col_types = "ccc")

# Row of cameo_types.csv whose prefix is the longest match for each code (NA if none)
match_cameo_row <- function(code) {
  idx  <- rep(NA_integer_, length(code))
  best <- rep(0L, length(code))
  for (i in seq_len(nrow(cameo))) {
    p   <- cameo$prefix[i]
    hit <- startsWith(code, p) & nchar(p) > best
    idx[hit]  <- i
    best[hit] <- nchar(p)
  }
  idx
}
map_type <- function(code) cameo$type[match_cameo_row(code)]

# GDELT uses CAMEO country codes, which differ from ISO3 for a few countries
# (e.g. Romania ROM vs ROU). Recode them so they match un_vote_es11_1.csv.
country_recode <- readr::read_csv("data/lookup/country_recode.csv", col_types = "cc")
recode_country <- function(code) {
  i <- match(code, country_recode$gdelt_code)
  ifelse(is.na(i), code, country_recode$iso3[i])
}
