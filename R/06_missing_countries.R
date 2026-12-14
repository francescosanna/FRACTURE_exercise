# 06_missing_countries.R --------------------------------------------------------
# Diagnostic (14 Dec review): Romania, Slovenia, Montenegro and Bosnia have zero
# events in the main pull, which is implausible. This lists which actor codes
# GDELT gives these countries in statements toward Ukraine/Russia, for one month
# (March 2022), so the right codes can go into data/lookup/country_recode.csv.
# -----------------------------------------------------------------------------
library(bigrquery)

project_id <- "fracture-exercise-application"   # same as R/01_pull_data.R

sql <- "
SELECT Actor1CountryCode, Actor1Code, Actor1Type1Code, Actor1Name,
       COUNT(DISTINCT GLOBALEVENTID) AS n
FROM `gdelt-bq.gdeltv2.events_partitioned`
WHERE _PARTITIONTIME >= TIMESTAMP('2022-03-01')
  AND _PARTITIONTIME <  TIMESTAMP('2022-04-01')
  AND Actor2CountryCode IN ('UKR', 'RUS')
  AND (REGEXP_CONTAINS(Actor1Name, r'(?i)ROMANIA|BUCHAREST|SLOVENIA|LJUBLJANA|MONTENEGR|PODGORICA|BOSNIA|SARAJEVO')
       OR REGEXP_CONTAINS(COALESCE(Actor1Code, ''), r'^(ROM|ROU|SVN|SLO|MNE|MNT|BIH|BOS)'))
GROUP BY 1, 2, 3, 4
ORDER BY n DESC
LIMIT 60
"

gb <- bq_perform_query_dry_run(sql, billing = project_id) / 1e9
message(sprintf("Estimated scan: %.1f GB", as.numeric(gb)))
stopifnot("Scan above 20 GB - check the query" = as.numeric(gb) < 20)

codes <- bq_table_download(bq_project_query(project_id, sql))
print(codes, n = Inf)
# What to look for:
#  - Actor1CountryCode for rows named ROMANIA, SLOVENIA ... If it is a code other
#    than ROU/SVN/MNE/BIH (or NULL), that is why they are missing.
#  - Actor1Type1Code: government statements need 'GOV' to enter the main pull.
