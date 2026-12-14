-- Event-level rows with SOURCEURL for the hand-check
-- Only the focal speakers (China, Iran, North Korea) to keep the result small.
-- SOURCEURL is a long text column, so this query scans more than 01_daily_counts.sql.
-- R/01b_handcheck.R dry-runs it first and stops above 300 GB.

SELECT
  GLOBALEVENTID                 AS event_id,
  SQLDATE                       AS sqldate,
  Actor1CountryCode             AS speaker,
  Actor1Name                    AS speaker_name,
  Actor2CountryCode             AS target,
  Actor2Name                    AS target_name,
  EventCode                     AS event_code,
  NumSources                    AS num_sources,
  COALESCE(IsRootEvent, 0) = 1  AS root_event,
  SOURCEURL                     AS source_url
FROM `gdelt-bq.gdeltv2.events_partitioned`
WHERE _PARTITIONTIME >= TIMESTAMP('2021-02-24')
  AND _PARTITIONTIME <  TIMESTAMP('2025-03-03')
  AND SQLDATE BETWEEN 20210224 AND 20250223
  AND Actor1Type1Code = 'GOV'
  AND Actor1CountryCode IN ('CHN', 'IRN', 'PRK')
  AND Actor2CountryCode IN ('UKR', 'RUS')
  -- no NumSources filter: the main measure uses all events (>= 1 source)
  AND EventRootCode IN ('01','02','03','04','05','10','11','12','13')
