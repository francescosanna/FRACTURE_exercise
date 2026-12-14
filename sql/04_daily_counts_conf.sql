-- Daily counts as in sql/01_daily_counts.sql, plus GDELT Mentions confidence
-- Sources: GDELT 2.0 Events (gdelt-bq.gdeltv2.events_partitioned) and
--          GDELT 2.0 Mentions (gdelt-bq.gdeltv2.eventmentions_partitioned)
--
-- Same filters, same columns and same grouping as sql/01_daily_counts.sql, with ONE
-- extra column, conf_min: the confidence band of the event's BEST mention
--   70   = at least one mention with Confidence >= 70
--   50   = best mention 50-69
--   0    = best mention below 50
--   NULL = no mention found in the window
-- so sum(n_events) per month equals the original pull (checked in R/09).
-- {start}, {end} and {mentions_end} are filled in by R/08_pull_data_conf.R.
-- Mentions are searched from {start} to {mentions_end} = {end} + 7 days, so mentions
-- added in the week after the event are counted too. Later mentions are not.
-- Only GLOBALEVENTID and Confidence are read from Mentions (INT64 columns), but the
-- table is large: R/08 dry-runs every month first.

WITH ev AS (
  SELECT
    GLOBALEVENTID,
    SQLDATE                       AS sqldate,
    Actor1CountryCode             AS speaker,
    Actor2CountryCode             AS target,
    EventCode                     AS event_code,
    NumSources >= 2               AS multi_source,
    COALESCE(Actor2Type1Code, '') IN ('GOV', '') AS target_state,
    COALESCE(IsRootEvent, 0) = 1  AS root_event
  FROM `gdelt-bq.gdeltv2.events_partitioned`
  WHERE _PARTITIONTIME >= TIMESTAMP('{start}')
    AND _PARTITIONTIME <  TIMESTAMP('{end}')
    AND Actor1Type1Code = 'GOV'
    AND Actor1CountryCode IS NOT NULL
    AND Actor2CountryCode IN ('UKR', 'RUS')
    AND Actor1CountryCode != Actor2CountryCode          -- drop RUS->RUS, UKR->UKR
    AND EventRootCode IN ('01','02','03','04','05',     -- verbal cooperation
                          '10','11','12','13')          -- verbal conflict
),
conf AS (
  SELECT GLOBALEVENTID, MAX(Confidence) AS max_conf
  FROM `gdelt-bq.gdeltv2.eventmentions_partitioned`
  WHERE _PARTITIONTIME >= TIMESTAMP('{start}')
    AND _PARTITIONTIME <  TIMESTAMP('{mentions_end}')
    AND GLOBALEVENTID IN (SELECT GLOBALEVENTID FROM ev)
  GROUP BY GLOBALEVENTID
)
SELECT
  ev.sqldate, ev.speaker, ev.target, ev.event_code,
  ev.multi_source, ev.target_state, ev.root_event,
  CASE WHEN conf.max_conf >= 70 THEN 70
       WHEN conf.max_conf >= 50 THEN 50
       WHEN conf.max_conf IS NOT NULL THEN 0
  END                                AS conf_min,
  COUNT(DISTINCT ev.GLOBALEVENTID)   AS n_events
FROM ev
LEFT JOIN conf USING (GLOBALEVENTID)
GROUP BY sqldate, speaker, target, event_code, multi_source, target_state, root_event, conf_min
