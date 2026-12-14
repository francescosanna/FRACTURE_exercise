-- Daily counts of government statements directed at Ukraine or Russia
-- Source: GDELT 2.0 Events, gdelt-bq.gdeltv2.events_partitioned
--
-- {start} and {end} are filled in by R/01_pull_data.R (one call per month).
-- _PARTITIONTIME is the day GDELT ADDED the event; SQLDATE is the event date.
-- We pull by partition (cheap) and keep SQLDATE, so R can assign periods by event date.
--
-- Output: one row per day x speaker x target x CAMEO code x multi_source x target_state x root_event.
-- n_events counts distinct GLOBALEVENTIDs (a guard against repeated rows in the
-- v2 tables; it only catches repeats within the same monthly window).
-- Raw EventCode is kept on purpose: the mapping to statement types is done in R
-- (data/lookup/cameo_types.csv), so you can change it without re-querying.
-- The multi_source flag lets you run the >=1 vs >=2 sources check from one pull.
-- The target_state flag marks targets coded as the state itself (Actor2 type blank,
-- e.g. "Russia") or its government (GOV), as opposed to opposition figures,
-- civilians, media etc. Used for a robustness check, from the same pull.
-- The root_event flag marks events from the article's lead paragraph (IsRootEvent = 1),
-- for a robustness check on root events only, from the same pull.

SELECT
  SQLDATE                       AS sqldate,
  Actor1CountryCode             AS speaker,
  Actor2CountryCode             AS target,
  EventCode                     AS event_code,
  NumSources >= 2               AS multi_source,
  COALESCE(Actor2Type1Code, '') IN ('GOV', '') AS target_state,
  COALESCE(IsRootEvent, 0) = 1  AS root_event,
  COUNT(DISTINCT GLOBALEVENTID) AS n_events
FROM `gdelt-bq.gdeltv2.events_partitioned`
WHERE _PARTITIONTIME >= TIMESTAMP('{start}')
  AND _PARTITIONTIME <  TIMESTAMP('{end}')
  AND Actor1Type1Code = 'GOV'
  AND Actor1CountryCode IS NOT NULL
  AND Actor2CountryCode IN ('UKR', 'RUS')
  AND Actor1CountryCode != Actor2CountryCode          -- drop RUS->RUS, UKR->UKR
  AND EventRootCode IN ('01','02','03','04','05',     -- verbal cooperation
                        '10','11','12','13')          -- verbal conflict
GROUP BY sqldate, speaker, target, event_code, multi_source, target_state, root_event
