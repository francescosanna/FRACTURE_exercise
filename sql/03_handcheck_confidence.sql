-- GDELT Mentions confidence for the hand-checked events
-- Source: GDELT 2.0 Mentions, gdelt-bq.gdeltv2.eventmentions_partitioned
--
-- {ids} is filled in by R/07_handcheck_confidence.R with the event IDs from the
-- three filled hand-check files (comma-separated integers).
-- Confidence (10-100) is GDELT's own estimate of how sure the extraction is for
-- that mention. One event has one row per article that mentions it.
--   first_conf : confidence of the earliest mention (roughly the SOURCEURL article,
--                which is the one read in the hand-check)
--   max_conf   : best confidence over all mentions
--   n_mentions : number of mentions found in the window
--   first_mention_time : YYYYMMDDHHMMSS of the earliest mention (to spot date errors,
--                e.g. an event whose SQLDATE is a year before its article)
-- Partition window: start of the pull to three months after its end, so late mentions
-- (and mis-dated events) are still found. Only three INT64 columns are read.
-- IDs and times are returned as text: MentionTimeDate (14 digits) does not fit an
-- R integer, so bigrquery would turn it into NA.

SELECT
  CAST(GLOBALEVENTID AS STRING)                                   AS event_id,
  COUNT(*)                                                        AS n_mentions,
  ARRAY_AGG(Confidence ORDER BY MentionTimeDate, Confidence DESC
            LIMIT 1)[OFFSET(0)]                                   AS first_conf,
  MAX(Confidence)                                                 AS max_conf,
  CAST(MIN(MentionTimeDate) AS STRING)                            AS first_mention_time
FROM `gdelt-bq.gdeltv2.eventmentions_partitioned`
WHERE _PARTITIONTIME >= TIMESTAMP('2021-02-24')
  AND _PARTITIONTIME <  TIMESTAMP('2025-06-01')
  AND GLOBALEVENTID IN ({ids})
GROUP BY GLOBALEVENTID
