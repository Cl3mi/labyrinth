-- Fingerprint of the result tables, to compare a database before a backup and
-- after its restore: one row per table, "table|rows|md5 over all rows in key
-- order". game_snapshot is only counted: its rows are not in the backups, so it
-- has 0 rows after a restore, and its contents (player names, reconnect tokens)
-- are never printed.
--   psql -qtAX -h 127.0.0.1 -U labyrinth_owner -d labyrinth < tools/db_fingerprint.sql
-- Fixed time zone and date style, so the text form of a row does not depend on
-- the session.
SET TimeZone = 'UTC';
SET DateStyle = 'ISO, YMD';
SET extra_float_digits = 1;
SELECT 'game', count(*), md5(coalesce(string_agg(t::text, '|' ORDER BY t.id), ''))
FROM game t
UNION ALL
SELECT 'player_result', count(*),
       md5(coalesce(string_agg(t::text, '|' ORDER BY t.game_id, t.player_id), ''))
FROM player_result t
UNION ALL
SELECT 'game_snapshot', count(*), NULL
FROM game_snapshot;
