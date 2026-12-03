-- Nightly cleanup (data retention), the first step of backup/backup.sh, run as
-- labyrinth_owner with psql. One transaction; running it again right away changes
-- nothing. Prints one line with the number of games per rule (no names).
--
-- 1. A game still IN_GAME whose snapshot (or, without one, whose start) is older
--    than 24 h is over: no client reconnects after that, and a server restores a
--    snapshot only within 120 s. It becomes ABORTED, ended at the last time it was
--    seen, and its snapshot (player names, reconnect tokens) is deleted.
-- 2. Results are kept 90 days after the game ended: FINISHED and ABORTED games
--    whose ended_at is older are deleted with their snapshot and result rows.
--    Only these two states: a running game is never deleted, whatever its
--    timestamps say.
\set ON_ERROR_STOP on
\set QUIET on
BEGIN;

CREATE TEMP TABLE stale ON COMMIT DROP AS
SELECT g.id, s.updated_at IS NOT NULL AS had_snapshot,
       coalesce(s.updated_at, g.started_at) AS last_seen
FROM game g
LEFT JOIN game_snapshot s ON s.game_id = g.id
WHERE g.status = 'IN_GAME'
  AND coalesce(s.updated_at, g.started_at) < now() - interval '24 hours';

UPDATE game g
SET status = 'ABORTED', ended_at = stale.last_seen
FROM stale
WHERE g.id = stale.id AND g.status = 'IN_GAME';

DELETE FROM game_snapshot WHERE game_id IN (SELECT id FROM stale);

SELECT count(*) FILTER (WHERE had_snapshot) AS aborted_stale_snapshot,
       count(*) FILTER (WHERE NOT had_snapshot) AS aborted_without_snapshot
FROM stale \gset

CREATE TEMP TABLE expired ON COMMIT DROP AS
SELECT id
FROM game
WHERE status IN ('FINISHED', 'ABORTED')
  AND ended_at < now() - interval '90 days';

DELETE FROM game_snapshot WHERE game_id IN (SELECT id FROM expired);
DELETE FROM player_result WHERE game_id IN (SELECT id FROM expired);
DELETE FROM game WHERE id IN (SELECT id FROM expired);

SELECT count(*) AS deleted_expired FROM expired \gset

COMMIT;
\echo maintenance: aborted_stale_snapshot=:aborted_stale_snapshot aborted_without_snapshot=:aborted_without_snapshot deleted_expired=:deleted_expired
