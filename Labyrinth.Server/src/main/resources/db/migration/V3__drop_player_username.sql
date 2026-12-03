-- Player names were never read back from the results table; stop storing them.
ALTER TABLE player_result DROP COLUMN username;
