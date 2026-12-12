package labyrinth.server.persistence;

import org.flywaydb.core.Flyway;
import org.junit.jupiter.api.Test;
import org.springframework.jdbc.core.simple.JdbcClient;
import org.springframework.jdbc.datasource.DriverManagerDataSource;
import org.testcontainers.containers.PostgreSQLContainer;
import org.testcontainers.junit.jupiter.Container;
import org.testcontainers.junit.jupiter.Testcontainers;

import java.util.List;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/** Upgrades a database that already holds finished games to the latest schema. */
@Testcontainers(disabledWithoutDocker = true)
class MigrationUpgradeTest {

    @Container
    static final PostgreSQLContainer<?> POSTGRES = new PostgreSQLContainer<>("postgres:17-alpine");

    private static Flyway flyway(DriverManagerDataSource ds, String target) {
        return Flyway.configure().dataSource(ds).cleanDisabled(false).target(target).load();
    }

    @Test
    void finishedGameSurvivesDroppingTheUsernameColumn() {
        var ds = new DriverManagerDataSource(POSTGRES.getJdbcUrl(), POSTGRES.getUsername(), POSTGRES.getPassword());
        flyway(ds, "latest").clean();
        flyway(ds, "2").migrate();

        var jdbc = JdbcClient.create(ds);
        var gameId = UUID.randomUUID();
        jdbc.sql("""
                INSERT INTO game (id, instance_id, server_name, status, started_at, ended_at, board_width, board_height,
                                  treasure_card_count, bonus_count, turn_time_s, game_duration_s, player_count)
                VALUES (?, 'vm1:8082', 'Team02 #1', 'FINISHED', now(), now(), 7, 7, 24, 3, 30, 1800, 1)
                """).param(gameId).update();
        jdbc.sql("""
                INSERT INTO player_result (game_id, player_id, username, is_bot, placement, score, treasures_collected,
                                           steps_taken, tiles_pushed, achievements, ended_game)
                VALUES (?, ?, 'Anna', false, 1, 300, 6, 40, 12, 'RUNNER', true)
                """).params(gameId, UUID.randomUUID()).update();
        assertTrue(columnsOfPlayerResult(jdbc).contains("username"));
        int before = jdbc.sql("SELECT count(*) FROM player_result").query(Integer.class).single();

        flyway(ds, "latest").migrate();

        assertFalse(columnsOfPlayerResult(jdbc).contains("username"));
        assertEquals(before, jdbc.sql("SELECT count(*) FROM player_result").query(Integer.class).single());
        assertEquals(300, jdbc.sql("SELECT score FROM player_result WHERE game_id = ?").param(gameId)
                .query(Integer.class).single());
    }

    private static List<String> columnsOfPlayerResult(JdbcClient jdbc) {
        return jdbc.sql("SELECT column_name FROM information_schema.columns WHERE table_name = 'player_result'")
                .query(String.class).list();
    }
}
