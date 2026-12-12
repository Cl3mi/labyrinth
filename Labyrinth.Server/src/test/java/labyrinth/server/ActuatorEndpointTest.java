package labyrinth.server;

import static org.assertj.core.api.Assertions.assertThat;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.web.server.LocalManagementPort;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.core.env.Environment;

class ActuatorEndpointTest {

    private static HttpResponse<String> get(int port, String path) throws Exception {
        return HttpClient.newHttpClient().send(
                HttpRequest.newBuilder(URI.create("http://127.0.0.1:" + port + path)).GET().build(),
                HttpResponse.BodyHandlers.ofString());
    }

    // Spring Boot turns metric export off in tests; enable it for the Prometheus endpoint.
    @SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT,
            properties = {"management.server.port=0", "management.prometheus.metrics.export.enabled=true"})
    @Nested
    class Exposure {
        @LocalServerPort int gamePort;
        @LocalManagementPort int managementPort;
        @Autowired Environment env;

        @Test
        void prometheusServesJvmMetrics() throws Exception {
            HttpResponse<String> r = get(managementPort, "/actuator/prometheus");
            assertThat(r.statusCode()).as("prometheus status").isEqualTo(200);
            assertThat(r.body()).contains("jvm_memory_used_bytes");
        }

        @Test
        void livenessIsUp() throws Exception {
            assertThat(get(managementPort, "/actuator/health/liveness").statusCode()).isEqualTo(200);
        }

        @Test
        void gamePortDoesNotServeActuator() throws Exception {
            assertThat(get(gamePort, "/actuator/prometheus").statusCode()).isEqualTo(404);
        }

        @Test
        void nothingElseIsExposed() throws Exception {
            assertThat(get(managementPort, "/actuator/env").statusCode()).isEqualTo(404);
            assertThat(get(managementPort, "/actuator/heapdump").statusCode()).isEqualTo(404);
        }

        @Test
        void lobbyUrlStillResolves() {
            assertThat(env.getProperty("management.api.url")).isEqualTo("http://127.0.0.1:9");
        }
    }

    @SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT,
            properties = {
                "management.server.port=0",
                "spring.flyway.enabled=false",
                "spring.datasource.hikari.connection-timeout=1000",
                "spring.datasource.url=jdbc:postgresql://127.0.0.1:9/none"
            })
    @Nested
    class DatabaseDown {
        @LocalManagementPort int managementPort;

        @Test
        void livenessIgnoresDatabase() throws Exception {
            assertThat(get(managementPort, "/actuator/health/liveness").statusCode()).isEqualTo(200);
        }
    }
}
