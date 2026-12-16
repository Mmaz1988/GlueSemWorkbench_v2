package webservice.rest;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import webservice.rest.dtos.GswbBatchOutput;

import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;

/** The storage API (uvicorn) drops the body of a request that offers an HTTP/2 upgrade. */
public class GswbRedisSessionServiceTest {

    @Test
    void savesABatchWithoutOfferingAnUpgradeAndReadsItBack() throws Exception {
        AtomicReference<String> stored = new AtomicReference<>();
        AtomicReference<String> upgrade = new AtomicReference<>();
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/gswb_batch_session/", exchange -> {
            if (exchange.getRequestMethod().equals("PUT")) {
                upgrade.set(exchange.getRequestHeaders().getFirst("Upgrade"));
                stored.set(new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
            }
            byte[] answer = stored.get().getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, answer.length);
            exchange.getResponseBody().write(answer);
            exchange.close();
        });
        server.start();
        try {
            GswbRedisSessionService service = new GswbRedisSessionService(new ObjectMapper(),
                    "http://127.0.0.1:" + server.getAddress().getPort());
            service.saveBatchOutput("a session", new GswbBatchOutput(new HashMap<>(), "two items"));

            assertNull(upgrade.get(), "no h2c upgrade is offered");
            assertEquals("two items", service.loadBatchOutput("a session").report);
        } finally {
            server.stop(0);
        }
    }
}
