/*
 * Copyright 2007 - 2026 Ralf Wisser.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package net.sf.jailer.ui.ai;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.sun.net.httpserver.HttpServer;

import junit.framework.TestCase;
import net.sf.jailer.ui.ai.AIProviderConfig.ProviderType;

public class XinduProviderTest extends TestCase {

    public void testDefaultsAndUsageStatistics() {
        AIProviderConfig config = new AIProviderConfig(ProviderType.XINDU, null, null, null, 0);
        assertEquals("Xindu", config.providerType.toString());
        assertEquals("https://xindu.xyz/v1/responses", config.apiUrl);
        assertEquals("gpt-6.3-astra", config.model);
        assertTrue(config.providerType.requiresApiKey);
        assertEquals(4, ProviderType.AIMLAPI.ordinal());
        assertEquals(5, ProviderType.TRUSTEDROUTER.ordinal());
        assertEquals(6, ProviderType.XINDU.ordinal());
    }

    public void testConnectionUsesTheSelectedEndpoint() throws IOException {
        String path = ProviderType.XINDU.expectedUrlPath();
        assertEquals("/v1/responses", path);
        JsonNode responses = probe(path, "gpt-6.3-astra", false);
        assertTrue(responses.path("input").isArray());
        assertEquals(1024, responses.path("max_output_tokens").asInt());
        assertFalse(responses.has("messages"));

        JsonNode chat = probe("/v1/chat/completions", "claude-opus-5-6", false);
        assertTrue(chat.path("messages").isArray());
        assertEquals(1024, chat.path("max_tokens").asInt());
        assertFalse(chat.has("input"));
    }

    public void testRelativeRedirectPreservesRequest() throws IOException {
        assertTrue(probe("/v1/responses", "gpt-6.3-astra", true).has("input"));
    }

    private JsonNode probe(String path, String model, boolean redirect) throws IOException {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        AtomicInteger calls = new AtomicInteger();
        AtomicReference<String> authorization = new AtomicReference<>();
        AtomicReference<JsonNode> body = new AtomicReference<>();
        if (redirect) {
            server.createContext("/start" + path, exchange -> {
                exchange.getResponseHeaders().set("Location", path);
                exchange.sendResponseHeaders(307, -1);
                exchange.close();
            });
        }
        server.createContext(path, exchange -> {
            calls.incrementAndGet();
            authorization.set(exchange.getRequestHeaders().getFirst("Authorization"));
            body.set(new ObjectMapper().readTree(exchange.getRequestBody()));
            byte[] answer = (path.endsWith("/responses")
                    ? "{\"status\":\"completed\",\"output_text\":\"OK\"}"
                    : "{\"choices\":[{\"message\":{\"content\":\"OK\"}}]}").getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().set("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, answer.length);
            exchange.getResponseBody().write(answer);
            exchange.close();
        });
        server.start();
        try {
            String url = "http://127.0.0.1:" + server.getAddress().getPort() + (redirect ? "/start" : "") + path;
            AIQueryAssistant.testConnection(new AIProviderConfig(ProviderType.XINDU, url, "fixture", model, 1024), null);
            assertEquals(1, calls.get());
            assertEquals("Bearer fixture", authorization.get());
            assertEquals(model, body.get().path("model").asText());
            return body.get();
        } finally {
            server.stop(0);
        }
    }

    public void testRedirectsStayOnTheOriginalService() {
        String url = ProviderType.XINDU.defaultApiUrl;
        assertTrue(AIQueryAssistant.mayForwardCredentials(url, "/v2/responses"));
        assertTrue(AIQueryAssistant.mayForwardCredentials(url, "https://xindu.xyz:443/v2/responses"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(url, "https://other.example/v1/responses"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(url, "http://xindu.xyz/v1/responses"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(url, "https://xindu.xyz:8443/v1/responses"));
    }
}
