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
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

import com.sun.net.httpserver.HttpServer;

import junit.framework.TestCase;
import net.sf.jailer.ExecutionContext;
import net.sf.jailer.datamodel.DataModel;
import net.sf.jailer.ui.ai.AIProviderConfig.ProviderType;

public class AIQueryAssistantTest extends TestCase {

    private HttpServer server;
    private final AtomicInteger requests = new AtomicInteger();
    private volatile String reply = "{}";

    @Override
    protected void setUp() throws IOException {
        server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/", exchange -> {
            requests.incrementAndGet();
            exchange.getRequestBody().close();
            byte[] bytes = reply.getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().set("Content-Type", reply.startsWith("data:") ? "text/event-stream" : "application/json");
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        server.start();
    }

    @Override
    protected void tearDown() {
        server.stop(0);
    }

    private AIProviderConfig config(ProviderType provider, String path, String key) {
        return new AIProviderConfig(provider, "http://127.0.0.1:" + server.getAddress().getPort() + path,
                key, "test-model", 100);
    }

    public void testInfronUsesAPublicCatalogAndAuthenticatesChat() throws IOException {
        AtomicReference<String> catalogAuth = new AtomicReference<>();
        AtomicReference<String> chatAuth = new AtomicReference<>();
        AtomicReference<JsonNode> chat = new AtomicReference<>();
        server.createContext("/v1/models", exchange -> {
            catalogAuth.set(exchange.getRequestHeaders().getFirst("Authorization"));
            byte[] body = ("{\"data\":[{\"id\":\"gpt-4o-mini\",\"context_length\":4096},"
                    + "{\"id\":\"openai/gpt-4o-mini\",\"context_length\":128000}]}").getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(body);
            }
        });
        server.createContext("/v1/chat/completions", exchange -> {
            chatAuth.set(exchange.getRequestHeaders().getFirst("Authorization"));
            chat.set(new ObjectMapper().readTree(exchange.getRequestBody()));
            byte[] body = "{\"choices\":[{\"message\":{\"content\":\"OK\"}}]}".getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, body.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(body);
            }
        });
        AIProviderConfig config = new AIProviderConfig(ProviderType.valueOf("INFRON"),
                "http://127.0.0.1:" + server.getAddress().getPort() + "/v1/chat/completions",
                "test-key", null, 512);
        assertEquals(Integer.valueOf(128000), AIQueryAssistant.fetchContextWindowTokens(config));
        assertNull(catalogAuth.get());
        AIQueryAssistant.testConnection(config, null);
        assertEquals("Bearer test-key", chatAuth.get());
        assertEquals("openai/gpt-4o-mini", chat.get().path("model").asText());
        assertTrue(chat.get().path("messages").isArray());
    }

    public void testInfronRedirectsStayOnTheOriginalOrigin() {
        String url = "https://llm.onerouter.pro/v1/chat/completions";
        assertTrue(AIQueryAssistant.mayForwardCredentials(url, "/v1/chat/completions/"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(url, "https://other.example/v1/chat/completions"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(url, "http://llm.onerouter.pro/v1/chat/completions"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(url, "https://llm.onerouter.pro:8443/v1/chat/completions"));
    }

    public void testConnectionRequiresKeyBeforeSending() throws IOException {
        for (String key : new String[] { "", "  \t " }) {
            try {
                AIQueryAssistant.testConnection(config(ProviderType.OPENAI_COMPATIBLE, "/v1/responses", key), null);
                fail("Expected a missing key error");
            } catch (IOException e) {
                assertTrue(e.getMessage(), e.getMessage().contains("No API key"));
            }
        }
        assertEquals(0, requests.get());
    }

    public void testOllamaConnectionNeedsNoKeyOrGeneratedText() throws IOException {
        AIQueryAssistant.testConnection(config(ProviderType.OLLAMA, "/v1/chat/completions", ""), null);
        assertEquals(1, requests.get());
    }

    public void testConnectionReportsErrorInSuccessfulHttpResponseWithoutRetry() {
        reply = "{\"error\":{\"message\":\"quota exceeded\"}}";
        try {
            AIQueryAssistant.testConnection(config(ProviderType.OPENAI_COMPATIBLE, "/v1/chat/completions", "test-key"), null);
            fail("Expected a provider error");
        } catch (IOException e) {
            assertTrue(e.getMessage(), e.getMessage().contains("quota exceeded"));
        }
        assertEquals(1, requests.get());
    }

    private String generateSQL() throws Exception {
        ExecutionContext context = new ExecutionContext();
        context.setDatamodelFolder("out/test/empty-ai-model");
        return AIQueryAssistant.generateSQL("test", Collections.emptyList(), new DataModel(context), "SQL",
                config(ProviderType.OPENAI_COMPATIBLE, "/v1/responses", "test-key"), "Schema: {schema}", null);
    }

    private void assertRejected(String reason) throws Exception {
        try {
            fail("Accepted partial SQL: " + generateSQL());
        } catch (IOException e) {
            assertTrue(e.getMessage(), e.getMessage().contains(reason));
        }
        assertEquals(1, requests.get());
    }

    public void testCompletedResponseWithNullError() throws Exception {
        reply = "{\"status\":\"completed\",\"error\":null,\"output\":[],\"output_text\":\"SELECT 1;\"}";
        assertEquals("SELECT 1", generateSQL());
    }

    public void testIncompleteResponseDoesNotReturnPartialSql() throws Exception {
        reply = "{\"status\":\"incomplete\",\"incomplete_details\":{\"reason\":\"max_output_tokens\"},"
                + "\"output\":[],\"output_text\":\"DELETE FROM orders\"}";
        assertRejected("max_output_tokens");
    }

    public void testUnfinishedMessageInCompletedResponseIsNotSql() throws Exception {
        reply = "{\"status\":\"completed\",\"output\":[{\"type\":\"message\",\"status\":\"incomplete\","
                + "\"content\":[{\"type\":\"output_text\",\"text\":\"SELECT a FROM t\"}]}]}";
        assertRejected("incomplete");
    }

    public void testFailedResponseDoesNotReturnMessageText() throws Exception {
        reply = "{\"status\":\"failed\",\"output\":[{\"type\":\"message\","
                + "\"content\":[{\"type\":\"output_text\",\"text\":\"DELETE FROM orders\"}]}]}";
        assertRejected("failed");
    }

    public void testFailedStreamDiscardsEarlierDeltas() throws Exception {
        reply = "data: {\"type\":\"response.output_text.delta\",\"delta\":\"DELETE FROM orders\"}\n\n"
                + "data: {\"type\":\"response.failed\",\"response\":{\"status\":\"failed\","
                + "\"error\":{\"message\":\"upstream failed\"}}}\n\n";
        assertRejected("upstream failed");
    }

    public void testIncompleteStreamDiscardsEarlierDeltas() throws Exception {
        reply = "data: {\"type\":\"response.output_text.delta\",\"delta\":\"DELETE FROM orders\"}\n\n"
                + "data: {\"type\":\"response.incomplete\",\"response\":{\"status\":\"incomplete\","
                + "\"incomplete_details\":{\"reason\":\"content_filter\"}}}\n\n";
        assertRejected("content_filter");
    }

    public void testStreamErrorDiscardsEarlierDeltas() throws Exception {
        reply = "data: {\"type\":\"response.output_text.delta\",\"delta\":\"DELETE FROM orders\"}\n\n"
                + "data: {\"type\":\"error\",\"message\":\"upstream unavailable\"}\n\n";
        assertRejected("upstream unavailable");
    }
}
