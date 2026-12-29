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
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.net.InetSocketAddress;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicReference;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;

import junit.framework.TestCase;
import net.sf.jailer.ui.ai.AIProviderConfig.ProviderType;

/**
 * Tests for the TrustedRouter provider entry.
 *
 * Requests to "http://api.trustedrouter.com" are routed through a local HTTP proxy, so no
 * real network access is needed and the requests (including redirects) can be inspected.
 */
public class TrustedRouterProviderTest extends TestCase {

    private static final String FAKE_KEY = "test-key-not-a-real-secret";

    /** One request as seen by the fake proxy. */
    private static class Seen {
        final String method;
        final String uri;
        final String host;
        final String authorization;
        final String title;

        Seen(HttpExchange ex) {
            method = ex.getRequestMethod();
            uri = ex.getRequestURI().toString();
            host = ex.getRequestHeaders().getFirst("Host");
            authorization = ex.getRequestHeaders().getFirst("Authorization");
            title = ex.getRequestHeaders().getFirst("X-Title");
        }
    }

    private interface Responder {
        void respond(HttpExchange ex) throws IOException;
    }

    private HttpServer proxy;
    private final List<Seen> seen = new CopyOnWriteArrayList<>();
    private volatile Responder responder;

    @Override
    protected void setUp() throws Exception {
        proxy = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        proxy.createContext("/", ex -> {
            seen.add(new Seen(ex));
            ex.getRequestBody().close();
            responder.respond(ex);
        });
        proxy.start();
        System.setProperty("http.proxyHost", "127.0.0.1");
        System.setProperty("http.proxyPort", String.valueOf(proxy.getAddress().getPort()));
    }

    @Override
    protected void tearDown() throws Exception {
        System.clearProperty("http.proxyHost");
        System.clearProperty("http.proxyPort");
        proxy.stop(0);
    }

    private static void send(HttpExchange ex, int status, String location, String body) throws IOException {
        byte[] bytes = body.getBytes(StandardCharsets.UTF_8);
        if (location != null) {
            ex.getResponseHeaders().set("Location", location);
        }
        ex.getResponseHeaders().set("Content-Type", "application/json");
        ex.sendResponseHeaders(status, bytes.length == 0 ? -1 : bytes.length);
        if (bytes.length > 0) {
            try (OutputStream os = ex.getResponseBody()) {
                os.write(bytes);
            }
        }
        ex.close();
    }

    private static Object postChat(String url) throws Throwable {
        Method m = AIQueryAssistant.class.getDeclaredMethod("postWithHttpURLConnection", String.class, String.class,
                byte[].class, boolean.class, boolean.class, String.class, AtomicReference.class);
        m.setAccessible(true);
        byte[] body = "{\"model\":\"google/gemma-3-27b-it\",\"messages\":[]}".getBytes(StandardCharsets.UTF_8);
        try {
            return m.invoke(null, url, FAKE_KEY, body, false, false, "/v1/chat/completions", null);
        } catch (InvocationTargetException e) {
            throw e.getCause();
        }
    }

    public void testProviderEntry() throws Exception {
        ProviderType pt = ProviderType.valueOf("TRUSTEDROUTER");
        assertEquals("TrustedRouter", pt.toString());
        URL url = new URL(pt.defaultApiUrl);
        assertEquals("https", url.getProtocol());
        assertEquals("api.trustedrouter.com", url.getHost());
        assertEquals("/v1/chat/completions", pt.expectedUrlPath());
        assertTrue(pt.requiresApiKey);
        assertEquals("google/gemma-3-27b-it", pt.defaultModel);
    }

    public void testExistingProvidersKeepTheirOrdinals() {
        // the ordinal is recorded in the usage statistics, so new entries must be appended
        assertEquals(4, ProviderType.AIMLAPI.ordinal());
        assertEquals(5, ProviderType.TRUSTEDROUTER.ordinal());
    }

    public void testRedirectRules() {
        String chat = "https://api.trustedrouter.com/v1/chat/completions";
        assertTrue(AIQueryAssistant.mayForwardCredentials(chat, "/v2/chat/completions"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(chat, "https://evil.example.com/v1/chat/completions"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(chat, "https://api.trustedrouter.com.evil.example.com/v1"));
        assertFalse(AIQueryAssistant.mayForwardCredentials(chat, "http://api.trustedrouter.com/v1/chat/completions"));
        // a guarded host may not redirect to the other one either
        assertFalse(AIQueryAssistant.mayForwardCredentials(chat, "https://api.aimlapi.com/v1/chat/completions"));
    }

    public void testKeyIsNotForwardedToForeignHostOnRedirect() throws Throwable {
        responder = ex -> send(ex, 307, "http://evil.example.com/v1/chat/completions", "");
        try {
            postChat("http://api.trustedrouter.com/v1/chat/completions");
            fail("redirect to a foreign host must be refused");
        } catch (IOException expected) {
            assertTrue(expected.getMessage(), expected.getMessage().contains("Refusing to send the API key"));
        }
        assertEquals(1, seen.size());
        assertEquals("api.trustedrouter.com", seen.get(0).host);
        assertEquals("Bearer " + FAKE_KEY, seen.get(0).authorization);
    }

    public void testOnlyTrustedRouterRequestsNameTheApplication() throws Throwable {
        responder = ex -> send(ex, 200, null, "{\"choices\":[{\"message\":{\"content\":\"OK\"}}]}");
        assertNotNull(postChat("http://api.trustedrouter.com/v1/chat/completions"));
        assertNotNull(postChat("http://api.aimlapi.com/v1/chat/completions"));
        assertEquals(2, seen.size());
        assertEquals("Jailer", seen.get(0).title);
        assertNull(seen.get(1).title);
    }

    public void testContextWindowIsReadFromPublicModelListWithoutKey() {
        responder = ex -> {
            if (ex.getRequestURI().getPath().equals("/v1/models")) {
                send(ex, 200, null, "{\"data\":["
                        + "{\"id\":\"vendor/other\",\"context_length\":4096},"
                        + "{\"id\":\"vendor/test-model-x\",\"context_length\":123456}]}");
            } else {
                send(ex, 404, null, "{}");
            }
        };
        AIProviderConfig config = new AIProviderConfig(ProviderType.TRUSTEDROUTER,
                "http://api.trustedrouter.com/v1/chat/completions", FAKE_KEY, "vendor/test-model-x", 0);
        assertEquals(Integer.valueOf(123456), AIQueryAssistant.fetchContextWindowTokens(config));
        assertEquals(1, seen.size());
        assertEquals("api.trustedrouter.com", seen.get(0).host);
        assertNull("the public model list must be fetched without the API key", seen.get(0).authorization);
    }

    public void testOpenRouterContextWindowIsStillReadFromItsOwnPath() {
        responder = ex -> {
            if (ex.getRequestURI().getPath().equals("/api/v1/models")) {
                send(ex, 200, null, "{\"data\":[{\"id\":\"vendor/test-model-y\",\"context_length\":65536}]}");
            } else {
                send(ex, 404, null, "{}");
            }
        };
        AIProviderConfig config = new AIProviderConfig(ProviderType.OPENROUTER,
                "http://openrouter.ai/api/v1/chat/completions", FAKE_KEY, "vendor/test-model-y", 0);
        assertEquals(Integer.valueOf(65536), AIQueryAssistant.fetchContextWindowTokens(config));
        assertEquals("Bearer " + FAKE_KEY, seen.get(0).authorization);
    }
}
