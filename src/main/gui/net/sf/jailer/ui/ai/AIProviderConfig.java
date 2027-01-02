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

/**
 * Immutable configuration for an AI provider (endpoint, credentials, model).
 */
public class AIProviderConfig {

    public enum ProviderType {
        OPENROUTER(
                "OpenRouter",
                "https://openrouter.ai/api/v1/chat/completions",
                "google/gemma-3-27b-it",
                true),
        OPENAI_COMPATIBLE(
            "OpenAI-compatible",
            "https://api.openai.com/v1/chat/completions",
            "gpt-4o-mini",
            true),
        ANTHROPIC(
        		"Anthropic",
                "https://api.anthropic.com/v1/messages",
                "claude-haiku-4-5-20251001",
                true),
        OLLAMA(
            "Ollama",
            "http://localhost:11434/v1/chat/completions",
            "llama3.2",
            false),
        // Appended rather than inserted: the ordinal is recorded in the usage statistics.
        AIMLAPI(
            "AI/ML API",
            "https://api.aimlapi.com/v1/chat/completions",
            "google/gemma-3-27b-it",
            true),
        TRUSTEDROUTER(
            "TrustedRouter",
            "https://api.trustedrouter.com/v1/chat/completions",
            "google/gemma-3-27b-it",
            true),
        XINDU(
            "Xindu",
            "https://xindu.xyz/v1/responses",
            "gpt-6.3-astra",
            true),
        MARTLLM(
            "MartLLM",
            "https://api.martllm.com/v1/chat/completions",
            "google/gemma-3-27b-it",
            true),
        INFER(
            "Infer",
            "https://infer.flow7.org/v1/chat/completions",
            "infer/claude-sonnet-5-6:low-cost",
            true),
        AIAPI_NETWORK(
            "AI API (aiapi.network)",
            "https://api.aiapi.network/v1/chat/completions",
            "deepseek-v4.1-flash-1214",
            true),
        QUICKSILVERPRO(
            "QuickSilver Pro",
            "https://api.quicksilverpro.io/v1/chat/completions",
            "deepseek-v4.1-flash-1214",
            true);

        public final String displayName;
        public final String defaultApiUrl;
        public final String defaultModel;
        public final boolean requiresApiKey;

        ProviderType(String displayName, String defaultApiUrl, String defaultModel, boolean requiresApiKey) {
            this.displayName = displayName;
            this.defaultApiUrl = defaultApiUrl;
            this.defaultModel = defaultModel;
            this.requiresApiKey = requiresApiKey;
        }

        /**
         * The URL path segment a valid endpoint for this provider is expected to end in,
         * derived from {@link #defaultApiUrl}.
         */
        public String expectedUrlPath() {
            try {
                String path = new java.net.URL(defaultApiUrl).getPath();
                return (path == null || path.isEmpty()) ? defaultApiUrl : path;
            } catch (java.net.MalformedURLException e) {
                return defaultApiUrl;
            }
        }

        @Override
        public String toString() {
            return displayName;
        }
    }

    public static final int DEFAULT_MAX_TOKENS = 8192;

    public final ProviderType providerType;
    public final String apiUrl;
    public final String apiKey;
    public final String model;
    public final int maxTokens;

    public AIProviderConfig(ProviderType providerType, String apiUrl, String apiKey, String model, int maxTokens) {
        this.providerType = providerType;
        this.apiUrl = (apiUrl != null && !apiUrl.isEmpty()) ? apiUrl : providerType.defaultApiUrl;
        this.apiKey = apiKey != null ? apiKey : "";
        this.model = (model != null && !model.isEmpty()) ? model : providerType.defaultModel;
        this.maxTokens = maxTokens > 0 ? maxTokens : DEFAULT_MAX_TOKENS;
    }
}
