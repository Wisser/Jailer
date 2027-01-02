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

import java.awt.Component;
import java.awt.Container;
import java.awt.event.KeyEvent;
import java.lang.reflect.InvocationTargetException;
import java.net.URI;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JPasswordField;
import javax.swing.JTextField;
import javax.swing.SwingUtilities;

import junit.framework.TestCase;
import junit.framework.TestResult;
import net.sf.jailer.ui.ai.AIProviderConfig.ProviderType;
import net.sf.jailer.ui.util.StringObfuscator;

public class AIProviderPanelTest extends TestCase {
    private static final String CUSTOM_URL = "https://gateway.example.test/team/v1/chat/completions";
    private static final StringObfuscator OBFUSCATOR = new StringObfuscator();

    // JUnit 3 creates a fresh test case for each method. Reopened panels share only that test's settings.
    private final Map<String, Object> settings = new HashMap<>();
    private final List<URI> opened = new ArrayList<>();

    @Override
    public void run(TestResult result) {
        if (SwingUtilities.isEventDispatchThread()) {
            super.run(result);
            return;
        }
        try {
            SwingUtilities.invokeAndWait(() -> super.run(result));
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            result.addError(this, ex);
        } catch (InvocationTargetException ex) {
            result.addError(this, ex.getCause());
        }
    }

    private AIProviderPanel createPanel() {
        return new AIProviderPanel(settings::get, settings::put, (uri, parent) -> opened.add(uri));
    }

    private void legacySettings() {
        settings.put(AIProviderPanel.SETTING_PROVIDER, ProviderType.OPENAI_COMPATIBLE.name());
        settings.put(AIProviderPanel.SETTING_API_URL, CUSTOM_URL);
        settings.put(AIProviderPanel.SETTING_MODEL, "custom/model");
        settings.put("aiApiKey", OBFUSCATOR.encrypt("legacy-key"));
    }

    private static void select(AIProviderPanel panel, ProviderType type) {
        for (Component component : panel.getComponents()) {
            if (component instanceof JComboBox) {
                ((JComboBox<?>) component).setSelectedItem(type);
                return;
            }
        }
        fail("Missing provider selector");
    }

    private static JButton button(Container root, String label) {
        for (Component child : root.getComponents()) {
            if (child instanceof JButton && label.equals(((JButton) child).getText())) return (JButton) child;
            if (child instanceof Container) {
                JButton match = button((Container) child, label);
                if (match != null) return match;
            }
        }
        return null;
    }

    public void testLegacyKeyBelongsOnlyToTheSavedProvider() {
        legacySettings();
        AIProviderPanel panel = createPanel();
        assertEquals("legacy-key", panel.getApiKey());
        select(panel, ProviderType.AIMLAPI);
        assertEquals("", panel.getApiKey());
        assertEquals(ProviderType.AIMLAPI.defaultApiUrl, panel.getConfig().apiUrl);
        assertEquals(ProviderType.AIMLAPI.defaultModel, panel.getConfig().model);
        panel.saveSettings();
        assertNull(settings.get("aiApiKey"));
        AIProviderPanel reopened = createPanel();
        assertEquals("", reopened.getApiKey());
        select(reopened, ProviderType.OPENAI_COMPATIBLE);
        assertEquals("legacy-key", reopened.getApiKey());
        assertEquals(CUSTOM_URL, reopened.getConfig().apiUrl);
        assertEquals("custom/model", reopened.getConfig().model);
    }

    public void testClearingAKeyDoesNotRestoreTheLegacyValue() {
        legacySettings();
        AIProviderPanel panel = createPanel();
        ((JPasswordField) panel.getApiKeyComponent()).setText("");
        panel.saveSettings();
        assertEquals("", createPanel().getApiKey());
        assertFalse(button(panel, "Save").isEnabled());
    }

    public void testLegacyKeyWithoutAnOwnerIsNeverAssignedToTheNextProvider() {
        settings.put("aiApiKey", OBFUSCATOR.encrypt("unassigned-key"));
        AIProviderPanel panel = createPanel();
        assertEquals("", panel.getApiKey());
        select(panel, ProviderType.AIMLAPI);
        panel.saveSettings();
        assertEquals("", createPanel().getApiKey());
        select(panel, ProviderType.OPENROUTER);
        assertEquals("", panel.getApiKey());
    }

    public void testSavedEmptyKeyTakesPrecedenceOverLegacyKey() {
        legacySettings();
        settings.put(AIProviderPanel.SETTING_API_KEY_PREFIX + "OPENAI_COMPATIBLE", "");
        assertEquals("", createPanel().getApiKey());
    }

    public void testSwitchingNeverPairsAStoredKeyWithAnotherProvidersUrl() {
        legacySettings();
        settings.put(AIProviderPanel.SETTING_API_KEY_PREFIX + "AIMLAPI", OBFUSCATOR.encrypt("another-key"));
        AIProviderPanel panel = createPanel();
        select(panel, ProviderType.AIMLAPI);
        assertEquals("another-key", panel.getApiKey());
        assertEquals(ProviderType.AIMLAPI.defaultApiUrl, panel.getConfig().apiUrl);
        select(panel, ProviderType.OPENAI_COMPATIBLE);
        assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
        assertEquals("custom/model", panel.getConfig().model);
    }

    public void testConnectionButtonRequiresKeysOnlyWhereNeeded() {
        AIProviderPanel panel = createPanel();
        assertEquals(ProviderType.OPENROUTER, panel.getConfig().providerType);
        JButton test = button(panel, "Test Connection");
        select(panel, ProviderType.AIMLAPI);
        assertFalse(test.isEnabled());
        JPasswordField key = (JPasswordField) panel.getApiKeyComponent();
        key.setText("fixture");
        assertTrue(test.isEnabled());
        key.setText("  ");
        assertFalse(test.isEnabled());
        select(panel, ProviderType.OLLAMA);
        assertTrue(test.isEnabled());
    }

    public void testKeyAndHelpLinksFollowTheProviderNotTheEndpoint() {
        AIProviderPanel panel = createPanel();
        JButton key = button(panel, "Get API Key");
        JButton help = button(panel, "Help");
        assertTrue(key.isFocusable());
        assertEquals(KeyEvent.VK_K, key.getMnemonic());
        help.doClick(0);
        key.doClick(0);
        assertEquals("https://wisser.github.io/Jailer/openrouter-setup.html", opened.get(0).toString());
        assertEquals("https://openrouter.ai/settings/keys", opened.get(1).toString());
        select(panel, ProviderType.AIMLAPI);
        key.doClick(0);
        assertEquals("https://aimlapi.com/app/keys", opened.get(2).toString());
        for (ProviderType type : new ProviderType[] {ProviderType.OLLAMA, ProviderType.OPENAI_COMPATIBLE}) {
            select(panel, type);
            assertFalse(key.isVisible());
            assertFalse(key.isEnabled());
        }
        select(panel, ProviderType.XINDU);
        assertTrue(key.isVisible());
        assertTrue(key.isEnabled());
        for (Component field : panel.getComponents()) {
            if (field instanceof JTextField && ((JTextField) field).getText().equals(ProviderType.XINDU.defaultApiUrl)) {
                ((JTextField) field).setText(CUSTOM_URL);
            }
        }
        assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
        assertEquals(3, opened.size());
        key.doClick(0);
        help.doClick(0);
        assertEquals("https://xindu.xyz", opened.get(3).toString());
        assertEquals("https://wisser.github.io/Jailer/ai-assistant.html#providers", opened.get(4).toString());
    }

    public void testMartLlmKeyLinkOpensItsKeyPage() {
        AIProviderPanel panel = createPanel();
        JButton key = button(panel, "Get API Key");
        select(panel, ProviderType.MARTLLM);
        assertTrue(key.isVisible());
        key.doClick(0);
        assertEquals("https://martllm.com/signup?ref=agent:jailer&next=/dashboard/keys", opened.get(0).toString());
    }

    public void testInfronKeepsItsOwnKeyAndModelPrefix() {
        legacySettings();
        settings.put(AIProviderPanel.SETTING_API_KEY_PREFIX + "INFRON", OBFUSCATOR.encrypt("infron-key"));
        AIProviderPanel panel = createPanel();
        ProviderType infron = ProviderType.valueOf("INFRON");
        select(panel, infron);
        assertEquals(9, ProviderType.AIAPI_NETWORK.ordinal());
        assertTrue(infron.requiresApiKey);
        assertEquals("infron-key", panel.getApiKey());
        assertEquals("https://llm.onerouter.pro/v1/chat/completions", panel.getConfig().apiUrl);
        assertEquals("openai/gpt-4o-mini", panel.getConfig().model);
        button(panel, "Get API Key").doClick(0);
        assertEquals("https://infron.ai/dashboard/apiKeys", opened.get(0).toString());
        select(panel, ProviderType.OPENAI_COMPATIBLE);
        assertEquals("legacy-key", panel.getApiKey());
        assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
    }

    public void testAiapiNetworkUsesItsOwnKeyAndKeyPage() {
        legacySettings();
        settings.put(AIProviderPanel.SETTING_API_KEY_PREFIX + "AIAPI_NETWORK", OBFUSCATOR.encrypt("aiapi-network-key"));
        AIProviderPanel panel = createPanel();
        select(panel, ProviderType.AIAPI_NETWORK);
        assertEquals("aiapi-network-key", panel.getApiKey());
        assertEquals("https://api.aiapi.network/v1/chat/completions", panel.getConfig().apiUrl);
        assertEquals("deepseek-v4.1-flash-1214", panel.getConfig().model);
        JButton key = button(panel, "Get API Key");
        assertTrue(key.isVisible());
        key.doClick(0);
        assertEquals("https://aiapi.network/keys", opened.get(0).toString());
        select(panel, ProviderType.OPENAI_COMPATIBLE);
        assertEquals("legacy-key", panel.getApiKey());
        assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
    }

    public void testXinduRestoresOnlyItsOwnKeyAndDefaultEndpoint() {
        legacySettings();
        settings.put(AIProviderPanel.SETTING_API_KEY_PREFIX + "XINDU", OBFUSCATOR.encrypt("xindu-key"));
        AIProviderPanel panel = createPanel();
        select(panel, ProviderType.XINDU);
        assertEquals("xindu-key", panel.getApiKey());
        assertEquals("https://xindu.xyz/v1/responses", panel.getConfig().apiUrl);
        assertEquals("gpt-6.3-astra", panel.getConfig().model);
        select(panel, ProviderType.OPENAI_COMPATIBLE);
        assertEquals("legacy-key", panel.getApiKey());
        assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
    }

    public void testTrustedRouterUsesItsOwnKeyAndKeyPage() {
        legacySettings();
        settings.put(AIProviderPanel.SETTING_API_KEY_PREFIX + "TRUSTEDROUTER", OBFUSCATOR.encrypt("trustedrouter-key"));
        AIProviderPanel panel = createPanel();
        select(panel, ProviderType.TRUSTEDROUTER);
        assertEquals("trustedrouter-key", panel.getApiKey());
        assertEquals("https://api.trustedrouter.com/v1/chat/completions", panel.getConfig().apiUrl);
        assertEquals("google/gemma-3-27b-it", panel.getConfig().model);
        JButton key = button(panel, "Get API Key");
        assertTrue(key.isVisible());
        assertTrue(key.isEnabled());
        key.doClick(0);
        assertEquals(1, opened.size());
        assertEquals("https://trustedrouter.com/console/api-keys", opened.get(0).toString());
        select(panel, ProviderType.OPENAI_COMPATIBLE);
        assertEquals("legacy-key", panel.getApiKey());
        assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
    }

    public void testInferUsesItsOwnKeyAndKeyPage() {
        legacySettings();
        settings.put(AIProviderPanel.SETTING_API_KEY_PREFIX + "INFER", OBFUSCATOR.encrypt("infer-key"));
        AIProviderPanel panel = createPanel();
        select(panel, ProviderType.INFER);
        assertEquals("infer-key", panel.getApiKey());
        assertEquals("https://infer.flow7.org/v1/chat/completions", panel.getConfig().apiUrl);
        assertEquals("infer/claude-sonnet-5-6:low-cost", panel.getConfig().model);
        JButton key = button(panel, "Get API Key");
        assertTrue(key.isVisible());
        assertTrue(key.isEnabled());
        key.doClick(0);
        assertEquals(1, opened.size());
        assertEquals("https://infer.flow7.org/app#/keys", opened.get(0).toString());
        select(panel, ProviderType.OPENAI_COMPATIBLE);
        assertEquals("legacy-key", panel.getApiKey());
        assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
    }
}
