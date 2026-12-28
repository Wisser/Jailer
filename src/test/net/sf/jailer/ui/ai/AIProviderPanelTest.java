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
import java.io.File;
import java.lang.reflect.Field;
import java.net.URI;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.List;

import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JPasswordField;
import javax.swing.JTextField;
import javax.swing.SwingUtilities;

import junit.framework.TestCase;
import net.sf.jailer.ui.Environment;
import net.sf.jailer.ui.ai.AIProviderConfig.ProviderType;
import net.sf.jailer.ui.util.StringObfuscator;
import net.sf.jailer.ui.util.UISettings;

public class AIProviderPanelTest extends TestCase {
    private static final String CUSTOM_URL = "https://gateway.example.test/team/v1/chat/completions";
    private static final StringObfuscator OBFUSCATOR = new StringObfuscator();

    private File temp;
    private Field home, properties;
    private Object previousHome, previousProperties;

    @Override
    protected void setUp() throws Exception {
        // Give the real UISettings file and its process-wide cache a private home.
        temp = Files.createTempDirectory("jailer-provider-").toFile();
        home = Environment.class.getDeclaredField("home");
        properties = UISettings.class.getDeclaredField("properties");
        home.setAccessible(true);
        properties.setAccessible(true);
        previousHome = home.get(null);
        previousProperties = properties.get(null);
        home.set(null, temp);
        properties.set(null, null);
    }

    @Override
    protected void tearDown() throws Exception {
        home.set(null, previousHome);
        properties.set(null, previousProperties);
        Files.deleteIfExists(new File(temp, ".uisettings").toPath());
        Files.delete(temp.toPath());
    }

    private static void legacySettings() {
        UISettings.store(AIProviderPanel.SETTING_PROVIDER, ProviderType.OPENAI_COMPATIBLE.name());
        UISettings.store(AIProviderPanel.SETTING_API_URL, CUSTOM_URL);
        UISettings.store(AIProviderPanel.SETTING_MODEL, "custom/model");
        UISettings.store("aiApiKey", OBFUSCATOR.encrypt("legacy-key"));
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

    public void testLegacyKeyBelongsOnlyToTheSavedProvider() throws Exception {
        legacySettings();
        SwingUtilities.invokeAndWait(() -> {
            AIProviderPanel panel = new AIProviderPanel();
            assertEquals("legacy-key", panel.getApiKey());
            select(panel, ProviderType.AIMLAPI);
            assertEquals("", panel.getApiKey());
            assertEquals(ProviderType.AIMLAPI.defaultApiUrl, panel.getConfig().apiUrl);
            assertEquals(ProviderType.AIMLAPI.defaultModel, panel.getConfig().model);
            panel.saveSettings();
            assertNull(UISettings.restore("aiApiKey"));
            AIProviderPanel reopened = new AIProviderPanel();
            assertEquals("", reopened.getApiKey());
            select(reopened, ProviderType.OPENAI_COMPATIBLE);
            assertEquals("legacy-key", reopened.getApiKey());
            assertEquals(CUSTOM_URL, reopened.getConfig().apiUrl);
            assertEquals("custom/model", reopened.getConfig().model);
        });
    }

    public void testClearingAKeyDoesNotRestoreTheLegacyValue() throws Exception {
        legacySettings();
        SwingUtilities.invokeAndWait(() -> {
            AIProviderPanel panel = new AIProviderPanel();
            ((JPasswordField) panel.getApiKeyComponent()).setText("");
            panel.saveSettings();
            assertEquals("", new AIProviderPanel().getApiKey());
            assertFalse(button(panel, "Save").isEnabled());
        });
    }

    public void testLegacyKeyWithoutAnOwnerIsNeverAssignedToTheNextProvider() throws Exception {
        UISettings.store("aiApiKey", OBFUSCATOR.encrypt("unassigned-key"));
        SwingUtilities.invokeAndWait(() -> {
            AIProviderPanel panel = new AIProviderPanel();
            assertEquals("", panel.getApiKey());
            select(panel, ProviderType.AIMLAPI);
            panel.saveSettings();
            assertEquals("", new AIProviderPanel().getApiKey());
            select(panel, ProviderType.OPENROUTER);
            assertEquals("", panel.getApiKey());
        });
    }

    public void testSavedEmptyKeyTakesPrecedenceOverLegacyKey() throws Exception {
        legacySettings();
        UISettings.store(AIProviderPanel.SETTING_API_KEY_PREFIX + "OPENAI_COMPATIBLE", "");
        SwingUtilities.invokeAndWait(() -> assertEquals("", new AIProviderPanel().getApiKey()));
    }

    public void testSwitchingNeverPairsAStoredKeyWithAnotherProvidersUrl() throws Exception {
        legacySettings();
        UISettings.store(AIProviderPanel.SETTING_API_KEY_PREFIX + "AIMLAPI", OBFUSCATOR.encrypt("another-key"));
        SwingUtilities.invokeAndWait(() -> {
            AIProviderPanel panel = new AIProviderPanel();
            select(panel, ProviderType.AIMLAPI);
            assertEquals("another-key", panel.getApiKey());
            assertEquals(ProviderType.AIMLAPI.defaultApiUrl, panel.getConfig().apiUrl);
            select(panel, ProviderType.OPENAI_COMPATIBLE);
            assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
            assertEquals("custom/model", panel.getConfig().model);
        });
    }

    public void testConnectionButtonRequiresKeysOnlyWhereNeeded() throws Exception {
        SwingUtilities.invokeAndWait(() -> {
            AIProviderPanel panel = new AIProviderPanel();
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
        });
    }

    public void testKeyAndHelpLinksFollowTheProviderNotTheEndpoint() throws Exception {
        SwingUtilities.invokeAndWait(() -> {
            List<URI> opened = new ArrayList<>();
            AIProviderPanel panel = new AIProviderPanel((uri, parent) -> opened.add(uri));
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
        });
    }

    public void testXinduRestoresOnlyItsOwnKeyAndDefaultEndpoint() throws Exception {
        legacySettings();
        UISettings.store(AIProviderPanel.SETTING_API_KEY_PREFIX + "XINDU", OBFUSCATOR.encrypt("xindu-key"));
        SwingUtilities.invokeAndWait(() -> {
            AIProviderPanel panel = new AIProviderPanel();
            select(panel, ProviderType.XINDU);
            assertEquals("xindu-key", panel.getApiKey());
            assertEquals("https://xindu.xyz/v1/responses", panel.getConfig().apiUrl);
            assertEquals("gpt-6.3-astra", panel.getConfig().model);
            select(panel, ProviderType.OPENAI_COMPATIBLE);
            assertEquals("legacy-key", panel.getApiKey());
            assertEquals(CUSTOM_URL, panel.getConfig().apiUrl);
        });
    }
}
