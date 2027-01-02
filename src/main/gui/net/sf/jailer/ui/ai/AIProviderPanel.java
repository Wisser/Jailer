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

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Component;
import java.awt.GridBagConstraints;
import java.awt.GridBagLayout;
import java.awt.Insets;
import java.awt.event.ItemEvent;
import java.awt.event.KeyEvent;
import java.net.URI;
import java.util.Collections;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BiConsumer;
import java.util.function.Function;

import javax.swing.ImageIcon;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JFormattedTextField;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JPasswordField;
import javax.swing.JSeparator;
import javax.swing.JSpinner;
import javax.swing.JTextField;
import javax.swing.SpinnerNumberModel;
import javax.swing.SwingWorker;
import javax.swing.UIManager;

import net.sf.jailer.ui.BrowserLauncher;
import net.sf.jailer.ui.UIUtil;
import net.sf.jailer.ui.ai.AIProviderConfig.ProviderType;
import net.sf.jailer.ui.util.StringObfuscator;
import net.sf.jailer.ui.util.UISettings;

/**
 * Reusable Swing panel for configuring an AI provider (endpoint, API key, model).
 * Loads from and saves to {@link UISettings}.
 */
public class AIProviderPanel extends JPanel {

    private static final long serialVersionUID = 1L;

    static final String SETTING_PROVIDER        = "AiProviderType";
    static final String SETTING_API_URL         = "AiApiUrl";
    static final String SETTING_MODEL           = "AiModel";
    static final String SETTING_API_KEY_PREFIX  = "AiApiKey_";
    static final String SETTING_MAX_TOKENS      = "AiMaxTokens";
    private static final String LEGACY_API_KEY  = "aiApiKey";

    private static final StringObfuscator STRING_OBFUSCATOR = new StringObfuscator();

    private final Function<String, Object> readSetting;
    private final BiConsumer<String, Object> writeSetting;
    private final JComboBox<ProviderType> providerCombo;
    private final JTextField urlField;
    private final JTextField modelField;
    private final JPasswordField apiKeyField;
    private final JSpinner maxTokensSpinner;
    private final JFormattedTextField maxTokensField;
    private String maxTokensLastText;
    private final JButton saveButton;
    private final JButton testButton;
    private boolean connectionVerified = true;
    private Map<ProviderType, String> defaultModelOverrides = Collections.emptyMap();

    public AIProviderPanel() {
        this(UISettings::restore, UISettings::store, BrowserLauncher::openURL);
    }

    AIProviderPanel(Function<String, Object> readSetting, BiConsumer<String, Object> writeSetting,
            BiConsumer<URI, Component> openUrl) {
        super(new GridBagLayout());
        this.readSetting = readSetting;
        this.writeSetting = writeSetting;

        ProviderType savedProvider = loadProviderType();
        String savedUrl       = (String) readSetting.apply(SETTING_API_URL);
        String savedModel     = (String) readSetting.apply(SETTING_MODEL);
        String savedKey       = loadApiKey(savedProvider);
        int    savedMaxTokens = loadMaxTokens();

        providerCombo  = new JComboBox<>(ProviderType.values());
        providerCombo.setSelectedItem(savedProvider);

        urlField    = new JTextField(savedUrl   != null ? savedUrl   : savedProvider.defaultApiUrl, 36);
        urlField.setToolTipText(urlFieldTooltip(savedProvider));
        modelField  = new JTextField(savedModel != null ? savedModel : savedProvider.defaultModel,   20);
        apiKeyField = new JPasswordField(36);
        if (savedKey != null) {
            apiKeyField.setText(savedKey);
        }
        maxTokensSpinner = new JSpinner(new SpinnerNumberModel(savedMaxTokens, 256, 32768, 256));
        JSpinner.NumberEditor maxTokensEditor = (JSpinner.NumberEditor) maxTokensSpinner.getEditor();
        maxTokensEditor.getFormat().setGroupingUsed(false);
        maxTokensField = maxTokensEditor.getTextField();
        maxTokensField.setText(String.valueOf(savedMaxTokens));
        maxTokensField.setColumns(5);

        JButton getKey = new JButton("Get API Key");
        getKey.setMnemonic(KeyEvent.VK_K);
        getKey.addActionListener(e -> openUrl.accept(URI.create(e.getActionCommand()), this));
        configureKeyButton(getKey, savedProvider);
        saveButton = buttonWithIcon("Save", "/buttonok.png");
        testButton = buttonWithIcon("Test Connection", "/sync.png");
        addProviderFields(getKey);
        addConnectionControls(openUrl);
        listenForChanges(getKey);
        updateSaveButton();
        updateTestButton();
    }

    private static JButton buttonWithIcon(String text, String resource) {
        JButton button = new JButton(text);
        ImageIcon icon = UIUtil.readImage(resource);
        if (icon != null) {
            button.setIcon(UIUtil.scaleIcon(button, icon));
        }
        return button;
    }

    private void addProviderFields(JButton getKey) {
        // 5-column grid:
        //  row 0: Provider [combo]  URL [field, wide x2]
        //  row 1: Model [field]     Max tokens [spinner]  Reset
        //  row 2: API Key [field and optional link, spans cols 1-4]
        //  row 3: test row (spans all)

        GridBagConstraints lc = new GridBagConstraints();
        lc.anchor = GridBagConstraints.WEST;
        lc.insets = new Insets(2, 4, 2, 4);
        GridBagConstraints fc = new GridBagConstraints();
        fc.fill = GridBagConstraints.HORIZONTAL;
        fc.insets = new Insets(2, 0, 2, 8);

        GridBagConstraints sec = new GridBagConstraints();
        sec.gridx = 0; sec.gridy = 0; sec.gridwidth = 5; sec.insets = new Insets(2, 0, 2, 8); sec.fill = GridBagConstraints.HORIZONTAL; add(new JSeparator(), sec);
        
        // row 0
        lc.gridx = 0; lc.gridy = 1; add(new JLabel("Provider"), lc);
        fc.gridx = 1; fc.gridy = 1; fc.weightx = 0.25; add(providerCombo, fc);
        lc.gridx = 2; lc.gridy = 1; add(new JLabel("URL"), lc);
        fc.gridx = 3; fc.gridy = 1; fc.gridwidth = 2; fc.weightx = 1.0; add(urlField, fc);
        fc.gridwidth = 1; fc.weightx = 0;

        // row 1
        lc.gridx = 0; lc.gridy = 2; add(new JLabel("Model"), lc);
        fc.gridx = 1; fc.gridy = 2; add(modelField, fc);
        JLabel limitLabel = new JLabel("Max tokens");
        limitLabel.setLabelFor(maxTokensSpinner);
        limitLabel.setToolTipText("Maximum number of tokens in the response");
        lc.gridx = 2; lc.gridy = 2; add(limitLabel, lc);
        GridBagConstraints sc = new GridBagConstraints();
        sc.gridx = 3; sc.gridy = 2; sc.insets = new Insets(2, 0, 2, 8); sc.anchor = GridBagConstraints.WEST;
        add(maxTokensSpinner, sc);

        JButton resetButton = buttonWithIcon("Reset", "/reset_64.png");
        resetButton.setToolTipText("Reset this provider to its defaults");
        resetButton.addActionListener(e -> {
            int choice = JOptionPane.showConfirmDialog(
                this,
                "Reset all fields to their defaults for the selected provider?",
                "Reset to Default",
                JOptionPane.YES_NO_OPTION);
            if (choice != JOptionPane.YES_OPTION) {
                return;
            }
            ProviderType current = (ProviderType) providerCombo.getSelectedItem();
            urlField.setText(current.defaultApiUrl);
            modelField.setText(current.defaultModel);
            apiKeyField.setText("");
            maxTokensSpinner.setValue(AIProviderConfig.DEFAULT_MAX_TOKENS);
        });

        GridBagConstraints rc = new GridBagConstraints();
        rc.gridx = 4; rc.gridy = 2;
        rc.anchor = GridBagConstraints.EAST;
        rc.insets = new Insets(2, 8, 2, 8);
        add(resetButton, rc);

        // row 2
        JLabel apiKeyLabel = new JLabel("API Key");
        apiKeyLabel.setLabelFor(apiKeyField);
        lc.gridx = 0; lc.gridy = 3; add(apiKeyLabel, lc);
        JPanel keyRow = new JPanel(new BorderLayout(8, 0));
        keyRow.setOpaque(false);
        keyRow.add(apiKeyField, BorderLayout.CENTER);
        keyRow.add(getKey, BorderLayout.EAST);
        fc.gridx = 1; fc.gridy = 3; fc.gridwidth = 4; fc.weightx = 1.0; add(keyRow, fc);
    }

    private void addConnectionControls(BiConsumer<URI, Component> openUrl) {
        JButton cancelTestButton = new JButton("Cancel");
        cancelTestButton.setVisible(false);
        JLabel testStatusLabel = new JLabel();

        bindConnectionTest(cancelTestButton, testStatusLabel);
        saveButton.addActionListener(e -> saveSettings());
        JButton helpButton = buttonWithIcon("Help", "/help.png");
        helpButton.setToolTipText("Open the setup help page in the browser");
        helpButton.addActionListener(e -> openUrl.accept(URI.create(
                providerCombo.getSelectedItem() == ProviderType.OPENROUTER
                        ? "https://wisser.github.io/Jailer/openrouter-setup.html"
                        : "https://wisser.github.io/Jailer/ai-assistant.html#providers"), this));

        JPanel testRowLeft = new JPanel(new java.awt.FlowLayout(java.awt.FlowLayout.LEFT, 4, 0));
        testRowLeft.setOpaque(false);
        testRowLeft.add(saveButton);
        testRowLeft.add(testButton);
        testRowLeft.add(cancelTestButton);
        testRowLeft.add(testStatusLabel);

        JPanel testRowRight = new JPanel(new java.awt.FlowLayout(java.awt.FlowLayout.RIGHT, 4, 0));
        testRowRight.setOpaque(false);
        testRowRight.add(helpButton);

        JPanel testRow = new JPanel(new BorderLayout());
        testRow.setOpaque(false);
        testRow.add(testRowLeft, BorderLayout.CENTER);
        testRow.add(testRowRight, BorderLayout.EAST);

        GridBagConstraints trc = new GridBagConstraints();
        trc.gridx = 0; trc.gridy = 4; trc.gridwidth = 5;
        trc.fill = GridBagConstraints.HORIZONTAL; trc.weightx = 1.0;
        trc.insets = new Insets(4, 0, 2, 0);
        add(testRow, trc);
    }

    private void bindConnectionTest(JButton cancelTestButton, JLabel testStatusLabel) {
        AtomicReference<Runnable> abortRef = new AtomicReference<>();
        SwingWorker<?,?>[] workerHolder = { null };

        cancelTestButton.addActionListener(e -> {
            Runnable abort = abortRef.get();
            if (abort != null) abort.run();
            if (workerHolder[0] != null) workerHolder[0].cancel(true);
        });

        testButton.addActionListener(e -> {
            testButton.setEnabled(false);
            cancelTestButton.setVisible(true);
            testStatusLabel.setForeground(UIManager.getColor("Label.foreground"));
            testStatusLabel.setText("Testing...");
            AIProviderConfig cfg = getConfig();
            SwingWorker<Void, Void> worker = new SwingWorker<Void, Void>() {
                @Override
                protected Void doInBackground() throws Exception {
                    AIQueryAssistant.testConnection(cfg, abortRef);
                    return null;
                }
                @Override
                protected void done() {
                    cancelTestButton.setVisible(false);
                    try {
                        get();
                        testStatusLabel.setForeground(new Color(0, 140, 0));
                        testStatusLabel.setText("Connection successful");
                        markConnectionVerified();
                    } catch (java.util.concurrent.CancellationException ex) {
                        testStatusLabel.setForeground(UIManager.getColor("Label.foreground"));
                        testStatusLabel.setText("Cancelled");
                        markConnectionFailed();
                    } catch (Exception ex) {
                        testStatusLabel.setForeground(Color.RED);
                        testStatusLabel.setText("Connection failed");
                        markConnectionFailed();
                        Throwable cause = ex.getCause() != null ? ex.getCause() : ex;
                        UIUtil.showException(AIProviderPanel.this, "Test Connection", cause);
                    }
                }
            };
            workerHolder[0] = worker;
            worker.execute();
        });
    }

    private void listenForChanges(JButton getKey) {
        providerCombo.addItemListener(e -> {
            if (e.getStateChange() != ItemEvent.SELECTED) {
                return;
            }
            ProviderType next = (ProviderType) providerCombo.getSelectedItem();
            // Load the endpoint and model together with the selected provider's key.
            urlField.setText(savedValue(next, SETTING_API_URL, next.defaultApiUrl));
            urlField.setCaretPosition(0);
            urlField.setToolTipText(urlFieldTooltip(next));
            modelField.setText(savedValue(next, SETTING_MODEL, effectiveDefault(next)));
            modelField.setCaretPosition(0);
            configureKeyButton(getKey, next);
            String key = loadApiKey(next);
            apiKeyField.setText(key != null ? key : "");
            updateSaveButton();
            markConnectionFailed();
        });

        javax.swing.event.DocumentListener dl = new javax.swing.event.DocumentListener() {
            public void insertUpdate(javax.swing.event.DocumentEvent e) { updateSaveButton(); markConnectionFailed(); }
            public void removeUpdate(javax.swing.event.DocumentEvent e) { updateSaveButton(); markConnectionFailed(); }
            public void changedUpdate(javax.swing.event.DocumentEvent e) { updateSaveButton(); markConnectionFailed(); }
        };
        urlField.getDocument().addDocumentListener(dl);
        modelField.getDocument().addDocumentListener(dl);
        apiKeyField.getDocument().addDocumentListener(dl);
        maxTokensLastText = maxTokensField.getText();
        maxTokensField.getDocument().addDocumentListener(new javax.swing.event.DocumentListener() {
            public void insertUpdate(javax.swing.event.DocumentEvent e) { onMaxTokensTextChanged(); }
            public void removeUpdate(javax.swing.event.DocumentEvent e) { onMaxTokensTextChanged(); }
            public void changedUpdate(javax.swing.event.DocumentEvent e) { onMaxTokensTextChanged(); }
        });
        maxTokensSpinner.addChangeListener(e -> { updateSaveButton(); markConnectionFailed(); });
    }

    private static void configureKeyButton(JButton button, ProviderType type) {
        // Only link to known issuers, never to a user-editable API endpoint.
        String url;
        switch (type) {
            case OPENROUTER: url = "https://openrouter.ai/settings/keys"; break;
            case ANTHROPIC:  url = "https://console.anthropic.com"; break;
            case AIMLAPI:    url = "https://aimlapi.com/app/keys"; break;
            case TRUSTEDROUTER: url = "https://trustedrouter.com/console/api-keys"; break;
            case XINDU:      url = "https://xindu.xyz"; break;
            case MARTLLM:    url = "https://martllm.com/signup?ref=agent:jailer&next=/dashboard/keys"; break;
            case INFER:      url = "https://infer.flow7.org/app#/keys"; break;
            case AIAPI_NETWORK: url = "https://aiapi.network/keys"; break;
            case QUICKSILVERPRO: url = "https://quicksilverpro.io/dashboard/?utm_source=jailer"; break;
            default:         url = null;
        }
        button.setActionCommand(url);
        button.setToolTipText(url);
        button.setEnabled(url != null);
        button.setVisible(url != null);
    }

    private static String urlFieldTooltip(ProviderType type) {
        return "Full endpoint URL for this provider, e.g. a path ending in \"" + type.expectedUrlPath()
                + "\" — not just the server's base URL.";
    }

    /** Returns the API key currently entered (trimmed). */
    public String getApiKey() {
        return new String(apiKeyField.getPassword()).trim();
    }

    /** Returns the API key field so callers can request focus on validation failure. */
    public Component getApiKeyComponent() {
        return apiKeyField;
    }

    /** Builds an {@link AIProviderConfig} from the current field values. */
    public AIProviderConfig getConfig() {
        try {
            maxTokensSpinner.commitEdit();
        } catch (java.text.ParseException ignored) {
        }
        return new AIProviderConfig(
            (ProviderType) providerCombo.getSelectedItem(),
            urlField.getText().trim(),
            getApiKey(),
            modelField.getText().trim(),
            (Integer) maxTokensSpinner.getValue()
        );
    }

    public void setDefaultModelOverrides(Map<ProviderType, String> overrides) {
        this.defaultModelOverrides = overrides;
        ProviderType current = (ProviderType) providerCombo.getSelectedItem();
        if (current != null && overrides.containsKey(current)) {
            String savedModel = (String) readSetting.apply(SETTING_MODEL);
            if (savedModel == null) {
                modelField.setText(overrides.get(current));
            }
        }
    }

    private String effectiveDefault(ProviderType pt) {
        return defaultModelOverrides.getOrDefault(pt, pt.defaultModel);
    }

    private String savedValue(ProviderType provider, String setting, String fallback) {
        String name = provider == loadProviderType() ? setting : setting + "_" + provider.name();
        Object value = readSetting.apply(name);
        return value instanceof String ? (String) value : fallback;
    }

    /** Persists the current settings to {@link UISettings}. */
    public void saveSettings() {
        AIProviderConfig config = getConfig();
        // The unqualified fields describe the last saved provider. Preserve only
        // its saved values, never the draft being edited when the selection changed.
        ProviderType previous = loadProviderType();
        Object legacy = readSetting.apply(LEGACY_API_KEY);
        if (previous != config.providerType && previous.name().equals(readSetting.apply(SETTING_PROVIDER))) {
            writeSetting.accept(SETTING_API_URL + "_" + previous.name(), readSetting.apply(SETTING_API_URL));
            writeSetting.accept(SETTING_MODEL + "_" + previous.name(), readSetting.apply(SETTING_MODEL));
            String key = SETTING_API_KEY_PREFIX + previous.name();
            if (legacy instanceof String && readSetting.apply(key) == null) {
                writeSetting.accept(key, legacy);
            }
        }
        if (legacy != null) writeSetting.accept(LEGACY_API_KEY, null);
        writeSetting.accept(SETTING_PROVIDER,   config.providerType.name());
        writeSetting.accept(SETTING_API_URL,    config.apiUrl);
        writeSetting.accept(SETTING_MODEL,      config.model);
        writeSetting.accept(SETTING_MAX_TOKENS, String.valueOf(config.maxTokens));
        writeSetting.accept(SETTING_API_KEY_PREFIX + config.providerType.name(),
                STRING_OBFUSCATOR.encrypt(config.apiKey));
        updateSaveButton();
    }

    private void updateSaveButton() {
        saveButton.setEnabled(!isSaved());
    }

    private void onMaxTokensTextChanged() {
        UIUtil.invokeLater(() -> {
            String text = maxTokensField.getText();
            if (text.equals(maxTokensLastText)) {
                return;
            }
            maxTokensLastText = text;
            updateSaveButton();
            markConnectionFailed();
        });
    }

    private void updateTestButton() {
        ProviderType type = (ProviderType) providerCombo.getSelectedItem();
        testButton.setEnabled(!connectionVerified && (!type.requiresApiKey || !getApiKey().isEmpty()));
    }

    public void markConnectionVerified() {
        connectionVerified = true;
        updateTestButton();
        saveSettings();
    }

    public void markConnectionFailed() {
        connectionVerified = false;
        updateTestButton();
    }

    private boolean isSaved() {
        ProviderType pt = (ProviderType) providerCombo.getSelectedItem();
        if (pt != loadProviderType()) return false;
        Object storedUrl = readSetting.apply(SETTING_API_URL);
        String expectedUrl = storedUrl instanceof String ? (String) storedUrl : pt.defaultApiUrl;
        if (!urlField.getText().trim().equals(expectedUrl)) return false;
        Object storedModel = readSetting.apply(SETTING_MODEL);
        String expectedModel = storedModel instanceof String ? (String) storedModel : pt.defaultModel;
        if (!modelField.getText().trim().equals(expectedModel)) return false;
        try {
            if (Integer.parseInt(maxTokensField.getText().trim()) != loadMaxTokens()) return false;
        } catch (NumberFormatException ex) {
            return false;
        }
        String storedKey = loadApiKey(pt);
        if (!getApiKey().equals(storedKey != null ? storedKey : "")) return false;
        return true;
    }

    private ProviderType loadProviderType() {
        Object stored = readSetting.apply(SETTING_PROVIDER);
        if (stored instanceof String) {
            try {
                return ProviderType.valueOf((String) stored);
            } catch (IllegalArgumentException ignored) {
            }
        }
        return ProviderType.OPENROUTER; 
    }

    private int loadMaxTokens() {
        Object stored = readSetting.apply(SETTING_MAX_TOKENS);
        if (stored instanceof String) {
            try {
                int v = Integer.parseInt((String) stored);
                if (v >= 256 && v <= 32768) return v;
            } catch (NumberFormatException ignored) {
            }
        }
        return AIProviderConfig.DEFAULT_MAX_TOKENS;
    }

    private String loadApiKey(ProviderType providerType) {
        Object perProvider = readSetting.apply(SETTING_API_KEY_PREFIX + providerType.name());
        if (perProvider instanceof String) {
            // An explicit empty value clears the key, even on an upgraded installation.
            return ((String) perProvider).isEmpty() ? "" : deobfuscate((String) perProvider);
        }
        if (!providerType.name().equals(readSetting.apply(SETTING_PROVIDER))) return null;
        Object legacy = readSetting.apply(LEGACY_API_KEY);
        return legacy instanceof String ? deobfuscate((String) legacy) : null;
    }

    private static String deobfuscate(String value) {
        return STRING_OBFUSCATOR.decrypt(value);
    }
}

