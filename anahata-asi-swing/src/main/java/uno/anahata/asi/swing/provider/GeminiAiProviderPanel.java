/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.provider;

import java.awt.Component;
import java.io.IOException;
import java.util.Objects;
import javax.swing.DefaultListCellRenderer;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JTextField;
import javax.swing.UIManager;
import lombok.NonNull;
import org.apache.commons.lang3.StringUtils;
import org.jdesktop.swingx.prompt.PromptSupport;
import uno.anahata.asi.gemini.GeminiAiProvider;
import uno.anahata.asi.swing.AbstractSwingAsiContainer;
import uno.anahata.asi.swing.AbstractAiProviderPanel;

/**
 * Specialized Swing configuration panel for Google Gemini AI providers.
 * <p>
 * Exposes Gemini-specific options such as toggling Google Cloud Vertex AI endpoints.
 * </p>
 *
 * @author anahata
 */
public class GeminiAiProviderPanel extends AbstractAiProviderPanel<GeminiAiProvider> {

    /**
     * Checkbox to toggle Google Cloud Vertex AI endpoint usage.
     */
    private JCheckBox vertexCheck;

    /**
     * Editable combo box allowing selection or custom entry of the Google GenAI API version.
     */
    private JComboBox<String> apiVersionCombo;

    /**
     * Constructs a new uninitialized GeminiAiProviderPanel.
     */
    public GeminiAiProviderPanel() {
        super();
    }

    /**
     * {@inheritDoc}
     * <p>Adds the Gemini-specific 'Use Vertex AI' toggle control to the form panel.</p>
     */
    @Override
    public void init(@NonNull AbstractSwingAsiContainer container, @NonNull GeminiAiProvider provider, Runnable removeCallback) {
        super.init(container, provider, removeCallback);
        formPanel.add(new JLabel("Use Vertex AI:"), "gaptop 5");
        vertexCheck = new JCheckBox("", provider.isVertex());
        vertexCheck.setOpaque(false);
        vertexCheck.setToolTipText("Use Google Cloud Vertex AI endpoint instead of the standard Google AI Studio.");
        formPanel.add(vertexCheck, "span 2, wrap");

        formPanel.add(new JLabel("API Version:"), "gaptop 5");
        String defaultLabel = provider.isVertex()
                ? "Default (SDK auto)"
                : "Default (v1beta REST / v1alpha Live)";
        apiVersionCombo = new JComboBox<>(GeminiAiProvider.SUPPORTED_API_VERSIONS.toArray(new String[0]));
        apiVersionCombo.setEditable(true);
        apiVersionCombo.setSelectedItem(StringUtils.defaultString(provider.getApiVersion()));
        if (apiVersionCombo.getEditor().getEditorComponent() instanceof JTextField editorField) {
            PromptSupport.setPrompt(defaultLabel, editorField);
            PromptSupport.setFocusBehavior(PromptSupport.FocusBehavior.SHOW_PROMPT, editorField);
            PromptSupport.setForeground(UIManager.getColor("Label.disabledForeground"), editorField);
        }
        apiVersionCombo.setRenderer(new DefaultListCellRenderer() {
            /**
             * {@inheritDoc}
             * <p>Renders the empty option with the provider's effective default description while keeping the underlying value blank.</p>
             */
            @Override
            public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected, boolean cellHasFocus) {
                Object display = (value == null || value.toString().isBlank()) ? defaultLabel : value;
                return super.getListCellRendererComponent(list, display, index, isSelected, cellHasFocus);
            }
        });
        apiVersionCombo.setToolTipText("Optional Google GenAI API version passed via HttpOptions.apiVersion (e.g. v1, v1beta, v1beta1, v1alpha). Leave blank for " + defaultLabel + ".");
        formPanel.add(apiVersionCombo, "wmax 300, span 2, wrap");
    }

    /**
     * {@inheritDoc}
     * <p>Checks both standard fields and the Vertex AI toggle state.</p>
     */
    @Override
    public boolean isModified() {
        if (super.isModified()) {
            return true;
        }
        if (vertexCheck != null && vertexCheck.isSelected() != provider.isVertex()) {
            return true;
        }
        if (apiVersionCombo != null && !Objects.equals(getSelectedApiVersion(), StringUtils.trimToNull(provider.getApiVersion()))) {
            return true;
        }
        return false;
    }

    /**
     * {@inheritDoc}
     * <p>Synchronizes standard fields, the Vertex AI toggle state, and the API version override to the provider domain.</p>
     */
    @Override
    public void syncToProvider() throws IOException {
        super.syncToProvider();
        if (vertexCheck != null) {
            provider.setVertex(vertexCheck.isSelected());
        }
        if (apiVersionCombo != null) {
            provider.setApiVersion(getSelectedApiVersion());
        }
    }

    /**
     * Reads the currently selected or typed API version from {@link #apiVersionCombo},
     * normalizing blank input to {@code null}.
     *
     * @return The trimmed API version identifier, or {@code null} when default behavior is selected.
     */
    private String getSelectedApiVersion() {
        Object value = apiVersionCombo.isEditable()
                ? apiVersionCombo.getEditor().getItem()
                : apiVersionCombo.getSelectedItem();
        return value == null ? null : StringUtils.trimToNull(value.toString());
    }
}
