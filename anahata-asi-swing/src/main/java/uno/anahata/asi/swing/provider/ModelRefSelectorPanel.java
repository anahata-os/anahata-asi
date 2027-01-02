/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.provider;

import java.awt.Component;
import java.awt.Dimension;
import java.awt.event.FocusAdapter;
import java.awt.event.FocusEvent;
import java.awt.event.KeyAdapter;
import java.awt.event.KeyEvent;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.function.Consumer;
import java.util.function.Predicate;
import java.util.function.Supplier;
import javax.swing.DefaultComboBoxModel;
import javax.swing.DefaultListCellRenderer;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JFrame;
import javax.swing.JList;
import javax.swing.JPanel;
import javax.swing.JTextField;
import javax.swing.SwingUtilities;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import net.miginfocom.swing.MigLayout;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.AbstractAsiContainer;
import uno.anahata.asi.agi.provider.AbstractAiProvider;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.ModelRef;
import uno.anahata.asi.swing.agi.SwingAgiConfig;
import uno.anahata.asi.swing.icons.ActionIconKey;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;

/**
 * Reusable Swing component for selecting a container-scoped {@link ModelRef}
 * with a provider dropdown, live fuzzy-substring autocomplete model combo box,
 * and optional global Model Registry search button.
 * <p>
 * Shared by {@code HeaderPanel} (session active model), {@code SpeechPanel}
 * (audio/TTS model selection with optional offline fallback), and other toolkit
 * or template panels needing consistent model picking without duplicating combo
 * wiring or listener state.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ModelRefSelectorPanel extends JPanel {

    /**
     * Owning ASI container providing providers and global model registry access.
     */
    private final AbstractAsiContainer container;

    /**
     * Supplier returning the ordered list of selectable providers.
     */
    private final Supplier<List<AbstractAiProvider>> providersSupplier;

    /**
     * Optional predicate restricting which models appear (e.g. AUDIO modality
     * filter for TTS). {@code null} permits all enabled models.
     */
    private final Predicate<AbstractModel> modelFilter;

    /**
     * Optional label representing an explicit "no AI model" choice (e.g.
     * {@code "None (Offline FreeTTS)"}). When non-null, a {@code null} item is
     * prepended to the provider selector.
     */
    private final String noneLabel;

    /**
     * Provider selector combo box.
     */
    @Getter
    private final JComboBox<AbstractAiProvider> providerComboBox;

    /**
     * Editable model selector combo box with real-time case-insensitive
     * substring filtering over both display name and model ID.
     */
    @Getter
    private final JComboBox<AbstractModel> modelComboBox;

    /**
     * Optional button opening the global {@link AiModelsPanel} registry frame.
     */
    @Getter
    private final JButton searchModelsButton;

    /**
     * Cached unfiltered models list for the currently selected provider.
     */
    private List<AbstractModel> currentProviderModels = new ArrayList<>();

    /**
     * Currently selected container-scoped {@link ModelRef}, or {@code null}
     * when none is chosen.
     */
    @Getter
    private ModelRef selectedModelRef;

    /**
     * Callback notified whenever the user selects a new {@link ModelRef} (or
     * {@code null} when {@link #noneLabel} is active).
     */
    @Setter
    private Consumer<ModelRef> onModelSelected;

    /**
     * Reactive listener observing model list changes on the active provider.
     */
    private EdtPropertyChangeListener providerModelsListener;

    /**
     * Re-entrancy guard preventing programmatic updates from firing user
     * selection callbacks or recursive filter passes.
     */
    private boolean updatingUi;

    /**
     * Constructs a new {@code ModelRefSelectorPanel}.
     *
     * @param container The owning ASI container.
     * @param providersSupplier Supplier returning selectable AI providers.
     * @param modelFilter Optional predicate filtering eligible models, or
     * {@code null} for all enabled models.
     * @param noneLabel Optional label enabling a {@code null}/none selection
     * option, or {@code null} to require a provider.
     * @param swingConfig Optional {@link SwingAgiConfig} for styling the
     * square search button (when non-null, the search button is shown).
     * @param providerWidthCss MigLayout width constraint for the provider combo
     * (e.g. {@code "w 150!"}).
     * @param modelWidthCss MigLayout width constraint for the model combo (e.g.
     * {@code "w 220!"} or {@code "growx, wmin 180"}).
     * @param searchIconSize Pixel size for the search icon button.
     */
    public ModelRefSelectorPanel(
            @NonNull AbstractAsiContainer container,
            @NonNull Supplier<List<AbstractAiProvider>> providersSupplier,
            Predicate<AbstractModel> modelFilter,
            String noneLabel,
            SwingAgiConfig swingConfig,
            String providerWidthCss,
            String modelWidthCss,
            int searchIconSize
    ) {
        this.container = container;
        this.providersSupplier = providersSupplier;
        this.modelFilter = modelFilter;
        this.noneLabel = noneLabel;

        setOpaque(false);
        setLayout(new MigLayout("insets 0, fillx, gap 8", "[][grow,fill][]", "[]"));

        providerComboBox = new JComboBox<>();
        providerComboBox.setToolTipText("Select AI Provider");
        AiProviderRenderer baseProviderRenderer = new AiProviderRenderer();
        providerComboBox.setRenderer(new DefaultListCellRenderer() {
            /**
             * {@inheritDoc}
             * <p>
             * Renders the optional {@code noneLabel} for {@code null} entries
             * and delegates non-null providers to {@link AiProviderRenderer}.
             * </p>
             */
            @Override
            public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected, boolean cellHasFocus) {
                if (value == null && noneLabel != null) {
                    return super.getListCellRendererComponent(list, noneLabel, index, isSelected, cellHasFocus);
                }
                return baseProviderRenderer.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus);
            }
        });
        add(providerComboBox, StringUtils.defaultIfBlank(providerWidthCss, "w 150!"));

        modelComboBox = new JComboBox<>();
        modelComboBox.setEditable(true);
        modelComboBox.setToolTipText("Select or type to filter models by name or ID");
        modelComboBox.setRenderer(new ModelRenderer());
        add(modelComboBox, StringUtils.defaultIfBlank(modelWidthCss, "w 220!"));

        if (swingConfig != null) {
            searchModelsButton = swingConfig.createSquareButton(ActionIconKey.SEARCH, searchIconSize, "Search and view all available models");
            searchModelsButton.addActionListener(e -> showProviderRegistry());
            add(searchModelsButton);
        } else {
            searchModelsButton = null;
        }

        installListeners();
        reloadProviders();
    }

    /**
     * Installs action, focus, keyboard, and live substring-filter listeners on
     * the provider and model selectors.
     */
    private void installListeners() {
        providerComboBox.addActionListener(e -> {
            if (!updatingUi) {
                onProviderComboChanged();
            }
        });

        modelComboBox.addActionListener(e -> {
            if (updatingUi) {
                return;
            }
            Object item = modelComboBox.getSelectedItem();
            if (item instanceof AbstractModel model) {
                commitModelSelection(model, true);
            }
        });

        Component editorComp = modelComboBox.getEditor().getEditorComponent();
        if (editorComp instanceof JTextField editorField) {
            editorField.getDocument().addDocumentListener(new DocumentListener() {
                /** {@inheritDoc} */
                @Override
                public void insertUpdate(DocumentEvent e) {
                    scheduleFilterFromEditor(editorField);
                }

                /** {@inheritDoc} */
                @Override
                public void removeUpdate(DocumentEvent e) {
                    scheduleFilterFromEditor(editorField);
                }

                /** {@inheritDoc} */
                @Override
                public void changedUpdate(DocumentEvent e) {
                    scheduleFilterFromEditor(editorField);
                }
            });

            editorField.addKeyListener(new KeyAdapter() {
                /**
                 * {@inheritDoc}
                 * <p>
                 * Commits the highlighted or first matching filtered model on
                 * Enter, and restores the active model display text on Escape.
                 * </p>
                 */
                @Override
                public void keyPressed(KeyEvent e) {
                    if (e.getKeyCode() == KeyEvent.VK_ENTER) {
                        commitEditorText(editorField);
                    } else if (e.getKeyCode() == KeyEvent.VK_ESCAPE) {
                        restoreActiveModelText(editorField);
                        modelComboBox.hidePopup();
                    }
                }
            });

            editorField.addFocusListener(new FocusAdapter() {
                /**
                 * {@inheritDoc}
                 * <p>
                 * Restores canonical model display text when focus leaves the
                 * filter input.
                 * </p>
                 */
                @Override
                public void focusLost(FocusEvent e) {
                    restoreActiveModelText(editorField);
                }
            });
        }
    }

    /**
     * Schedules a real-time case-insensitive substring filter pass over the
     * active provider's models whenever the user types in the combo editor.
     *
     * @param editorField The editable text component inside
     * {@link #modelComboBox}.
     */
    private void scheduleFilterFromEditor(JTextField editorField) {
        if (updatingUi || !editorField.hasFocus()) {
            return;
        }
        String query = editorField.getText();
        SwingUtilities.invokeLater(() -> applyModelFilterQuery(editorField, query));
    }

    /**
     * Filters {@link #modelComboBox} items by case-insensitive substring match
     * against both display name and model ID while preserving the user's typed
     * text and keeping the dropdown popup visible.
     *
     * @param editorField The combo editor field.
     * @param query The current search query string.
     */
    private void applyModelFilterQuery(JTextField editorField, String query) {
        if (updatingUi) {
            return;
        }
        String normalized = StringUtils.trimToEmpty(query).toLowerCase();
        List<AbstractModel> filtered = new ArrayList<>();
        for (AbstractModel model : currentProviderModels) {
            if (normalized.isEmpty() || matchesQuery(model, normalized)) {
                filtered.add(model);
            }
        }

        int caret = editorField.getCaretPosition();
        updatingUi = true;
        try {
            DefaultComboBoxModel<AbstractModel> comboModel = new DefaultComboBoxModel<>();
            for (AbstractModel model : filtered) {
                comboModel.addElement(model);
            }
            modelComboBox.setModel(comboModel);
            modelComboBox.setSelectedItem(null);
            editorField.setText(query);
            editorField.setCaretPosition(Math.min(caret, query.length()));
        } finally {
            updatingUi = false;
        }

        if (modelComboBox.isShowing()) {
            modelComboBox.hidePopup();
            if (!filtered.isEmpty()) {
                modelComboBox.showPopup();
            }
        }
    }

    /**
     * Tests whether a model matches a lowercase substring query by display name
     * or model ID.
     *
     * @param model The model to test.
     * @param lowerQuery Lowercase query string.
     * @return {@code true} if the model matches.
     */
    private static boolean matchesQuery(AbstractModel model, String lowerQuery) {
        String id = model.getModelId() != null ? model.getModelId().toLowerCase() : "";
        String display = model.toString() != null ? model.toString().toLowerCase() : "";
        return id.contains(lowerQuery) || display.contains(lowerQuery);
    }

    /**
     * Commits the highlighted or first matching filtered model when Enter is
     * pressed in the editable filter field.
     *
     * @param editorField The combo editor field.
     */
    private void commitEditorText(JTextField editorField) {
        Object selected = modelComboBox.getSelectedItem();
        if (selected instanceof AbstractModel model) {
            commitModelSelection(model, true);
            modelComboBox.hidePopup();
            return;
        }
        if (modelComboBox.getItemCount() > 0) {
            AbstractModel first = modelComboBox.getItemAt(0);
            if (first != null) {
                commitModelSelection(first, true);
                modelComboBox.hidePopup();
                return;
            }
        }
        restoreActiveModelText(editorField);
    }

    /**
     * Restores the full unfiltered model list for the current provider and
     * displays the active model's canonical name in the editor field.
     *
     * @param editorField The combo editor field.
     */
    private void restoreActiveModelText(JTextField editorField) {
        if (updatingUi) {
            return;
        }
        AbstractModel active = getSelectedModel();
        updatingUi = true;
        try {
            DefaultComboBoxModel<AbstractModel> comboModel = new DefaultComboBoxModel<>();
            for (AbstractModel m : currentProviderModels) {
                comboModel.addElement(m);
            }
            modelComboBox.setModel(comboModel);
            if (active != null) {
                modelComboBox.setSelectedItem(active);
                editorField.setText(active.toString());
            } else {
                modelComboBox.setSelectedItem(null);
                editorField.setText("");
            }
        } finally {
            updatingUi = false;
        }
    }

    /**
     * Reloads selectable providers from {@link #providersSupplier} while
     * preserving the current {@link #selectedModelRef} when possible.
     */
    public void reloadProviders() {
        updatingUi = true;
        try {
            providerComboBox.removeAllItems();
            if (noneLabel != null) {
                providerComboBox.addItem(null);
            }
            List<AbstractAiProvider> providers = providersSupplier.get();
            if (providers != null) {
                for (AbstractAiProvider provider : providers) {
                    if (modelFilter == null || !collectFilteredModels(provider).isEmpty()) {
                        providerComboBox.addItem(provider);
                    }
                }
            }
        } finally {
            updatingUi = false;
        }
        applySelectionToUi(selectedModelRef, false);
    }

    /**
     * Programmatically selects the specified {@link ModelRef} (or {@code null}
     * if {@link #noneLabel} is configured) without invoking
     * {@link #onModelSelected}.
     *
     * @param ref The model reference to select, or {@code null}.
     */
    public void setSelectedModelRef(ModelRef ref) {
        this.selectedModelRef = ref;
        applySelectionToUi(ref, false);
    }

    /**
     * Resolves the currently selected {@link AbstractModel} in the container,
     * if any.
     *
     * @return The selected model, or {@code null} if none selected.
     */
    public AbstractModel getSelectedModel() {
        if (selectedModelRef == null || selectedModelRef.isEmpty()) {
            return null;
        }
        return selectedModelRef.resolve().orElse(null);
    }

    /**
     * Synchronizes both provider and model combo boxes to display the target
     * {@link ModelRef}.
     *
     * @param targetRef The desired reference, or {@code null}.
     * @param notifyListener Whether to notify {@link #onModelSelected} if the
     * resolved reference differs from {@code targetRef}.
     */
    private void applySelectionToUi(ModelRef targetRef, boolean notifyListener) {
        updatingUi = true;
        try {
            AbstractAiProvider matchedProvider = null;
            if (targetRef != null && StringUtils.isNotBlank(targetRef.getProviderUuid())) {
                for (int i = 0; i < providerComboBox.getItemCount(); i++) {
                    AbstractAiProvider p = providerComboBox.getItemAt(i);
                    if (p != null && targetRef.getProviderUuid().equals(p.getUuid())) {
                        matchedProvider = p;
                        break;
                    }
                }
            }

            if (matchedProvider != null) {
                providerComboBox.setSelectedItem(matchedProvider);
            } else if (noneLabel != null && (targetRef == null || targetRef.isEmpty())) {
                providerComboBox.setSelectedItem(null);
            } else if (providerComboBox.getItemCount() > 0) {
                providerComboBox.setSelectedIndex(0);
            }
        } finally {
            updatingUi = false;
        }

        AbstractAiProvider activeProvider = (AbstractAiProvider) providerComboBox.getSelectedItem();
        bindProviderModelsListener(activeProvider);
        refreshModelsComboFromProvider(activeProvider, targetRef != null ? targetRef.getModelId() : null, notifyListener);
    }

    /**
     * Handles user selection changes on {@link #providerComboBox}.
     */
    private void onProviderComboChanged() {
        AbstractAiProvider selectedProvider = (AbstractAiProvider) providerComboBox.getSelectedItem();
        bindProviderModelsListener(selectedProvider);
        String preferredModelId = selectedModelRef != null ? selectedModelRef.getModelId() : null;
        refreshModelsComboFromProvider(selectedProvider, preferredModelId, true);
    }

    /**
     * Rebinds the reactive {@code "models"} listener to the currently selected
     * provider.
     *
     * @param selectedProvider The newly active provider, or {@code null}.
     */
    private void bindProviderModelsListener(AbstractAiProvider selectedProvider) {
        if (providerModelsListener != null) {
            providerModelsListener.unbind();
            providerModelsListener = null;
        }
        if (selectedProvider != null) {
            providerModelsListener = new EdtPropertyChangeListener(this, selectedProvider, "models", evt -> {
                String preferredModelId = selectedModelRef != null ? selectedModelRef.getModelId() : null;
                refreshModelsComboFromProvider(selectedProvider, preferredModelId, false);
            });
        }
    }

    /**
     * Repopulates {@link #modelComboBox} from the selected provider's eligible
     * models and restores or falls back to the first available model.
     *
     * @param selectedProvider The active AI provider, or {@code null}.
     * @param preferredModelId Optional model ID to pre-select if present.
     * @param notifyListener Whether to notify {@link #onModelSelected}.
     */
    private void refreshModelsComboFromProvider(AbstractAiProvider selectedProvider, String preferredModelId, boolean notifyListener) {
        if (selectedProvider == null) {
            currentProviderModels = new ArrayList<>();
            updatingUi = true;
            try {
                modelComboBox.setModel(new DefaultComboBoxModel<>());
                modelComboBox.setEnabled(false);
                if (modelComboBox.getEditor().getEditorComponent() instanceof JTextField tf) {
                    tf.setText("");
                }
            } finally {
                updatingUi = false;
            }
            updateSelectedRef(null, notifyListener);
            return;
        }

        List<AbstractModel> models = collectFilteredModels(selectedProvider);
        currentProviderModels = new ArrayList<>(models);

        AbstractModel matched = null;
        if (StringUtils.isNotBlank(preferredModelId)) {
            for (AbstractModel m : models) {
                if (preferredModelId.equals(m.getModelId())) {
                    matched = m;
                    break;
                }
            }
        }
        if (matched == null && !models.isEmpty()) {
            matched = models.get(0);
        }

        updatingUi = true;
        try {
            DefaultComboBoxModel<AbstractModel> comboModel = new DefaultComboBoxModel<>();
            for (AbstractModel m : models) {
                comboModel.addElement(m);
            }
            modelComboBox.setModel(comboModel);
            modelComboBox.setEnabled(!models.isEmpty());
            if (matched != null) {
                modelComboBox.setSelectedItem(matched);
                if (modelComboBox.getEditor().getEditorComponent() instanceof JTextField tf) {
                    tf.setText(matched.toString());
                }
            } else if (modelComboBox.getEditor().getEditorComponent() instanceof JTextField tf) {
                tf.setText("");
            }
        } finally {
            updatingUi = false;
        }

        commitModelSelection(matched, notifyListener);
    }

    /**
     * Collects enabled models from a provider (falling back to all models when
     * none are explicitly enabled) and applies {@link #modelFilter} if set.
     *
     * @param provider The provider to query.
     * @return Filtered list of selectable models.
     */
    private List<AbstractModel> collectFilteredModels(AbstractAiProvider provider) {
        List<AbstractModel> raw = provider.getEnabledModels();
        if (raw.isEmpty()) {
            raw = provider.getModels();
        }
        if (modelFilter == null) {
            return raw;
        }
        List<AbstractModel> filtered = new ArrayList<>();
        for (AbstractModel m : raw) {
            if (modelFilter.test(m)) {
                filtered.add(m);
            }
        }
        return filtered;
    }

    /**
     * Updates the selected model reference and synchronizes the editor text
     * cleanly.
     *
     * @param model The chosen model, or {@code null}.
     * @param notifyListener Whether to notify {@link #onModelSelected}.
     */
    private void commitModelSelection(AbstractModel model, boolean notifyListener) {
        ModelRef newRef = model != null ? new ModelRef(model) : null;
        if (model != null) {
            updatingUi = true;
            try {
                DefaultComboBoxModel<AbstractModel> comboModel = new DefaultComboBoxModel<>();
                for (AbstractModel m : currentProviderModels) {
                    comboModel.addElement(m);
                }
                modelComboBox.setModel(comboModel);
                modelComboBox.setSelectedItem(model);
                if (modelComboBox.getEditor().getEditorComponent() instanceof JTextField tf) {
                    tf.setText(model.toString());
                }
            } finally {
                updatingUi = false;
            }
        }
        updateSelectedRef(newRef, notifyListener);
    }

    /**
     * Stores the new {@link ModelRef} and notifies {@link #onModelSelected} if
     * changed.
     *
     * @param newRef The new reference, or {@code null}.
     * @param notifyListener Whether to fire the callback.
     */
    private void updateSelectedRef(ModelRef newRef, boolean notifyListener) {
        boolean changed = !Objects.equals(this.selectedModelRef, newRef);
        this.selectedModelRef = newRef;
        if (notifyListener && changed && onModelSelected != null) {
            onModelSelected.accept(newRef);
        }
    }

    /**
     * Opens the global {@link AiModelsPanel} registry frame, pre-filtered by
     * {@link #modelFilter} when present, allowing one-click model selection.
     */
    private void showProviderRegistry() {
        new SwingTask<List<AbstractModel>>(this, container, "Collecting Models from Providers", () -> {
            List<AbstractModel> all = container.getAllDisplayModels();
            if (modelFilter == null) {
                return all;
            }
            return all.stream().filter(modelFilter).toList();
        }, allModels -> {
            JFrame frame = new JFrame("AI Provider & Model Registry");
            frame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);

            AiModelsPanel viewer = new AiModelsPanel(allModels, container, chosen -> {
                frame.dispose();
                ModelRef ref = new ModelRef(chosen);
                applySelectionToUi(ref, true);
                if (onModelSelected != null) {
                    onModelSelected.accept(ref);
                }
            });

            frame.getContentPane().add(viewer);
            frame.setPreferredSize(new Dimension(1200, 800));
            frame.pack();
            frame.setLocationRelativeTo(this);
            frame.setVisible(true);
        }, ex -> log.error("Failed to open AI Provider & Model Registry", ex), false).start();
    }
}
