/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi;

import java.awt.event.FocusAdapter;
import java.awt.event.FocusEvent;
import java.util.Objects;
import uno.anahata.asi.AbstractAsiContainer;
import javax.swing.*;
import lombok.extern.slf4j.Slf4j;
import net.miginfocom.swing.MigLayout;
import org.jdesktop.swingx.JXTextField;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.ModelRef;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.icons.ActionIconKey;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;
import uno.anahata.asi.swing.provider.ModelRefSelectorPanel;

/**
 * The header panel for the agi UI, containing the agi nickname, session
 * controls, and provider/model selection components.
 *
 * @author anahata
 */
@Slf4j
public class HeaderPanel extends JPanel {

    /**
     * Standard pixel size for header actions buttons.
     */
    private static final int ICON_SIZE = 24;

    /**
     * The parent aggregator panel providing access to session and config.
     */
    private final AgiPanel agiPanel;
    /**
     * The active agi session orchestrator.
     */
    private Agi agi;

    /**
     * The text field for the session's nickname, synchronized with the domain
     * on focus loss.
     */
    private JXTextField nicknameField;
    /**
     * The button to trigger a manual session save and export to a file.
     * The button to trigger a manual session save and export to a file.
     */
    private JButton saveSessionButton;
    /**
     * The button to clone the current session.
     */
    private JButton cloneSessionButton;
    /**
     * The button to permanently dispose of the current session.
     */
    private JButton disposeSessionButton;
    /**
     * Reusable container-scoped provider/model selector with fuzzy substring autocomplete and global model registry search.
     */
    private ModelRefSelectorPanel modelSelectorPanel;


    /**
     * Constructs the header panel and initializes references.
     *
     * @param agiPanel The parent aggregator panel.
     */
    public HeaderPanel(AgiPanel agiPanel) {
        this.agiPanel = agiPanel;
        this.agi = agiPanel.getAgi();
        log.info("Header Panel constructor, selected agi model: " + agi.getSelectedModel());
    }

    /**
     * Initializes the UI components using MigLayout and populates the model
     * selectors.
     */
    public void initComponents() {
        setLayout(new MigLayout("insets 5, fillx, gap 10",
                "[][][][]push[]", // Nickname, Save, (Template), Clone, Dispose, PUSH, ModelRefSelectorPanel
                "[]"));

        // Nickname Field
        nicknameField = new JXTextField("Nickname");
        nicknameField.setText(agi.getNickname());
        nicknameField.addFocusListener(new FocusAdapter() {
            @Override
            public void focusLost(FocusEvent e) {
                agi.setNickname(nicknameField.getText());
            }
        });
        add(nicknameField, "w 150!");

        // Session Buttons
        SwingAgiConfig config = agiPanel.getAgiConfig();

        saveSessionButton = config.createSquareButton(ActionIconKey.SAVE, ICON_SIZE, agi.isTemplate() ? "Save Template" : "Save Session");
        saveSessionButton.addActionListener(e -> saveSession());
        add(saveSessionButton);

        if (!agi.isTemplate()) {
            JButton saveAsTemplateBtn = config.createSquareButton(ActionIconKey.TEMPLATES, ICON_SIZE, "Save as Template...");
            saveAsTemplateBtn.addActionListener(e -> saveAsTemplate());
            add(saveAsTemplateBtn);
        }

        cloneSessionButton = config.createSquareButton(ActionIconKey.CLONE, ICON_SIZE, agi.isTemplate() ? "Duplicate Template" : "Clone Session");
        cloneSessionButton.addActionListener(e -> cloneSession());
        add(cloneSessionButton);

        disposeSessionButton = config.createSquareButton(ActionIconKey.DELETE, ICON_SIZE, agi.isTemplate() ? "Delete Template" : "Dispose Session");
        disposeSessionButton.addActionListener(e -> disposeSession());
        add(disposeSessionButton);

        // Provider & Fuzzy-Autocomplete Model Selector (Right-aligned)
        modelSelectorPanel = new ModelRefSelectorPanel(
                agi.getConfig().getAsiContainer(),
                agi::getProviders,
                null,
                null,
                config,
                "w 150!",
                "w 210!",
                ICON_SIZE
        );
        AbstractModel selectedAgiModel = agi.getSelectedModel();
        ModelRef initialRef = selectedAgiModel != null
                ? new ModelRef(selectedAgiModel)
                : agi.getConfig().getSelectedModelRef();
        modelSelectorPanel.setSelectedModelRef(initialRef);
        // Sync initial fallback model back to domain if session had none resolved yet
        AbstractModel resolvedInitial = modelSelectorPanel.getSelectedModel();
        if (selectedAgiModel == null && resolvedInitial != null) {
            agi.setSelectedModel(resolvedInitial);
        }
        add(modelSelectorPanel, "skip 1");

        addListeners();
    }

    /**
     * Reloads the panel with the new agi state.
     */
    public void reload() {
        this.agi = agiPanel.getAgi();
        removeAll();
        initComponents();
        revalidate();
        repaint();
    }


    /**
     * Installs action listeners for provider and model selection.
     */
    private void addListeners() {
        new EdtPropertyChangeListener(this, agi, "nickname", evt -> {
            if (!Objects.equals(nicknameField.getText(), evt.getNewValue())) {
                nicknameField.setText((String) evt.getNewValue());
            }
        });

        new EdtPropertyChangeListener(this, agi, "selectedModel", evt -> {
            AbstractModel newModel = (AbstractModel) evt.getNewValue();
            ModelRef targetRef = newModel != null ? new ModelRef(newModel) : null;
            if (!Objects.equals(modelSelectorPanel.getSelectedModelRef(), targetRef)) {
                modelSelectorPanel.setSelectedModelRef(targetRef);
            }
        });

        modelSelectorPanel.setOnModelSelected(ref -> {
            if (ref != null) {
                ref.resolve().ifPresent(agi::setSelectedModel);
            }
        });
    }

    /**
     * Saves the current AGI session or template.
     */
    private void saveSession() {
        String title = agi.isTemplate() ? "Save Template" : "Save Session";
        new SwingTask<>(agiPanel, title, () -> {
            agi.save();
            return null;
        }, done -> {
            String name = agi.getDisplayName();
            String msg = (agi.isTemplate() ? "Template '" : "Session '") + name + "' saved successfully.";
            JOptionPane.showMessageDialog(this, msg, title, JOptionPane.INFORMATION_MESSAGE);
        }, error -> {
            ExceptionDialog.show(this, title, "Failed to save " + (agi.isTemplate() ? "template" : "session"), error);
        }).start();
    }

    /**
     * Creates and saves a new template based on the current active session.
     */
    private void saveAsTemplate() {
        String defaultId = agi.getNickname() != null && !agi.getNickname().isBlank()
                ? agi.getNickname().toLowerCase().replaceAll("[^a-z0-9_-]", "-")
                : "template-" + agi.getShortId();

        String templateId = JOptionPane.showInputDialog(this,
                "Enter unique ID for the new template based on this session:",
                defaultId);

        if (templateId != null && !templateId.trim().isEmpty()) {
            templateId = templateId.trim();
            final String finalId = templateId;
            AbstractAsiContainer container = agi.getConfig().getAsiContainer();
            boolean exists = container.getTemplates().stream()
                    .anyMatch(t -> t.getConfig().getSessionId().equalsIgnoreCase(finalId));
            if (exists) {
                JOptionPane.showMessageDialog(this,
                        "A template with ID '" + templateId + "' already exists.",
                        "Template Exists", JOptionPane.WARNING_MESSAGE);
                return;
            }

            try {
                container.createTemplateFromSession(agi, templateId);
                JOptionPane.showMessageDialog(this,
                        "Template '" + templateId + "' created successfully!",
                        "Template Saved", JOptionPane.INFORMATION_MESSAGE);
            } catch (Exception ex) {
                log.error("Failed to create template from session", ex);
                ExceptionDialog.show(this, "Save as Template", "Failed to create template from session", ex);
            }
        }
    }

    /**
     * Clones the current session or template.
     */
    private void cloneSession() {
        if (agi.isTemplate()) {
            String defaultId = agi.getConfig().getSessionId() + "-copy";
            String newId = JOptionPane.showInputDialog(this,
                    "Enter unique ID for the duplicated template:",
                    defaultId);
            if (newId != null && !newId.trim().isEmpty()) {
                newId = newId.trim();
                final String finalId = newId;
                AbstractAsiContainer container = agi.getConfig().getAsiContainer();
                boolean exists = container.getTemplates().stream()
                        .anyMatch(t -> t.getConfig().getSessionId().equalsIgnoreCase(finalId));
                if (exists) {
                    JOptionPane.showMessageDialog(this,
                            "A template with ID '" + newId + "' already exists.",
                            "Template Exists", JOptionPane.WARNING_MESSAGE);
                    return;
                }
                try {
                    container.cloneAgi(agi, newId);
                    JOptionPane.showMessageDialog(this,
                            "Template '" + newId + "' duplicated successfully!",
                            "Template Duplicated", JOptionPane.INFORMATION_MESSAGE);
                } catch (Exception ex) {
                    log.error("Failed to duplicate template", ex);
                    ExceptionDialog.show(this, "Duplicate Template", "Failed to duplicate template", ex);
                }
            }
        } else {
            new SwingTask<>(agiPanel, "Clone Session", () -> {
                agi.getConfig().getAsiContainer().cloneAgi(agi);
                return null;
            }).start();
        }
    }

    /**
     * Disposes the current session or template.
     */
    private void disposeSession() {
        boolean isTemplate = agi.isTemplate();
        String title = isTemplate ? "Delete Template" : "Dispose Session";
        String msg = isTemplate
                ? "Are you sure you want to delete this template?\n\nIt will be moved to the 'templates/disposed' directory."
                : "Are you sure you want to dispose this session?\n\nIf you ever need it back, you can import it from the 'disposed' sessions folder.";

        int result = JOptionPane.showConfirmDialog(this, msg, title, JOptionPane.YES_NO_OPTION);

        if (result == JOptionPane.YES_OPTION) {
            try {
                agi.getConfig().getAsiContainer().dispose(agi);
            } catch (Exception e) {
                log.error("Exception disposing {}", isTemplate ? "template" : "session", e);
                ExceptionDialog.show(agiPanel, title, "Could not dispose " + (isTemplate ? "template" : "session") + "!", e);
            }
        }
    }

}
