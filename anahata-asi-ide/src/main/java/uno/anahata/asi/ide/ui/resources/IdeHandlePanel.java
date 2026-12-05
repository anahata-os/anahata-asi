/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.ui.resources;

import java.awt.Color;
import java.awt.FlowLayout;
import java.awt.Font;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JTextField;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.ide.resources.handle.IdeHandle;
import uno.anahata.asi.ide.resources.handle.IdeHandleAnnexScope;
import uno.anahata.asi.swing.agi.resources.handle.AbstractHandlePanel;

/**
 * Universal metadata panel for {@link IdeHandle} instances.
 * <p>
 * Displays foundational IDE handle connectivity, filesystem path,
 * and validity status for all host IDE environments.
 * </p>
 *
 * @param <H> The specialized IDE handle type.
 * @author anahata
 */
@Slf4j
public class IdeHandlePanel<H extends IdeHandle> extends AbstractHandlePanel<H> {

    /**
     * Label indicating whether the IDE considers the underlying handle valid.
     */
    protected final JLabel validityLabel = new JLabel();

    /**
     * Read-only field displaying the absolute filesystem path, if applicable.
     */
    protected final JTextField pathField = createReadOnlyField();

    /**
     * Combo box for switching between inherited and custom annex scope modes.
     */
    protected final JComboBox<String> modeCombo = new JComboBox<>(new String[]{"Inherit", "Custom"});

    /**
     * Label displaying the inheritance source when in inherited mode.
     */
    protected final JLabel inheritanceSourceLabel = new JLabel();

    /**
     * Embedded panel rendering the controls for configuring annex switches.
     */
    protected final IdeHandleAnnexScopePanel scopePanel = new IdeHandleAnnexScopePanel();

    /**
     * Reentrancy guard preventing circular event loops during programmatic UI updates.
     */
    private boolean adjusting = false;

    /**
     * Constructs a new IdeHandlePanel and initializes default property fields.
     */
    public IdeHandlePanel() {
        addProperty("Path:", pathField);
        addProperty("IDE Validity:", validityLabel);

        JPanel modeRow = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 0));
        modeRow.setOpaque(false);
        modeRow.add(modeCombo);

        inheritanceSourceLabel.setFont(inheritanceSourceLabel.getFont().deriveFont(Font.ITALIC));
        inheritanceSourceLabel.setForeground(new Color(0, 128, 0));
        modeRow.add(inheritanceSourceLabel);

        addProperty("Annex Scope:", modeRow);
        addProperty("", scopePanel);

        modeCombo.addActionListener(e -> {
            if (adjusting || handle == null) {
                return;
            }
            String selected = (String) modeCombo.getSelectedItem();
            if ("Inherit".equals(selected)) {
                handle.setAnnexScope(null);
                refresh();
            } else if ("Custom".equals(selected)) {
                handle.setAnnexScope(new IdeHandleAnnexScope(handle.getEffectiveAnnexScope()));
                refresh();
            }
        });

        scopePanel.setOnScopeChanged(newScope -> {
            if (!adjusting && handle != null && handle.getAnnexScope() != null) {
                handle.setAnnexScope(newScope);
            }
        });
    }

    /**
     * {@inheritDoc}
     * <p>
     * Populates the standard path, validity attributes, and annex scope settings from the {@link IdeHandle}.
     * </p>
     */
    @Override
    public void refresh() {
        super.refresh();
        if (handle == null) {
            return;
        }

        pathField.setText(handle.getPath() != null ? handle.getPath() : "N/A");
        if (handle.exists()) {
            validityLabel.setText("VALID");
            validityLabel.setForeground(new Color(0, 150, 0));
        } else {
            validityLabel.setText("OFFLINE (Unresolved)");
            validityLabel.setForeground(Color.RED);
        }

        adjusting = true;
        try {
            boolean isCustom = (handle.getAnnexScope() != null);
            modeCombo.setSelectedItem(isCustom ? "Custom" : "Inherit");
            scopePanel.setScope(handle.getEffectiveAnnexScope());
            scopePanel.setEditable(isCustom);
            inheritanceSourceLabel.setVisible(!isCustom);
            if (!isCustom) {
                inheritanceSourceLabel.setText("Inheriting from: Session IdeAgiConfig");
            }
        } finally {
            adjusting = false;
        }
    }
}
