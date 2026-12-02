/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.context;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.GridBagConstraints;
import java.awt.GridBagLayout;
import java.awt.Insets;
import java.util.Locale;
import javax.swing.BorderFactory;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import lombok.Getter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.context.PromptZonePreference;
import uno.anahata.asi.agi.context.ProviderVolatilityRecord;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.swing.agi.AgiPanel;

/**
 * A reusable, high-fidelity Swing panel that displays the identity, governance,
 * and live prompt caching volatility telemetry for any {@link ContextProvider}.
 * <p>
 * Can be embedded as the header card across both {@link ContextProviderPanel} and {@link uno.anahata.asi.swing.agi.resources.ResourcePanel}.
 * </p>
 *
 * @author anahata
 */
public class ContextProviderDetailsPanel extends JPanel {

    @Getter
    private final AgiPanel agiPanel;

    private ContextProvider currentProvider;

    private final JLabel nameLabel;
    private final JLabel fqnLabel;
    private final JLabel idLabel;
    private final JLabel descLabel;
    private final JCheckBox providingCheckbox;
    private final JLabel effectivelyProvidingLabel;
    private final JComboBox<PromptZonePreference> zoneCombo;
    private final JLabel telemetryLabel;

    private boolean syncing = false;

    /**
     * Constructs a new ContextProviderDetailsPanel.
     *
     * @param agiPanel The active AgiPanel.
     */
    public ContextProviderDetailsPanel(AgiPanel agiPanel) {
        this.agiPanel = agiPanel;

        setLayout(new BorderLayout());
        setOpaque(false);

        JPanel cardPanel = new JPanel(new GridBagLayout());
        cardPanel.setBorder(BorderFactory.createTitledBorder("Context Provider Details"));
        cardPanel.setOpaque(false);

        GridBagConstraints gbc = new GridBagConstraints();
        gbc.gridx = 0;
        gbc.gridy = 0;
        gbc.weightx = 1.0;
        gbc.fill = GridBagConstraints.HORIZONTAL;
        gbc.insets = new Insets(2, 8, 2, 8);

        // Row 0: Provider Name
        nameLabel = new JLabel("Provider: ");
        nameLabel.setFont(nameLabel.getFont().deriveFont(Font.BOLD, 14f));
        cardPanel.add(nameLabel, gbc);
        gbc.gridy++;

        // Row 1: Class FQN
        fqnLabel = new JLabel("FQN: ");
        fqnLabel.setFont(fqnLabel.getFont().deriveFont(Font.PLAIN, 11f));
        cardPanel.add(fqnLabel, gbc);
        gbc.gridy++;

        // Row 2: Fully Qualified Canonical ID
        idLabel = new JLabel("ID: ");
        idLabel.setFont(idLabel.getFont().deriveFont(Font.PLAIN, 11f));
        idLabel.setForeground(Color.GRAY);
        cardPanel.add(idLabel, gbc);
        gbc.gridy++;

        // Row 3: Description
        descLabel = new JLabel();
        cardPanel.add(descLabel, gbc);
        gbc.gridy++;

        // Row 4: Governance Controls (Providing checkbox, Effectively Providing, Prompt Zone)
        JPanel controlsRow = new JPanel(new FlowLayout(FlowLayout.LEFT, 10, 0));
        controlsRow.setOpaque(false);

        providingCheckbox = new JCheckBox("Providing Context");
        providingCheckbox.setOpaque(false);
        providingCheckbox.addActionListener(e -> {
            if (!syncing && currentProvider != null) {
                currentProvider.setProviding(providingCheckbox.isSelected());
                updateEffectivelyProviding();
                if (currentProvider instanceof Resource res) {
                    res.setProviding(providingCheckbox.isSelected());
                }
                agiPanel.getContextPanel().refresh(false);
            }
        });
        controlsRow.add(providingCheckbox);

        effectivelyProvidingLabel = new JLabel();
        effectivelyProvidingLabel.setFont(effectivelyProvidingLabel.getFont().deriveFont(Font.ITALIC));
        controlsRow.add(effectivelyProvidingLabel);

        controlsRow.add(new JLabel("Prompt Zone:"));
        zoneCombo = new JComboBox<>(PromptZonePreference.values());
        zoneCombo.addActionListener(e -> {
            if (!syncing && currentProvider != null) {
                PromptZonePreference selected = (PromptZonePreference) zoneCombo.getSelectedItem();
                if (currentProvider instanceof Resource res) {
                    res.setPromptZonePreference(selected);
                }
                updateTelemetry();
                agiPanel.getContextPanel().refresh(false);
            }
        });
        controlsRow.add(zoneCombo);

        cardPanel.add(controlsRow, gbc);
        gbc.gridy++;

        // Row 5: Volatility & Caching Telemetry
        telemetryLabel = new JLabel("Telemetry: ⏳ 0 turns unchanged | 0ms | 0 tokens");
        telemetryLabel.setFont(telemetryLabel.getFont().deriveFont(Font.PLAIN, 12f));
        cardPanel.add(telemetryLabel, gbc);

        add(cardPanel, BorderLayout.CENTER);
    }

    /**
     * Binds a ContextProvider to this details panel and refreshes all UI elements.
     *
     * @param cp The context provider to bind.
     */
    public void setContextProvider(ContextProvider cp) {
        this.currentProvider = cp;
        if (cp == null) {
            nameLabel.setText("Provider: None");
            fqnLabel.setText("FQN: -");
            idLabel.setText("ID: -");
            descLabel.setText("");
            telemetryLabel.setText("");
            return;
        }

        this.syncing = true;
        try {
            String fqn = cp.getClass().getName();
            nameLabel.setText("Provider: " + cp.getName());
            fqnLabel.setText("FQN: " + fqn);
            idLabel.setText("Canonical ID: " + cp.getFullyQualifiedId());

            String desc = cp.getDescription() != null ? cp.getDescription() : "";
            descLabel.setText("<html>" + desc.replace("\n", "<br>") + "</html>");

            providingCheckbox.setSelected(cp.isProviding());
            zoneCombo.setSelectedItem(cp.getPromptZonePreference());

            updateEffectivelyProviding();
            updateTelemetry();
        } finally {
            this.syncing = false;
        }

        revalidate();
        repaint();
    }

    /**
     * Updates the effectively providing label and status indicator.
     */
    public void updateEffectivelyProviding() {
        if (currentProvider == null) {
            effectivelyProvidingLabel.setText("");
            return;
        }
        boolean effective = currentProvider.isEffectivelyProviding();
        effectivelyProvidingLabel.setText("● Effectively Providing: " + (effective ? "Yes" : "No"));
        effectivelyProvidingLabel.setForeground(effective ? new Color(0, 128, 0) : Color.RED);
    }

    /**
     * Updates the prompt zone combobox and volatility telemetry metrics.
     */
    public void updateTelemetry() {
        if (currentProvider == null) {
            telemetryLabel.setText("");
            return;
        }

        Agi agi = agiPanel.getAgi();

        String key = (currentProvider instanceof Resource res ? res.getId() : currentProvider.getFullyQualifiedId()) + ":rag";
        ProviderVolatilityRecord record = agi.getContextManager().getVolatilityStats().get(key);

        int turns = record != null ? record.getTurnsUnchanged() : 0;
        long duration = record != null ? record.getLastDurationMillis() : 0L;
        int tokens = record != null ? record.getLastTokenCount() : 0;
        long hash = record != null ? record.getLastContentHash() : 0L;

        PromptZonePreference pref = currentProvider.getPromptZonePreference();
        int promo = agi.getConfig().getStabilityPromotionTurns();
        boolean isPrefix = pref == PromptZonePreference.BEFORE_HISTORY
                || (pref == PromptZonePreference.AUTO && turns >= promo);

        String zoneTag = isPrefix ? "ZONE 1 (PREFIX)" : "ZONE 3 (SUFFIX)";
        String hashHex = hash != 0L ? String.format("#%08x", (int) (hash & 0xFFFFFFFFL)) : "#none";

        telemetryLabel.setText(String.format(Locale.US,
                "<html><b>Active Zone:</b> <font color='%s'>%s</font> | <b>Stability:</b> ⏳ %d turns unchanged | <b>Hash:</b> <code>%s</code> | <b>Duration:</b> %dms | <b>Tokens:</b> %,d</html>",
                isPrefix ? "#008000" : "#d9534f",
                zoneTag,
                turns,
                hashHex,
                duration,
                tokens
        ));
    }
}
