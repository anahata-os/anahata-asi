/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.context;

import java.awt.BorderLayout;
import java.awt.FlowLayout;
import java.beans.PropertyChangeEvent;
import javax.swing.BorderFactory;
import javax.swing.JCheckBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JSpinner;
import javax.swing.SpinnerNumberModel;
import lombok.extern.slf4j.Slf4j;
import net.miginfocom.swing.MigLayout;
import uno.anahata.asi.toolkit.ChildAgiContextProvider;

/**
 * Specialized context provider panel for configuring a
 * {@link ChildAgiContextProvider}.
 * <p>
 * Allows the user to control live metadata, task summary, managed resources
 * table, and token-budgeted trailing history slicing (with optional tool calls
 * and thoughts) injected from a spawned child AGI into its parent session.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ChildAgiContextProviderPanel extends AbstractContextProviderPanel<ChildAgiContextProvider> {

    /**
     * Spinner controlling the trailing conversation history token budget (0 =
     * disabled).
     */
    private final JSpinner historyTokensSpinner = new JSpinner(new SpinnerNumberModel(2000, 0, 128000, 500));

    /**
     * Checkbox toggling child session metadata inclusion.
     */
    private final JCheckBox metadataBox = new JCheckBox("Session Metadata");

    /**
     * Checkbox toggling child session task summary inclusion.
     */
    private final JCheckBox summaryBox = new JCheckBox("Task Summary");

    /**
     * Checkbox toggling child managed resources table inclusion.
     */
    private final JCheckBox resourcesBox = new JCheckBox("Managed Resources Table");

    /**
     * Checkbox toggling completed tool call/response pairs inside the trailing
     * history tail.
     */
    private final JCheckBox toolCallsBox = new JCheckBox("History Tool Calls");

    /**
     * Checkbox toggling model reasoning thoughts inside the trailing history
     * tail.
     */
    private final JCheckBox thoughtsBox = new JCheckBox("History Thoughts");

    /**
     * Reentrancy guard preventing feedback loops during programmatic UI
     * synchronization.
     */
    private boolean adjusting = false;

    /**
     * Constructs a new ChildAgiContextProviderPanel.
     */
    public ChildAgiContextProviderPanel() {
        super();
        setBorder(BorderFactory.createTitledBorder("Child AGI Context Scope"));

        historyTokensSpinner.setToolTipText("Maximum trailing conversation tokens from the child AGI (0 = disable history tail)");
        metadataBox.setToolTipText("Include status, active model, context usage %, history count, and pending/executing tools");
        summaryBox.setToolTipText("Include the child AGI's task summary dashboard");
        resourcesBox.setToolTipText("Include the full managed resources table of the child AGI");
        toolCallsBox.setToolTipText("Include completed tool call/response pairs inside the trailing history tail");
        thoughtsBox.setToolTipText("Include model reasoning thoughts inside the trailing history tail");

        JPanel form = new JPanel(new MigLayout("fillx, insets 4", "[grow,fill]", "[]6[]"));
        form.setOpaque(false);

        JPanel tokensRow = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 0));
        tokensRow.setOpaque(false);
        tokensRow.add(new JLabel("History Tail Max Tokens (0 = Off):"));
        tokensRow.add(historyTokensSpinner);
        form.add(tokensRow, "wrap");

        JPanel checksGrid = new JPanel(new MigLayout("fillx, insets 0", "[grow][grow][grow]", "[]4[]"));
        checksGrid.setOpaque(false);
        checksGrid.add(metadataBox);
        checksGrid.add(summaryBox);
        checksGrid.add(resourcesBox, "wrap");
        checksGrid.add(toolCallsBox);
        checksGrid.add(thoughtsBox);
        form.add(checksGrid, "growx");

        historyTokensSpinner.addChangeListener(e -> {
            if (!adjusting && contextProvider != null) {
                int tokens = ((Number) historyTokensSpinner.getValue()).intValue();
                contextProvider.setHistoryMaxTokens(tokens);
                updateHistoryFilterEnablement(tokens);
            }
        });
        metadataBox.addActionListener(e -> {
            if (!adjusting && contextProvider != null) {
                contextProvider.setIncludeMetadata(metadataBox.isSelected());
            }
        });
        summaryBox.addActionListener(e -> {
            if (!adjusting && contextProvider != null) {
                contextProvider.setIncludeSummary(summaryBox.isSelected());
            }
        });
        resourcesBox.addActionListener(e -> {
            if (!adjusting && contextProvider != null) {
                contextProvider.setIncludeResources(resourcesBox.isSelected());
            }
        });
        toolCallsBox.addActionListener(e -> {
            if (!adjusting && contextProvider != null) {
                contextProvider.setIncludeToolCalls(toolCallsBox.isSelected());
            }
        });
        thoughtsBox.addActionListener(e -> {
            if (!adjusting && contextProvider != null) {
                contextProvider.setIncludeThoughts(thoughtsBox.isSelected());
            }
        });

        add(form, BorderLayout.CENTER);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Synchronizes controls with the newly bound
     * {@link ChildAgiContextProvider}.
     * </p>
     */
    @Override
    protected void onBind() {
        updateUiFromProvider();
    }

    /**
     * Synchronizes all checkboxes and spinners with the bound provider's
     * current scope configuration.
     */
    private void updateUiFromProvider() {
        if (contextProvider == null) {
            return;
        }
        adjusting = true;
        try {
            int maxTokens = contextProvider.getHistoryMaxTokens();
            historyTokensSpinner.setValue(Math.max(0, Math.min(128000, maxTokens)));
            metadataBox.setSelected(contextProvider.isIncludeMetadata());
            summaryBox.setSelected(contextProvider.isIncludeSummary());
            resourcesBox.setSelected(contextProvider.isIncludeResources());
            toolCallsBox.setSelected(contextProvider.isIncludeToolCalls());
            thoughtsBox.setSelected(contextProvider.isIncludeThoughts());
            updateHistoryFilterEnablement(maxTokens);
        } finally {
            adjusting = false;
        }
    }

    /**
     * Enables or disables history-specific filter checkboxes depending on
     * whether trailing history injection is active.
     *
     * @param maxTokens Current history token budget.
     */
    private void updateHistoryFilterEnablement(int maxTokens) {
        boolean historyActive = maxTokens > 0;
        toolCallsBox.setEnabled(historyActive);
        thoughtsBox.setEnabled(historyActive);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Refreshes form state whenever any scope property changes on the bound
     * provider.
     * </p>
     */
    @Override
    public void propertyChange(PropertyChangeEvent evt) {
        updateUiFromProvider();
    }
}
