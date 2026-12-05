/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.ui.resources;

import java.awt.FlowLayout;
import java.awt.event.ActionListener;
import java.util.function.Consumer;
import javax.swing.BorderFactory;
import javax.swing.JCheckBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JSpinner;
import javax.swing.SpinnerNumberModel;
import lombok.Getter;
import lombok.Setter;
import net.miginfocom.swing.MigLayout;
import uno.anahata.asi.ide.resources.handle.IdeHandleAnnexScope;

/**
 * A dedicated Swing panel for configuring an {@link IdeHandleAnnexScope}.
 * <p>
 * Displays controls for live Git diff against repository base, recent VCS and
 * Local History entry count, and static code inspection hints. Supports programmatic
 * binding, change notifications, and editable state toggling.
 * </p>
 *
 * @author anahata
 */
public class IdeHandleAnnexScopePanel extends JPanel {

    private final JCheckBox diffToHeadBox;
    private final JSpinner historyItemsSpinner;
    private final JCheckBox includeHintsBox;

    @Getter
    private IdeHandleAnnexScope scope;

    @Getter
    @Setter
    private Consumer<IdeHandleAnnexScope> onScopeChanged;

    private boolean adjusting = false;

    /**
     * Constructs a new IdeHandleAnnexScopePanel with default scope settings.
     */
    public IdeHandleAnnexScopePanel() {
        this(new IdeHandleAnnexScope());
    }

    /**
     * Constructs a new IdeHandleAnnexScopePanel bound to a specific scope.
     *
     * @param initialScope The initial annex scope settings.
     */
    public IdeHandleAnnexScopePanel(IdeHandleAnnexScope initialScope) {
        setLayout(new MigLayout("fillx, insets 4", "[grow,fill]", "[]4[]4[]"));
        setBorder(BorderFactory.createEmptyBorder(2, 2, 2, 2));
        setOpaque(false);

        diffToHeadBox = new JCheckBox("Live Git Diff to HEAD / Base");
        diffToHeadBox.setToolTipText("Include unified diff of uncommitted working tree modifications in resource footer");
        diffToHeadBox.setOpaque(false);

        JPanel historyRow = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 0));
        historyRow.setOpaque(false);
        historyRow.add(new JLabel("Recent History Entries:"));
        historyItemsSpinner = new JSpinner(new SpinnerNumberModel(10, 0, 100, 1));
        historyItemsSpinner.setToolTipText("Number of chronological VCS commits and Local History entries to include (0 to disable)");
        historyRow.add(historyItemsSpinner);

        includeHintsBox = new JCheckBox("Include Inspection Hints (Slower Turn Evaluation)");
        includeHintsBox.setToolTipText("Run live IDE static analysis rules and compiler diagnostics (disabling eliminates Javac lock contention)");
        includeHintsBox.setOpaque(false);

        add(diffToHeadBox, "wrap");
        add(historyRow, "wrap");
        add(includeHintsBox, "wrap");

        ActionListener actionListener = e -> notifyChanged();
        diffToHeadBox.addActionListener(actionListener);
        historyItemsSpinner.addChangeListener(e -> notifyChanged());
        includeHintsBox.addActionListener(actionListener);

        setScope(initialScope);
    }

    /**
     * Broadcasts a scope change event to the registered consumer if not currently performing programmatic adjustments.
     */
    private void notifyChanged() {
        if (!adjusting) {
            IdeHandleAnnexScope newScope = buildScopeFromUi();
            this.scope = newScope;
            if (onScopeChanged != null) {
                onScopeChanged.accept(newScope);
            }
        }
    }

    /**
     * Updates UI components to match the specified scope settings without firing change events.
     *
     * @param scope The scope to apply, or null for default settings.
     */
    public final void setScope(IdeHandleAnnexScope scope) {
        this.scope = scope != null ? scope : new IdeHandleAnnexScope();
        adjusting = true;
        try {
            diffToHeadBox.setSelected(this.scope.isDiffToHead());
            historyItemsSpinner.setValue(Math.max(0, this.scope.getHistoryItems()));
            includeHintsBox.setSelected(this.scope.isIncludeHints());
        } finally {
            adjusting = false;
        }
    }

    /**
     * Enables or disables all granularity controls.
     * <p>
     * Used when toggling between custom local overrides and inherited default scopes.
     * </p>
     *
     * @param editable true to allow user editing; false to gray out controls.
     */
    public void setEditable(boolean editable) {
        diffToHeadBox.setEnabled(editable);
        historyItemsSpinner.setEnabled(editable);
        includeHintsBox.setEnabled(editable);
    }

    /**
     * Constructs a new {@link IdeHandleAnnexScope} from the current control states.
     *
     * @return A newly constructed IdeHandleAnnexScope instance.
     */
    private IdeHandleAnnexScope buildScopeFromUi() {
        return new IdeHandleAnnexScope(
                diffToHeadBox.isSelected(),
                ((Number) historyItemsSpinner.getValue()).intValue(),
                includeHintsBox.isSelected()
        );
    }
}
