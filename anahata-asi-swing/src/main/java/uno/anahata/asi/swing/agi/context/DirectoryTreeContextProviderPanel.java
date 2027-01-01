/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.context;

import java.awt.BorderLayout;
import java.awt.FlowLayout;
import java.awt.event.FocusAdapter;
import java.awt.event.FocusEvent;
import java.beans.PropertyChangeEvent;
import javax.swing.BorderFactory;
import javax.swing.JCheckBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JSpinner;
import javax.swing.JTextField;
import javax.swing.SpinnerNumberModel;
import lombok.extern.slf4j.Slf4j;
import net.miginfocom.swing.MigLayout;
import uno.anahata.asi.agi.resource.DirectoryTreeContextProvider;

/**
 * Specialized context provider renderer for {@link DirectoryTreeContextProvider}.
 * <p>
 * Displays the canonical root directory path and provides interactive controls
 * to adjust the maximum traversal depth and file glob filter in-place.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class DirectoryTreeContextProviderPanel extends AbstractContextProviderPanel<DirectoryTreeContextProvider> {

    private final JTextField rootPathField = new JTextField();
    private final JSpinner maxDepthSpinner = new JSpinner(new SpinnerNumberModel(6, 1, 50, 1));
    private final JTextField globFilterField = new JTextField(15);

    /**
     * Checkbox toggling compact adaptive last-modified timestamps on directory
     * tree entries.
     */
    private final JCheckBox showLastModifiedBox = new JCheckBox("Last Modified");
    /**
     * Checkbox toggling compact adaptive creation timestamps on directory tree entries.
     */
    private final JCheckBox showCreatedDateBox = new JCheckBox("Created Dates");
    private boolean adjusting = false;

    /**
     * Constructs a new DirectoryTreeContextProviderPanel.
     */
    public DirectoryTreeContextProviderPanel() {
        super();
        setBorder(BorderFactory.createTitledBorder("Directory Tree Settings"));

        rootPathField.setEditable(false);
        rootPathField.setToolTipText("Canonical root path of the directory tree on disk");

        maxDepthSpinner.setToolTipText("Maximum directory recursion depth (1 to 50)");
        globFilterField.setToolTipText("Optional glob pattern filter for files (e.g. *.pdf or *.{java,xml})");
        showCreatedDateBox.setOpaque(false);
        showCreatedDateBox.setToolTipText("Include compact adaptive file creation timestamps (e.g. c:Dec 23)");
        showLastModifiedBox.setOpaque(false);
        showLastModifiedBox.setToolTipText("Include compact adaptive file last-modified timestamps (e.g. m:19:19, m:Dec 27)");

        JPanel form = new JPanel(new MigLayout("fillx, insets 4", "[right]8[grow,fill]", "[]4[]4[]4[]"));
        form.setOpaque(false);

        form.add(new JLabel("Root Path:"), "");
        form.add(rootPathField, "wrap");

        form.add(new JLabel("Max Depth:"), "");
        JPanel depthRow = new JPanel(new FlowLayout(FlowLayout.LEFT, 0, 0));
        depthRow.setOpaque(false);
        depthRow.add(maxDepthSpinner);
        form.add(depthRow, "wrap");

        form.add(new JLabel("Glob Filter:"), "");
        form.add(globFilterField, "wrap");

        form.add(new JLabel("Timestamps:"), "");
        JPanel tsRow = new JPanel(new FlowLayout(FlowLayout.LEFT, 8, 0));
        tsRow.setOpaque(false);
        tsRow.add(showCreatedDateBox);
        tsRow.add(showLastModifiedBox);
        form.add(tsRow, "wrap");

        maxDepthSpinner.addChangeListener(e -> {
            if (!adjusting && contextProvider != null) {
                int newDepth = ((Number) maxDepthSpinner.getValue()).intValue();
                contextProvider.setMaxDepth(newDepth);
            }
        });

        globFilterField.addActionListener(e -> applyGlobFilter());
        globFilterField.addFocusListener(new FocusAdapter() {
            @Override
            public void focusLost(FocusEvent e) {
                applyGlobFilter();
            }
        });

        showCreatedDateBox.addActionListener(e -> {
            if (!adjusting && contextProvider != null) {
                contextProvider.setShowCreatedDate(showCreatedDateBox.isSelected());
            }
        });

        showLastModifiedBox.addActionListener(e -> {
            if (!adjusting && contextProvider != null) {
                contextProvider.setShowLastModified(showLastModifiedBox.isSelected());
            }
        });

        add(form, BorderLayout.CENTER);
    }

    /**
     * Applies the text in the glob filter field to the underlying context provider.
     */
    private void applyGlobFilter() {
        if (!adjusting && contextProvider != null) {
            String text = globFilterField.getText();
            contextProvider.setGlobFilter(text);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Re-synchronizes fields when bound to a directory tree context provider.
     * </p>
     */
    @Override
    protected void onBind() {
        updateUiFromProvider();
    }

    /**
     * Synchronizes form controls with the active provider instance.
     */
    private void updateUiFromProvider() {
        if (contextProvider == null) {
            return;
        }
        adjusting = true;
        try {
            rootPathField.setText(contextProvider.getRootPath().toString());
            maxDepthSpinner.setValue(contextProvider.getMaxDepth());
            globFilterField.setText(contextProvider.getGlobFilter() != null ? contextProvider.getGlobFilter() : "");
            showCreatedDateBox.setSelected(contextProvider.isShowCreatedDate());
            showLastModifiedBox.setSelected(contextProvider.isShowLastModified());
        } finally {
            adjusting = false;
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Reacts to property changes fired on the underlying provider.
     * </p>
     */
    @Override
    public void propertyChange(PropertyChangeEvent evt) {
        String prop = evt.getPropertyName();
        if ("maxDepth".equals(prop) || "globFilter".equals(prop)
                || "showCreatedDate".equals(prop) || "showLastModified".equals(prop)) {
            updateUiFromProvider();
        }
    }
}
