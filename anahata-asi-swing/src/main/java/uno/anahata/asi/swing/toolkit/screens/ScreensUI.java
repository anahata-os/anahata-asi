/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.screens;

import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JFrame;
import javax.swing.JPanel;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.icons.IconUtils;
import uno.anahata.asi.swing.icons.ScreenShareIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.toolkit.Screens;
import uno.anahata.asi.swing.toolkit.render.ToolkitUI;

/**
 * UI strategy implementation for the {@link Screens} toolkit.
 * <p>
 * Provides both the reusable {@link ScreensPanel} control view and a reactive
 * toolbar button displaying the count of actively shared monitors and regions.
 * </p>
 *
 * @author anahata
 */
public class ScreensUI implements ToolkitUI<Screens> {

    /**
     * {@inheritDoc}
     * <p>
     * Creates a {@link ScreensPanel} bound to the supplied {@link Screens} toolkit.
     * </p>
     */
    @Override
    public JPanel createPanel(Screens toolkit, AgiPanel agiPanel) {
        return new ScreensPanel(toolkit, agiPanel);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns a {@link ScreenShareIcon} reflecting the count of actively shared monitors
     * and regions for both the toolbar button and the Context tree node.
     * </p>
     */
    @Override
    public Icon getIcon(Screens toolkit, int iconSize) {
        return new ScreenShareIcon(iconSize, toolkit.getSharedCount());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Contributes a toolbar button displaying a reactive {@link ScreenShareIcon} with the
     * active shared source count and opens a window hosting {@link ScreensPanel} on click.
     * </p>
     */
    @Override
    public JButton createToolbarButton(Screens toolkit, AgiPanel agiPanel, int iconSize) {
        JButton button = new JButton();
        agiPanel.getAgiConfig().forceSquare(button, iconSize);
        syncButton(button, toolkit, iconSize);

        new EdtPropertyChangeListener(button, toolkit, "sharingChanged", evt -> syncButton(button, toolkit, iconSize));

        button.addActionListener(e -> {
            Agi agi = agiPanel.getAgi();
            String label = agi.getNickname() != null ? agi.getNickname() : agi.getShortId();
            JFrame frame = new JFrame("Live Screen Sharing - " + label);
            frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size)));
            new EdtPropertyChangeListener(frame.getRootPane(), toolkit, "sharingChanged",
                    evt -> frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size))));
            frame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);
            frame.setContentPane(createPanel(toolkit, agiPanel));
            frame.setSize(1000, 750);
            frame.setLocationRelativeTo(agiPanel);
            frame.setVisible(true);
        });
        return button;
    }

    /**
     * Updates the screen share toolbar button icon and tooltip from toolkit state.
     *
     * @param button The button to synchronize.
     * @param toolkit The {@link Screens} toolkit instance.
     * @param iconSize The square icon dimension in pixels.
     */
    private void syncButton(JButton button, Screens toolkit, int iconSize) {
        int sharedCount = toolkit.getSharedCount();
        button.setIcon(getIcon(toolkit, iconSize));
        if (sharedCount > 0) {
            button.setToolTipText("Live screen sharing active (" + sharedCount + " " + (sharedCount == 1 ? "source" : "sources") + "). Click to configure.");
        } else {
            button.setToolTipText("Configure or toggle live screen sharing.");
        }
    }
}
