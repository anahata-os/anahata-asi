/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.webcam;

import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JFrame;
import javax.swing.JPanel;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.icons.IconUtils;
import uno.anahata.asi.swing.icons.WebcamIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.toolkit.Webcam;
import uno.anahata.asi.swing.toolkit.render.ToolkitUI;

/**
 * UI strategy implementation for the {@link Webcam} toolkit.
 * <p>
 * Provides both the reusable {@link WebcamPanel} control view and a reactive
 * toolbar button displaying the count of actively shared webcam devices.
 * </p>
 *
 * @author anahata
 */
public class WebcamUI implements ToolkitUI<Webcam> {

    /**
     * {@inheritDoc}
     * <p>
     * Creates a {@link WebcamPanel} bound to the supplied {@link Webcam} toolkit.
     * </p>
     */
    @Override
    public JPanel createPanel(Webcam toolkit, AgiPanel agiPanel) {
        return new WebcamPanel(toolkit, agiPanel);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns a {@link WebcamIcon} reflecting the count of actively shared cameras
     * for both the toolbar button and the Context tree node.
     * </p>
     */
    @Override
    public Icon getIcon(Webcam toolkit, int iconSize) {
        return new WebcamIcon(iconSize, toolkit.getSharedCount());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Contributes a toolbar button displaying a reactive {@link WebcamIcon} with
     * the active shared camera count and opens a window hosting {@link WebcamPanel}
     * on click.
     * </p>
     */
    @Override
    public JButton createToolbarButton(Webcam toolkit, AgiPanel agiPanel, int iconSize) {
        JButton button = new JButton();
        agiPanel.getAgiConfig().forceSquare(button, iconSize);
        syncButton(button, toolkit, iconSize);

        new EdtPropertyChangeListener(button, toolkit, "sharingChanged", evt -> syncButton(button, toolkit, iconSize));

        button.addActionListener(e -> {
            Agi agi = agiPanel.getAgi();
            String label = agi.getNickname() != null ? agi.getNickname() : agi.getShortId();
            JFrame frame = new JFrame("Live Webcam Sharing - " + label);
            frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size)));
            new EdtPropertyChangeListener(frame.getRootPane(), toolkit, "sharingChanged",
                    evt -> frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size))));
            frame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);
            frame.setContentPane(createPanel(toolkit, agiPanel));
            frame.setSize(660, 400);
            frame.setLocationRelativeTo(agiPanel);
            frame.setVisible(true);
        });
        return button;
    }

    /**
     * Updates the webcam toolbar button icon and tooltip from toolkit state.
     *
     * @param button The button to synchronize.
     * @param toolkit The {@link Webcam} toolkit instance.
     * @param iconSize The square icon dimension in pixels.
     */
    private void syncButton(JButton button, Webcam toolkit, int iconSize) {
        int sharedCount = toolkit.getSharedCount();
        button.setIcon(getIcon(toolkit, iconSize));
        if (sharedCount > 0) {
            button.setToolTipText("Live webcam sharing active (" + sharedCount + " " + (sharedCount == 1 ? "camera" : "cameras") + "). Click to configure.");
        } else {
            button.setToolTipText("Configure or toggle live webcam sharing.");
        }
    }
}
