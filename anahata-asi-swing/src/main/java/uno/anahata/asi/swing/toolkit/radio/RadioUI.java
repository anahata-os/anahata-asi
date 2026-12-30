/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.radio;

import java.util.Map;
import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JFrame;
import javax.swing.JPanel;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.icons.IconUtils;
import uno.anahata.asi.swing.icons.RadioIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.toolkit.render.ToolkitUI;
import uno.anahata.asi.yam.tools.Radio;

/**
 * UI strategy implementation for the {@link Radio} toolkit.
 * <p>
 * Binds the specialized {@link RadioRenderer} panel to the toolkit instance.
 * </p>
 *
 * @author anahata
 */
public class RadioUI implements ToolkitUI<Radio> {

    /**
     * {@inheritDoc}
     * <p>
     * Creates and binds a {@link RadioRenderer} panel for the given {@link Radio} toolkit.
     * </p>
     */
    @Override
    public JPanel createPanel(Radio toolkit, AgiPanel agiPanel) {
        RadioRenderer renderer = new RadioRenderer();
        return renderer.createToolkitPanel(toolkit, agiPanel);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns a {@link RadioIcon} reflecting whether internet radio playback is active
     * for both the toolbar button and the Context tree node.
     * </p>
     */
    @Override
    public Icon getIcon(Radio toolkit, int iconSize) {
        return new RadioIcon(iconSize, toolkit.isPlaying());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Contributes a toolbar button displaying a reactive {@link RadioIcon} so users can
     * immediately spot which AGI session is playing internet radio and open its controls.
     * </p>
     */
    @Override
    public JButton createToolbarButton(Radio toolkit, AgiPanel agiPanel, int iconSize) {
        JButton button = new JButton();
        agiPanel.getAgiConfig().forceSquare(button, iconSize);
        syncButton(button, toolkit, iconSize);

        new EdtPropertyChangeListener(button, toolkit, "playing", evt -> syncButton(button, toolkit, iconSize));
        new EdtPropertyChangeListener(button, toolkit, "currentStationUrl", evt -> syncButton(button, toolkit, iconSize));

        button.addActionListener(e -> {
            Agi agi = agiPanel.getAgi();
            String label = agi.getNickname() != null ? agi.getNickname() : agi.getShortId();
            JFrame frame = new JFrame("Radio - " + label);
            frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size)));
            new EdtPropertyChangeListener(frame.getRootPane(), toolkit, "playing",
                    evt -> frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size))));
            frame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);
            frame.setContentPane(createPanel(toolkit, agiPanel));
            frame.setSize(720, 440);
            frame.setLocationRelativeTo(agiPanel);
            frame.setVisible(true);
        });
        return button;
    }

    /**
     * Updates the radio toolbar button icon and tooltip to match current playback state.
     *
     * @param button The toolbar button to update.
     * @param toolkit The Radio toolkit instance.
     * @param iconSize The square icon dimension in pixels.
     */
    private void syncButton(JButton button, Radio toolkit, int iconSize) {
        boolean playing = toolkit.isPlaying();
        button.setIcon(getIcon(toolkit, iconSize));
        if (playing && toolkit.getCurrentStationUrl() != null) {
            String stationName = Radio.STATIONS.entrySet().stream()
                    .filter(entry -> entry.getValue().equals(toolkit.getCurrentStationUrl()))
                    .map(Map.Entry::getKey)
                    .findFirst()
                    .orElse(toolkit.getCurrentStationUrl());
            button.setToolTipText("Radio playing: " + stationName + ". Click to open Radio controls.");
        } else {
            button.setToolTipText("Radio idle. Click to open Radio controls.");
        }
    }
}
