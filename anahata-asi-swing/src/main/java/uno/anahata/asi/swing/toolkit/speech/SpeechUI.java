/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.speech;

import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JFrame;
import javax.swing.JPanel;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.ModelRef;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.icons.AudioModalityIcon;
import uno.anahata.asi.swing.icons.IconUtils;
import uno.anahata.asi.swing.icons.StopIcon;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.toolkit.render.ToolkitUI;
import uno.anahata.asi.yam.tools.Speech;

/**
 * UI strategy implementation for the {@link Speech} toolkit.
 * <p>
 * Binds {@link SpeechPanel} to the Context Explorer and contributes a reactive
 * toolbar button displaying active speech engine configuration and playback
 * status.
 * </p>
 *
 * @author anahata
 */
public class SpeechUI implements ToolkitUI<Speech> {

    /**
     * {@inheritDoc}
     * <p>
     * Creates and binds a {@link SpeechPanel} for the specified {@link Speech}
     * toolkit instance.
     * </p>
     */
    @Override
    public JPanel createPanel(Speech toolkit, AgiPanel agiPanel) {
        SpeechPanel panel = new SpeechPanel();
        return panel.createToolkitPanel(toolkit, agiPanel);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns an {@link AudioModalityIcon} when idle or a {@link StopIcon}
     * while speech playback is active.
     * </p>
     */
    @Override
    public Icon getIcon(Speech toolkit, int iconSize) {
        return toolkit.isSpeaking() ? new StopIcon(iconSize) : new AudioModalityIcon(iconSize);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Contributes a reactive toolbar button that reflects the configured TTS
     * engine and active playback state and opens a detached {@link SpeechPanel}
     * frame on click.
     * </p>
     */
    @Override
    public JButton createToolbarButton(Speech toolkit, AgiPanel agiPanel, int iconSize) {
        JButton button = new JButton();
        agiPanel.getAgiConfig().forceSquare(button, iconSize);
        syncButton(button, toolkit, iconSize);

        new EdtPropertyChangeListener(button, toolkit, "speaking", evt -> syncButton(button, toolkit, iconSize));
        new EdtPropertyChangeListener(button, toolkit, "ttsModelRef", evt -> syncButton(button, toolkit, iconSize));
        new EdtPropertyChangeListener(button, toolkit, "voiceName", evt -> syncButton(button, toolkit, iconSize));

        button.addActionListener(e -> {
            Agi agi = agiPanel.getAgi();
            String label = agi.getNickname() != null ? agi.getNickname() : agi.getShortId();
            JFrame frame = new JFrame("Speech / TTS - " + label);
            frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size)));
            new EdtPropertyChangeListener(frame.getRootPane(), toolkit, "speaking",
                    evt -> frame.setIconImages(IconUtils.toWindowImages(size -> getIcon(toolkit, size))));
            frame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);
            frame.setContentPane(createPanel(toolkit, agiPanel));
            frame.setSize(680, 380);
            frame.setLocationRelativeTo(agiPanel);
            frame.setVisible(true);
        });
        return button;
    }

    /**
     * Synchronizes the speech toolbar button's icon and tooltip with the
     * current {@link Speech} configuration and playback state.
     *
     * @param button The toolbar button to update.
     * @param toolkit The {@link Speech} toolkit instance.
     * @param iconSize The nominal square icon dimension in pixels.
     */
    private void syncButton(JButton button, Speech toolkit, int iconSize) {
        button.setIcon(getIcon(toolkit, iconSize));
        ModelRef ref = toolkit.getTtsModelRef();
        AbstractModel resolved = ref != null ? ref.resolve().orElse(null) : null;
        String engine = resolved != null
                ? resolved.getDisplayName() + " (" + StringUtils.defaultIfBlank(toolkit.getVoiceName(), Speech.DEFAULT_AI_VOICE) + ")"
                : "Offline FreeTTS";
        String state = toolkit.isSpeaking() ? "Speaking" : "Idle";
        button.setToolTipText("Speech (" + state + " — " + engine + "). Click to open Speech / TTS controls.");
    }
}
