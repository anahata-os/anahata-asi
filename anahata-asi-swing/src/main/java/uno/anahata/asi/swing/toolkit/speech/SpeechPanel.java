/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.toolkit.speech;

import java.awt.BorderLayout;
import java.awt.FlowLayout;
import java.awt.Font;
import java.beans.PropertyChangeEvent;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import javax.swing.BorderFactory;
import javax.swing.DefaultComboBoxModel;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTextArea;
import javax.swing.UIManager;
import net.miginfocom.swing.MigLayout;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.agi.provider.ModelRef;
import uno.anahata.asi.agi.provider.ResponseModality;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.icons.AudioModalityIcon;
import uno.anahata.asi.swing.icons.BellIcon;
import uno.anahata.asi.swing.icons.StopIcon;
import uno.anahata.asi.swing.internal.SwingTask;
import uno.anahata.asi.swing.provider.ModelRefSelectorPanel;
import uno.anahata.asi.swing.toolkit.render.AbstractToolkitRenderer;
import uno.anahata.asi.yam.tools.Speech;

/**
 * Reusable Swing configuration and playback panel for the {@link Speech}
 * toolkit.
 * <p>
 * Binds reactively to a session's {@link Speech} instance, letting users choose
 * an {@code AUDIO}-capable AI TTS {@link ModelRef} (via
 * {@link ModelRefSelectorPanel}) or fall back to pure-Java offline FreeTTS,
 * pick or type a pre-built voice name, and test or stop speech playback.
 * </p>
 *
 * @author anahata
 */
public class SpeechPanel extends AbstractToolkitRenderer<Speech> {

    /**
     * Label shown in the provider selector when no AI TTS model is configured.
     */
    private static final String OFFLINE_NONE_LABEL = "Offline FreeTTS (No AI Model)";

    /**
     * Standard fallback voice presets offered when an AI TTS model does not
     * advertise an explicit voice catalog.
     */
    private static final List<String> FALLBACK_AI_VOICES = List.of(
            "Aoede", "Puck", "Kore", "Charon", "Fenrir", "Leda", "Orus", "Zephyr"
    );

    /**
     * Default sample phrase pre-populated in the interactive test input box.
     */
    private static final String DEFAULT_TEST_TEXT
            = "Hello from Anahata ASI! Pure-Java speech synthesis is ready.";

    /**
     * Reusable container-scoped provider/model selector filtered to
     * {@link ResponseModality#AUDIO}-capable models.
     */
    private ModelRefSelectorPanel modelSelectorPanel;

    /**
     * Editable combo box for selecting or entering the AI TTS voice name.
     */
    private JComboBox<String> voiceComboBox;

    /**
     * Status label summarizing the active engine and live speaking state.
     */
    private JLabel statusLabel;

    /**
     * Text input area for interactive speech testing.
     */
    private JTextArea testTextArea;

    /**
     * Button triggering asynchronous speech synthesis of {@link #testTextArea}.
     */
    private JButton speakButton;

    /**
     * Button immediately cancelling active speech playback.
     */
    private JButton stopButton;

    /**
     * Re-entrancy guard preventing programmatic UI refreshes from firing domain
     * mutation callbacks.
     */
    private boolean updatingUi;

    /**
     * {@inheritDoc}
     * <p>
     * Builds the speech configuration form, wires the audio-filtered
     * {@link ModelRefSelectorPanel}, populates voice presets, and binds
     * reactive controls to the attached {@link Speech} toolkit instance.
     * </p>
     */
    @Override
    protected void onBind() {
        removeAll();
        setLayout(new BorderLayout(0, 10));
        setBorder(BorderFactory.createEmptyBorder(12, 12, 12, 12));

        JPanel formPanel = new JPanel(new MigLayout("insets 0, fillx, gap 8", "[right]10[grow,fill]", "[]8[]8[]"));
        formPanel.setOpaque(false);

        JLabel titleLabel = new JLabel("Speech & AI Text-to-Speech (TTS)", new AudioModalityIcon(18), JLabel.LEFT);
        titleLabel.setFont(titleLabel.getFont().deriveFont(Font.BOLD, 14f));
        formPanel.add(titleLabel, "span 2, alignx left, wrap");

        modelSelectorPanel = new ModelRefSelectorPanel(
                agiPanel.getAgi().getConfig().getAsiContainer(),
                agiPanel.getAgi()::getProviders,
                SpeechPanel::supportsAudioOutput,
                OFFLINE_NONE_LABEL,
                agiPanel.getAgiConfig(),
                "w 190!",
                "growx, wmin 200",
                16
        );
        modelSelectorPanel.setOnModelSelected(ref -> {
            if (!updatingUi) {
                anahataToolkit.setTtsModelRef(ref);
                syncVoiceOptions();
                syncStatusAndButtons();
            }
        });
        formPanel.add(new JLabel("TTS Model:"));
        formPanel.add(modelSelectorPanel, "growx, wrap");

        voiceComboBox = new JComboBox<>();
        voiceComboBox.setEditable(true);
        voiceComboBox.setToolTipText("Pre-built AI TTS voice name (e.g. Aoede, Puck, Kore)");
        voiceComboBox.addActionListener(e -> {
            if (!updatingUi && voiceComboBox.isEnabled()) {
                Object selected = voiceComboBox.getSelectedItem();
                String voice = selected != null ? selected.toString() : null;
                anahataToolkit.setVoiceName(voice);
                syncStatusAndButtons();
            }
        });
        formPanel.add(new JLabel("AI Voice:"));
        formPanel.add(voiceComboBox, "w 220!, alignx left, wrap");

        statusLabel = new JLabel();
        statusLabel.setForeground(UIManager.getColor("Label.disabledForeground"));
        formPanel.add(new JLabel("Status:"));
        formPanel.add(statusLabel, "growx, wrap");

        add(formPanel, BorderLayout.NORTH);

        JPanel testPanel = new JPanel(new BorderLayout(0, 6));
        testPanel.setOpaque(false);
        testPanel.setBorder(BorderFactory.createTitledBorder("Test Speech"));

        testTextArea = new JTextArea(DEFAULT_TEST_TEXT, 4, 40);
        testTextArea.setLineWrap(true);
        testTextArea.setWrapStyleWord(true);
        JScrollPane textScroll = new JScrollPane(testTextArea);
        testPanel.add(textScroll, BorderLayout.CENTER);

        JPanel actionsPanel = new JPanel(new FlowLayout(FlowLayout.RIGHT, 8, 0));
        actionsPanel.setOpaque(false);

        JButton beepButton = new JButton("Beep", new BellIcon(14));
        beepButton.setToolTipText("Play a quick system alert beep");
        beepButton.addActionListener(e -> anahataToolkit.beep());
        actionsPanel.add(beepButton);

        stopButton = new JButton("Stop", new StopIcon(14));
        stopButton.setToolTipText("Stop active speech playback");
        stopButton.addActionListener(e -> anahataToolkit.stopSpeaking());
        actionsPanel.add(stopButton);

        speakButton = new JButton("Speak", new AudioModalityIcon(14));
        speakButton.setToolTipText("Speak the sample text using the configured engine");
        speakButton.addActionListener(e -> triggerSpeakTest());
        actionsPanel.add(speakButton);

        testPanel.add(actionsPanel, BorderLayout.SOUTH);
        add(testPanel, BorderLayout.CENTER);

        syncAllFromToolkit();
        revalidate();
        repaint();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Synchronizes the model selector, voice dropdown, status label, and button
     * enablement whenever the underlying {@link Speech} toolkit fires a
     * property change event.
     * </p>
     */
    @Override
    public void propertyChange(PropertyChangeEvent evt) {
        String prop = evt.getPropertyName();
        if ("ttsModelRef".equals(prop)) {
            syncModelSelection();
            syncVoiceOptions();
            syncStatusAndButtons();
        } else if ("voiceName".equals(prop)) {
            syncVoiceOptions();
            syncStatusAndButtons();
        } else if ("speaking".equals(prop)) {
            syncStatusAndButtons();
        }
    }

    /**
     * Checks whether a model declares {@link ResponseModality#AUDIO} output
     * support.
     *
     * @param model The model to inspect.
     * @return {@code true} if the model supports audio output.
     */
    private static boolean supportsAudioOutput(AbstractModel model) {
        List<ResponseModality> modalities = model.getSupportedResponseModalities();
        return modalities != null && modalities.contains(ResponseModality.AUDIO);
    }

    /**
     * Performs a complete UI synchronization from the bound {@link Speech}
     * toolkit state.
     */
    private void syncAllFromToolkit() {
        syncModelSelection();
        syncVoiceOptions();
        syncStatusAndButtons();
    }

    /**
     * Synchronizes {@link #modelSelectorPanel} to match
     * {@link Speech#getTtsModelRef()}.
     */
    private void syncModelSelection() {
        ModelRef target = anahataToolkit.getTtsModelRef();
        if (Objects.equals(modelSelectorPanel.getSelectedModelRef(), target)) {
            return;
        }
        updatingUi = true;
        try {
            modelSelectorPanel.setSelectedModelRef(target);
        } finally {
            updatingUi = false;
        }
    }

    /**
     * Populates {@link #voiceComboBox} with the resolved model's advertised
     * voice names (or {@link #FALLBACK_AI_VOICES} if none are advertised) and
     * enables or disables it based on whether an AI TTS model is active.
     */
    private void syncVoiceOptions() {
        ModelRef ref = anahataToolkit.getTtsModelRef();
        AbstractModel resolved = ref != null ? ref.resolve().orElse(null) : null;
        String currentVoice = StringUtils.defaultIfBlank(anahataToolkit.getVoiceName(), Speech.DEFAULT_AI_VOICE);

        updatingUi = true;
        try {
            DefaultComboBoxModel<String> model = new DefaultComboBoxModel<>();
            if (resolved != null) {
                Set<String> voices = new LinkedHashSet<>();
                List<String> modelVoices = resolved.getSupportedVoiceNames();
                if (modelVoices != null && !modelVoices.isEmpty()) {
                    voices.addAll(modelVoices);
                } else {
                    voices.addAll(FALLBACK_AI_VOICES);
                }
                voices.add(currentVoice);
                for (String v : voices) {
                    model.addElement(v);
                }
                voiceComboBox.setModel(model);
                voiceComboBox.setSelectedItem(currentVoice);
                voiceComboBox.setEnabled(true);
                voiceComboBox.setToolTipText("Select or enter a voice name for " + resolved.getDisplayName());
            } else {
                model.addElement("kevin16 (Offline FreeTTS)");
                voiceComboBox.setModel(model);
                voiceComboBox.setSelectedIndex(0);
                voiceComboBox.setEnabled(false);
                voiceComboBox.setToolTipText("Select an AI TTS model above to choose an AI voice");
            }
        } finally {
            updatingUi = false;
        }
    }

    /**
     * Refreshes the status summary label and Speak/Stop button enablement.
     */
    private void syncStatusAndButtons() {
        ModelRef ref = anahataToolkit.getTtsModelRef();
        AbstractModel resolved = ref != null ? ref.resolve().orElse(null) : null;
        boolean speaking = anahataToolkit.isSpeaking();

        String engineSummary;
        if (resolved != null) {
            engineSummary = "AI TTS (" + resolved.getProvider().getDisplayName()
                    + " / " + resolved.getDisplayName()
                    + ", voice: " + StringUtils.defaultIfBlank(anahataToolkit.getVoiceName(), Speech.DEFAULT_AI_VOICE) + ")";
        } else if (ref != null && !ref.isEmpty()) {
            engineSummary = "Unresolved AI model (" + ref + ") — using Offline FreeTTS fallback";
        } else {
            engineSummary = "Offline FreeTTS (kevin16)";
        }

        statusLabel.setText((speaking ? "Speaking... — " : "Idle — ") + engineSummary);
        speakButton.setEnabled(!speaking);
        stopButton.setEnabled(speaking);
    }

    /**
     * Executes {@link Speech#speak(String)} on a background {@link SwingTask}
     * for the text currently entered in {@link #testTextArea}.
     */
    private void triggerSpeakTest() {
        String text = StringUtils.trimToNull(testTextArea.getText());
        if (text == null) {
            return;
        }
        new SwingTask<>(
                this,
                agiPanel.getAgi().getConfig().getAsiContainer(),
                "Speaking Sample Text",
                () -> anahataToolkit.speak(text),
                result -> syncStatusAndButtons(),
                ex -> ExceptionDialog.show(this, "Speech Synthesis", "Failed to synthesize or play speech.", ex),
                false
        ).start();
    }
}
