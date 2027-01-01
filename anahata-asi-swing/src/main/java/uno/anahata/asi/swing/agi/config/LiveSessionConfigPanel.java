/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.config;

import java.awt.Font;
import java.beans.PropertyChangeEvent;
import java.beans.PropertyChangeListener;
import java.io.File;
import java.util.List;
import javax.swing.BorderFactory;
import javax.swing.DefaultComboBoxModel;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JTextField;
import javax.swing.SpinnerNumberModel;
import javax.swing.filechooser.FileNameExtensionFilter;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import net.miginfocom.swing.MigLayout;
import org.apache.commons.lang3.StringUtils;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextManager;
import uno.anahata.asi.agi.live.AvatarMode;
import uno.anahata.asi.agi.live.LiveSessionConfig;
import uno.anahata.asi.agi.message.AbstractMessage;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.swing.agi.SwingAgiConfig;
import uno.anahata.asi.swing.agi.SwingAgiConfig.UITheme;
import uno.anahata.asi.swing.components.DisplayableListCellRenderer;
import uno.anahata.asi.swing.components.ScrollablePanel;
import uno.anahata.asi.swing.components.SliderSpinner;

/**
 * A dedicated configuration panel for full-duplex live streaming sessions (LiveConfig).
 * <p>
 * Manages parameters for speech synthesis voices, talking avatars, affective dialogue,
 * proactive vision, video frame rate, and server-side sliding window compression thresholds.
 * Dynamically updates available voices and avatars based on the currently selected model.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@Getter
public class LiveSessionConfigPanel extends ScrollablePanel implements PropertyChangeListener {

    /**
     * The underlying live session configuration blueprint being edited.
     */
    private final LiveSessionConfig config;

    /**
     * The parent AGI session orchestrator.
     */
    private final Agi agi;

    /**
     * Dropdown selector for pre-built speech synthesis voices.
     */
    private JComboBox<String> voiceDropdown;

    /**
     * Dropdown selector for avatar synthesis mode (Off, Provider Prebuilt, or Custom Reference Image).
     */
    private JComboBox<AvatarMode> avatarModeDropdown;

    /**
     * Label for the prebuilt avatar dropdown (shown only when {@link AvatarMode#PREBUILT} is active).
     */
    private JLabel prebuiltAvatarLabel;

    /**
     * Dropdown selector for provider-hosted prebuilt avatars.
     */
    private JComboBox<String> avatarDropdown;

    /**
     * Label for the custom reference avatar image path controls.
     */
    private JLabel customAvatarLabel;

    /**
     * Row panel housing the custom reference avatar path field, file browser, and default reset button.
     */
    private JPanel customAvatarRow;

    /**
     * Read-only text field showing the active custom avatar image path (or bundled default indicator).
     */
    private JTextField avatarPathField;

    /**
     * Button opening a file chooser to select a custom avatar reference image.
     */
    private JButton browseAvatarButton;

    /**
     * Button resetting the custom avatar path to the bundled {@code /anahata-avatar.png} resource.
     */
    private JButton defaultAvatarButton;

    /**
     * Checkbox to toggle emotion detection and affective dialogue adaptation.
     */
    private JCheckBox affectiveDialogCheckbox;

    /**
     * Checkbox to toggle proactive model speech upon visual motion or screen
     * changes.
     */
    private JCheckBox proactiveVisionCheckbox;

    /**
     * Checkbox toggling continuous ContextProvider text streaming over
     * {@code realtimeInput.text}.
     */
    private JCheckBox streamContextTextCheckbox;
    /**
     * Checkbox toggling live {@code contextUpdate} pushes whenever aggregated system instructions change.
     */
    private JCheckBox syncSystemInstructionsCheckbox;
    /**
     * Checkbox to toggle software Acoustic Echo Cancellation (AEC) RMS gating during speaker playback.
     */
    private JCheckBox echoCancellationCheckbox;

    /**
     * Slider/spinner control for the normalized RMS threshold required to barge in over speaker playback.
     */
    private SliderSpinner bargeInThresholdControl;

    /**
     * Checkbox enabling prior conversation history replay upon opening a fresh live session.
     */
    private JCheckBox replayHistoryCheckbox;

    /**
     * Slider/spinner capping the trailing history token budget replayed on live connect (0 = all).
     */
    private SliderSpinner replayMaxTokensControl;

    /**
     * Checkbox controlling whether completed tool calls and responses are
     * included in live history replay.
     */
    private JCheckBox replayToolCallsCheckbox;

    /**
     * Checkbox controlling whether model reasoning thoughts are included in
     * live history replay.
     */
    private JCheckBox replayThoughtsCheckbox;

    /**
     * Checkbox controlling whether historical binary media attachments are included in live history replay.
     */
    private JCheckBox replayMediaCheckbox;

    /**
     * Dynamic summary label showing how many historical messages and tokens will be replayed under current settings.
     */
    private JLabel replayPreviewSummaryLabel;
    /**
     * Slider/spinner control for the video streaming frame rate.
     */
    private SliderSpinner videoFpsControl;

    /**
     * Slider/spinner control for the sliding window trigger token threshold.
     */
    private SliderSpinner slidingTriggerControl;

    /**
     * Slider/spinner control for the sliding window target token threshold.
     */
    private SliderSpinner slidingTargetControl;

    /**
     * Guard suppressing control listener feedback during programmatic UI refreshes.
     */
    private boolean updatingUi;

    /**
     * Constructs a new LiveSessionConfigPanel.
     *
     * @param config The live session configuration to edit.
     * @param agi The parent AGI session.
     */
    public LiveSessionConfigPanel(LiveSessionConfig config, Agi agi) {
        this.config = config;
        this.agi = agi;
        initComponents();
        loadConfig();
        agi.addPropertyChangeListener(this);
    }

    /**
     * Initializes UI layout and components using MigLayout.
     */
    private void initComponents() {
        setLayout(new MigLayout("fillx, insets 10", "[grow,fill]", "[]10[]10[]10[]"));

        // --- 1. VOICE & AVATAR SETTINGS ---
        JPanel voicePanel = createSectionPanel("Speech & Avatar Identity");
        voicePanel.setLayout(new MigLayout("fillx, insets 10, hidemode 3", "[right]10[grow,fill,pref:pref:440]"));

        voicePanel.add(new JLabel("Voice Name:"));
        voiceDropdown = new JComboBox<>();
        voicePanel.add(voiceDropdown, "wrap");

        voicePanel.add(new JLabel("Avatar Mode:"));
        avatarModeDropdown = new JComboBox<>(AvatarMode.values());
        avatarModeDropdown.setRenderer(new DisplayableListCellRenderer());
        voicePanel.add(avatarModeDropdown, "wrap");

        prebuiltAvatarLabel = new JLabel("Prebuilt Avatar:");
        avatarDropdown = new JComboBox<>();
        voicePanel.add(prebuiltAvatarLabel);
        voicePanel.add(avatarDropdown, "wrap");

        customAvatarLabel = new JLabel("Reference Image:");
        customAvatarRow = new JPanel(new MigLayout("ins 0, fillx", "[grow,fill]4[pref!]4[pref!]"));
        customAvatarRow.setOpaque(false);
        avatarPathField = new JTextField();
        avatarPathField.setEditable(false);
        avatarPathField.setToolTipText("Custom portrait image path (leave blank to use bundled " + LiveSessionConfig.DEFAULT_AVATAR_RESOURCE + ")");
        browseAvatarButton = new JButton("Browse...");
        defaultAvatarButton = new JButton("Default");
        defaultAvatarButton.setToolTipText("Use bundled " + LiveSessionConfig.DEFAULT_AVATAR_RESOURCE);
        customAvatarRow.add(avatarPathField, "growx");
        customAvatarRow.add(browseAvatarButton);
        customAvatarRow.add(defaultAvatarButton);
        voicePanel.add(customAvatarLabel);
        voicePanel.add(customAvatarRow, "wrap");

        add(voicePanel, "wrap");

        // --- 2. CONVERSATION, PROACTIVITY & AUDIO (AEC) ---
        JPanel proactivityPanel = createSectionPanel("Dialogue, Proactivity & Audio (AEC)");
        proactivityPanel.setLayout(new MigLayout("fillx, insets 10", "[right]10[grow,fill]"));

        affectiveDialogCheckbox = new JCheckBox("Enable emotion detection and affective dialogue (not supported by all models, e.g. gemini-4-live)");
        proactivityPanel.add(new JLabel("Affective Dialogue:"));
        proactivityPanel.add(affectiveDialogCheckbox, "wrap");

        proactiveVisionCheckbox = new JCheckBox("Allow model to proactively speak upon visual motion or code changes");
        proactivityPanel.add(new JLabel("Proactive Vision:"));
        proactivityPanel.add(proactiveVisionCheckbox, "wrap");

        streamContextTextCheckbox = new JCheckBox("Stream continuous ContextProvider text over realtimeInput.text (experimental)");
        proactivityPanel.add(new JLabel("Context Text:"));
        proactivityPanel.add(streamContextTextCheckbox, "wrap");

        syncSystemInstructionsCheckbox = new JCheckBox("Push live contextUpdate when system instructions or enabled tool definitions change");
        proactivityPanel.add(new JLabel("Live Context Update:"));
        proactivityPanel.add(syncSystemInstructionsCheckbox, "wrap");

        echoCancellationCheckbox = new JCheckBox("Suppress speaker bleed via RMS gating (disable when wearing headphones)");
        proactivityPanel.add(new JLabel("Echo Cancellation:"));
        proactivityPanel.add(echoCancellationCheckbox, "wrap");

        proactivityPanel.add(new JLabel("Barge-In Threshold:"));
        bargeInThresholdControl = new SliderSpinner(new SpinnerNumberModel(0.08, 0.01, 0.50, 0.01), 1, 50, 100.0);
        bargeInThresholdControl.setToolTipText("Minimum mic RMS amplitude (0.01–0.50) required to interrupt model speech over speakers");
        proactivityPanel.add(bargeInThresholdControl, "wrap");

        add(proactivityPanel, "wrap");

        // --- 3. PRIOR CONVERSATION HISTORY REPLAY ---
        JPanel replayPanel = createSectionPanel("Conversation History Seed (On Fresh Connect)");
        replayPanel.setLayout(new MigLayout("fillx, insets 10", "[right]10[grow,fill]"));

        replayHistoryCheckbox = new JCheckBox("Seed prior conversation turns when opening a fresh Live session");
        replayPanel.add(new JLabel("Seed History:"));
        replayPanel.add(replayHistoryCheckbox, "wrap");

        replayPanel.add(new JLabel("Max Seed Tokens (0 = All):"));
        replayMaxTokensControl = new SliderSpinner(new SpinnerNumberModel(16000, 0, 128000, 2000), 0, 128000, 1.0);
        replayMaxTokensControl.setToolTipText("Maximum trailing conversation tokens seeded from most recent backwards on fresh Live connect (0 = all)");
        replayPanel.add(replayMaxTokensControl, "wrap");

        replayToolCallsCheckbox = new JCheckBox("Include completed tool calls & responses");
        replayPanel.add(new JLabel("Tool Calls:"));
        replayPanel.add(replayToolCallsCheckbox, "wrap");

        replayThoughtsCheckbox = new JCheckBox("Include model reasoning thoughts");
        replayPanel.add(new JLabel("Thoughts:"));
        replayPanel.add(replayThoughtsCheckbox, "wrap");

        replayMediaCheckbox = new JCheckBox("Include historical binary media attachments");
        replayPanel.add(new JLabel("Media Blobs:"));
        replayPanel.add(replayMediaCheckbox, "wrap");

        replayPreviewSummaryLabel = new JLabel();
        replayPanel.add(new JLabel("Seed Summary:"));
        replayPanel.add(replayPreviewSummaryLabel, "wrap");

        add(replayPanel, "wrap");

        // --- 4. VIDEO & MEMORY BUFFER THRESHOLDS ---
        JPanel streamPanel = createSectionPanel("Stream Bandwidth & Sliding Window Compression");
        streamPanel.setLayout(new MigLayout("insets 10, hidemode 3", "[right]10[grow,fill,pref:pref:440]"));

        streamPanel.add(new JLabel("Context Update Frequency (Hz):"));
        videoFpsControl = new SliderSpinner(new SpinnerNumberModel(1.0, 0.5, 5.0, 0.5), 5, 50, 10.0);
        videoFpsControl.setToolTipText("Target frequency (rounds per second) for evaluating and streaming active Live ContextProviders (including Screens and Webcam)");
        streamPanel.add(videoFpsControl, "wrap");

        streamPanel.add(new JLabel("Compression Trigger:"));
        slidingTriggerControl = new SliderSpinner(new SpinnerNumberModel(80000, 10000, 200000, 5000), 10000, 200000, 1.0);
        streamPanel.add(slidingTriggerControl, "wrap");

        streamPanel.add(new JLabel("Compression Target:"));
        slidingTargetControl = new SliderSpinner(new SpinnerNumberModel(40000, 5000, 100000, 5000), 5000, 100000, 1.0);
        streamPanel.add(slidingTargetControl, "wrap");

        add(streamPanel, "wrap");

        setupListeners();
    }

    /**
     * Installs event listeners for updating the underlying LiveSessionConfig.
     */
    private void setupListeners() {
        voiceDropdown.addActionListener(e -> {
            if (updatingUi) {
                return;
            }
            String voice = (String) voiceDropdown.getSelectedItem();
            if (StringUtils.isNotBlank(voice)) {
                config.setVoiceName(voice);
            }
        });

        avatarModeDropdown.addActionListener(e -> {
            if (updatingUi) {
                return;
            }
            AvatarMode mode = (AvatarMode) avatarModeDropdown.getSelectedItem();
            config.setAvatarMode(mode != null ? mode : AvatarMode.NONE);
            updateAvatarRowVisibility();
        });

        avatarDropdown.addActionListener(e -> {
            if (updatingUi) {
                return;
            }
            String avatar = (String) avatarDropdown.getSelectedItem();
            config.setAvatarName(StringUtils.trimToNull(avatar));
        });

        browseAvatarButton.addActionListener(e -> {
            JFileChooser chooser = new JFileChooser();
            chooser.setDialogTitle("Select Avatar Reference Image");
            chooser.setFileFilter(new FileNameExtensionFilter("Images (PNG, JPG, JPEG, WEBP)", "png", "jpg", "jpeg", "webp"));
            if (StringUtils.isNotBlank(config.getAvatarReferenceImagePath())) {
                File current = new File(config.getAvatarReferenceImagePath());
                if (current.getParentFile() != null && current.getParentFile().exists()) {
                    chooser.setCurrentDirectory(current.getParentFile());
                }
            }
            if (chooser.showOpenDialog(this) == JFileChooser.APPROVE_OPTION) {
                String path = chooser.getSelectedFile().getAbsolutePath();
                config.setAvatarReferenceImagePath(path);
                avatarPathField.setText(path);
            }
        });

        defaultAvatarButton.addActionListener(e -> {
            config.setAvatarReferenceImagePath(null);
            avatarPathField.setText("Bundled default (" + LiveSessionConfig.DEFAULT_AVATAR_RESOURCE + ")");
        });

        affectiveDialogCheckbox.addActionListener(e -> config.setEnableAffectiveDialog(affectiveDialogCheckbox.isSelected()));
        proactiveVisionCheckbox.addActionListener(e -> config.setEnableProactiveVision(proactiveVisionCheckbox.isSelected()));
        streamContextTextCheckbox.addActionListener(e -> config.setStreamContextText(streamContextTextCheckbox.isSelected()));
        syncSystemInstructionsCheckbox.addActionListener(e -> config.setSyncContextUpdatesLive(syncSystemInstructionsCheckbox.isSelected()));
        echoCancellationCheckbox.addActionListener(e -> {
            boolean enabled = echoCancellationCheckbox.isSelected();
            config.setEchoCancellationEnabled(enabled);
            updateControlEnablement();
        });
        bargeInThresholdControl.addChangeListener(e -> {
            if (!updatingUi) {
                config.setBargeInRmsThreshold(((Number) bargeInThresholdControl.getValue()).doubleValue());
            }
        });

        replayHistoryCheckbox.addActionListener(e -> {
            config.setReplayHistoryOnConnect(replayHistoryCheckbox.isSelected());
            updateControlEnablement();
            updateReplayPreviewSummary();
        });
        replayMaxTokensControl.addChangeListener(e -> {
            if (!updatingUi) {
                config.setHistoryReplayMaxTokens(((Number) replayMaxTokensControl.getValue()).intValue());
                updateReplayPreviewSummary();
            }
        });
        replayToolCallsCheckbox.addActionListener(e -> {
            config.setReplayIncludeToolCalls(replayToolCallsCheckbox.isSelected());
            updateReplayPreviewSummary();
        });
        replayThoughtsCheckbox.addActionListener(e -> {
            config.setReplayIncludeThoughts(replayThoughtsCheckbox.isSelected());
            updateReplayPreviewSummary();
        });
        replayMediaCheckbox.addActionListener(e -> {
            config.setReplayIncludeMedia(replayMediaCheckbox.isSelected());
            updateReplayPreviewSummary();
        });

        videoFpsControl.addChangeListener(e -> {
            if (!updatingUi) {
                config.setVideoFps(((Number) videoFpsControl.getValue()).floatValue());
            }
        });
        slidingTriggerControl.addChangeListener(e -> {
            if (!updatingUi) {
                config.setSlidingWindowTriggerTokens(((Number) slidingTriggerControl.getValue()).longValue());
            }
        });
        slidingTargetControl.addChangeListener(e -> {
            if (!updatingUi) {
                config.setSlidingWindowTargetTokens(((Number) slidingTargetControl.getValue()).longValue());
            }
        });
    }

    /**
     * Loads current configuration values into the UI components.
     */
    private void loadConfig() {
        updatingUi = true;
        try {
            AvatarMode mode = config.getAvatarMode() != null ? config.getAvatarMode() : AvatarMode.NONE;
            avatarModeDropdown.setSelectedItem(mode);
            avatarPathField.setText(StringUtils.isNotBlank(config.getAvatarReferenceImagePath())
                    ? config.getAvatarReferenceImagePath()
                    : "Bundled default (" + LiveSessionConfig.DEFAULT_AVATAR_RESOURCE + ")");

            affectiveDialogCheckbox.setSelected(config.isEnableAffectiveDialog());
            proactiveVisionCheckbox.setSelected(config.isEnableProactiveVision());
            streamContextTextCheckbox.setSelected(config.isStreamContextText());
            syncSystemInstructionsCheckbox.setSelected(config.isSyncContextUpdatesLive());
            echoCancellationCheckbox.setSelected(config.isEchoCancellationEnabled());
            bargeInThresholdControl.setValue(Math.max(0.01, Math.min(0.50, config.getBargeInRmsThreshold())));

            replayHistoryCheckbox.setSelected(config.isReplayHistoryOnConnect());
            replayMaxTokensControl.setValue(Math.max(0, Math.min(128000, config.getHistoryReplayMaxTokens())));
            replayToolCallsCheckbox.setSelected(config.isReplayIncludeToolCalls());
            replayThoughtsCheckbox.setSelected(config.isReplayIncludeThoughts());
            replayMediaCheckbox.setSelected(config.isReplayIncludeMedia());

            videoFpsControl.setValue((double) config.getVideoFps());
            if (config.getSlidingWindowTriggerTokens() != null) {
                slidingTriggerControl.setValue(config.getSlidingWindowTriggerTokens().intValue());
            }
            if (config.getSlidingWindowTargetTokens() != null) {
                slidingTargetControl.setValue(config.getSlidingWindowTargetTokens().intValue());
            }
        } finally {
            updatingUi = false;
        }
        refreshModelCapabilities();
        updateReplayPreviewSummary();
    }

    /**
     * Refreshes the available voice and avatar options based on the active model's capabilities.
     */
    public void refreshModelCapabilities() {
        updatingUi = true;
        try {
            AbstractModel model = agi.getSelectedModel();

            // 1. Populate Voices
            DefaultComboBoxModel<String> voiceModel = new DefaultComboBoxModel<>();
            List<String> voices = model != null ? model.getSupportedVoiceNames() : List.of();
            if (voices.isEmpty()) {
                voiceModel.addElement("Puck");
                voiceModel.addElement("Charon");
                voiceModel.addElement("Kore");
                voiceModel.addElement("Fenrir");
                voiceModel.addElement("Aoede");
            } else {
                voices.forEach(voiceModel::addElement);
            }
            voiceDropdown.setModel(voiceModel);
            if (config.getVoiceName() != null) {
                voiceDropdown.setSelectedItem(config.getVoiceName());
            }

            // 2. Populate Prebuilt Avatars
            DefaultComboBoxModel<String> avatarModel = new DefaultComboBoxModel<>();
            List<String> avatars = model != null ? model.getSupportedAvatarNames() : List.of();
            avatars.forEach(avatarModel::addElement);
            avatarDropdown.setModel(avatarModel);
            if (StringUtils.isNotBlank(config.getAvatarName())) {
                avatarDropdown.setSelectedItem(config.getAvatarName());
            } else if (avatarModel.getSize() > 0) {
                avatarDropdown.setSelectedIndex(0);
            }
        } finally {
            updatingUi = false;
        }
        updateAvatarRowVisibility();
        updateControlEnablement();
    }

    /**
     * Toggles visibility of prebuilt vs. custom avatar rows according to the selected {@link AvatarMode}.
     */
    private void updateAvatarRowVisibility() {
        AvatarMode mode = config.getAvatarMode() != null ? config.getAvatarMode() : AvatarMode.NONE;
        boolean showPrebuilt = mode == AvatarMode.PREBUILT;
        boolean showCustom = mode == AvatarMode.CUSTOM_IMAGE;
        prebuiltAvatarLabel.setVisible(showPrebuilt);
        avatarDropdown.setVisible(showPrebuilt);
        customAvatarLabel.setVisible(showCustom);
        customAvatarRow.setVisible(showCustom);
        revalidate();
        repaint();
    }

    /**
     * Synchronizes enabled states across all controls based on whether the
     * active model supports Live streaming and whether dependent checkboxes
     * (AEC, history replay) are toggled on.
     */
    private void updateControlEnablement() {
        AbstractModel model = agi.getSelectedModel();
        boolean supportsLive = model != null && model.isSupportsLive();

        voiceDropdown.setEnabled(supportsLive);
        avatarModeDropdown.setEnabled(supportsLive);
        avatarDropdown.setEnabled(supportsLive);
        browseAvatarButton.setEnabled(supportsLive);
        defaultAvatarButton.setEnabled(supportsLive);

        affectiveDialogCheckbox.setEnabled(supportsLive);
        proactiveVisionCheckbox.setEnabled(supportsLive);
        streamContextTextCheckbox.setEnabled(supportsLive);
        syncSystemInstructionsCheckbox.setEnabled(supportsLive);
        echoCancellationCheckbox.setEnabled(supportsLive);
        bargeInThresholdControl.setEnabled(supportsLive && echoCancellationCheckbox.isSelected());

        replayHistoryCheckbox.setEnabled(supportsLive);
        boolean replayEnabled = supportsLive && replayHistoryCheckbox.isSelected();
        replayMaxTokensControl.setEnabled(replayEnabled);
        replayToolCallsCheckbox.setEnabled(replayEnabled);
        replayThoughtsCheckbox.setEnabled(replayEnabled);
        replayMediaCheckbox.setEnabled(replayEnabled);

        videoFpsControl.setEnabled(supportsLive);
        slidingTriggerControl.setEnabled(supportsLive);
        slidingTargetControl.setEnabled(supportsLive);
    }

    /**
     * Recomputes and displays the live count and estimated token footprint of
     * trailing messages matching the current Live replay settings.
     */
    private void updateReplayPreviewSummary() {
        if (!config.isReplayHistoryOnConnect()) {
            replayPreviewSummaryLabel.setText("History seeding disabled.");
            return;
        }
        List<AbstractMessage> selected = ContextManager.selectTrailingHistory(
                agi,
                config.getHistoryReplayMaxTokens(),
                config.isReplayIncludeToolCalls(),
                config.isReplayIncludeThoughts(),
                config.isReplayIncludeMedia());
        if (selected.isEmpty()) {
            replayPreviewSummaryLabel.setText("0 qualifying messages in history.");
            return;
        }
        boolean includePruned = agi.getRequestConfig().isIncludePruned();
        int estTokens = selected.stream()
                .mapToInt(m -> ContextManager.estimateMessageTokens(
                        m,
                        includePruned,
                        config.isReplayIncludeToolCalls(),
                        config.isReplayIncludeThoughts(),
                        config.isReplayIncludeMedia()))
                .sum();
        long firstId = selected.get(0).getSequentialId();
        long lastId = selected.get(selected.size() - 1).getSequentialId();
        String budgetLabel = config.getHistoryReplayMaxTokens() > 0
                ? String.format(" / %,d", config.getHistoryReplayMaxTokens())
                : " (All)";
        replayPreviewSummaryLabel.setText(String.format("Will seed %d message(s) (#%d–#%d, ~%,d%s tokens) — view exact JSON via Status bar 'History'",
                selected.size(), firstId, lastId, estTokens, budgetLabel));
    }

    /**
     * Creates a standardized styled section panel with a theme-adaptive titled border.
     *
     * @param title The section title.
     * @return A styled JPanel.
     */
    private JPanel createSectionPanel(String title) {
        UITheme theme = ((SwingAgiConfig) agi.getConfig()).getTheme();
        JPanel panel = new JPanel();
        panel.setOpaque(false);
        panel.setBorder(BorderFactory.createTitledBorder(
                BorderFactory.createLineBorder(theme.getChromeBorder()),
                title, 0, 0, getFont().deriveFont(Font.BOLD, 12f), theme.getMutedFg()));
        return panel;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Listens for changes to the active model and dynamically refreshes voice and avatar choices.
     * </p>
     *
     * @param evt The property change event.
     */
    @Override
    public void propertyChange(PropertyChangeEvent evt) {
        if ("selectedModel".equals(evt.getPropertyName())) {
            refreshModelCapabilities();
        }
    }
}
