/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.status;

import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.GridLayout;
import java.awt.RenderingHints;
import java.text.NumberFormat;
import java.text.SimpleDateFormat;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.BorderFactory;
import javax.swing.Box;
import javax.swing.BoxLayout;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JToggleButton;
import javax.swing.Timer;
import net.miginfocom.swing.MigLayout;
import lombok.Getter;
import org.apache.commons.lang3.StringUtils;
import org.jdesktop.swingx.JXHyperlink;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.internal.TimeUtils;
import uno.anahata.asi.agi.provider.Response;
import uno.anahata.asi.agi.message.ResponseUsageMetadata;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.status.ApiErrorRecord;
import uno.anahata.asi.agi.status.RawApiJson;
import uno.anahata.asi.agi.status.AgiStatus;
import uno.anahata.asi.agi.status.StatusManager;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.AgiTransferHandler;
import uno.anahata.asi.swing.agi.SwingAgiConfig;
import uno.anahata.asi.swing.components.CodeHyperlink;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.audio.AudioPlaybackPanel;
import uno.anahata.asi.agi.tool.ToolManager;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.icons.ActionIconKey;

/**
 * The primary dashboard for real-time monitoring of an AGI session's health and state.
 * <p>
 * This panel aggregates status indicators, context usage metrics, token 
 * consumption details, and API error logs into a unified observability 
 * interface. It uses a push-and-pull refresh strategy via property change 
 * listeners and a periodic timer to ensure the user always sees the most 
 * accurate representation of the ASI's digital consciousness.
 * </p>
 *
 * @author anahata
 */
@Getter
public class StatusPanel extends JPanel {
    /** Formatter for timestamps in error logs. */
    private static final SimpleDateFormat TIME_FORMAT = new SimpleDateFormat("HH:mm:ss");
    /** Formatter for token counts. */
    private static final NumberFormat NUMBER_FORMAT = NumberFormat.getInstance();

    /** The parent agi panel. */
    private final AgiPanel agiPanel;
    /** The active agi session. */
    private Agi agi;
    /** The agi configuration. */
    private SwingAgiConfig agiConfig;
    /** Timer for periodic UI refreshes. */
    private final Timer refreshTimer;
    /** The last known status, used to detect changes for audio feedback. */
    private AgiStatus lastStatus = null;

    /** Visual indicator for the current status. */
    private StatusIndicator statusIndicator;
    /** Label displaying the status text. */
    private JLabel statusLabel;
    /** Label displaying currently executing tools. */
    private JLabel executingToolsLabel;
    /** Progress bar showing context window usage. */
    private ContextUsageBar contextUsageBar;
    /** Panel for displaying API error and retry details. */
    private JPanel apiErrorsPanel; 
    /** ScrollPane wrapping the API errors panel. */
    private JScrollPane apiErrorsScrollPane; 
    /** Label for detailed token usage information. */
    private JLabel tokenDetailsLabel; 
    /** Hyperlink to view the raw JSON request configuration. */
    private CodeHyperlink rawJsonRequestConfigLink; 
    /** Hyperlink to view the conversation history as JSON. */
    private CodeHyperlink historyJsonLink;
    /** Hyperlink to view the raw JSON response. */
    private CodeHyperlink rawJsonResponseLink; 
    /** Toggle button for sound notifications. */
    private JToggleButton soundToggle;
    /** Panel for managing audio playback feedback. */
    private final AudioPlaybackPanel audioPlaybackPanel; 
    /** Label for displaying prompt blocking reasons. */
    private JLabel blockReasonLabel; 
    
    /** High-density background task monitor. */
    private TaskStatusComponent taskStatusComponent;
    /** Compact LED telemetry strip showing per-context-provider execution status. */
    private ProviderLedStripPanel providerLedStripPanel;

    /** Reactive listener for tool execution status changes to trigger panel refreshes. */
    private EdtPropertyChangeListener executingCallsListener;
    /** Reactive listener for raw API JSON updates. */
    private EdtPropertyChangeListener rawApiJsonListener;
    /** Reactive listener for token usage metadata updates (including Live sessions). */
    private EdtPropertyChangeListener usageMetadataListener;

    /**
     * Constructs a new StatusPanel.
     * 
     * @param agiPanel The parent agi panel.
     */
    public StatusPanel(AgiPanel agiPanel) {
        super(new BorderLayout(10, 2));
        this.agiPanel = agiPanel;
        this.agi = agiPanel.getAgi();
        this.agiConfig = agiPanel.getAgiConfig();
        this.audioPlaybackPanel = new AudioPlaybackPanel(agiPanel);
        
        // Enable File Drop
        setTransferHandler(new AgiTransferHandler(agiPanel));
        
        initComponents();
        
        this.refreshTimer = new Timer(1000, e -> refresh());
        this.executingCallsListener = new EdtPropertyChangeListener(this, agi.getToolManager(), "executingCalls", evt -> refresh());
        this.rawApiJsonListener = new EdtPropertyChangeListener(this, agi, "lastRawApiJson", evt -> refresh());
        this.usageMetadataListener = new EdtPropertyChangeListener(this, agi, "lastUsageMetadata", evt -> refresh());
        new EdtPropertyChangeListener(this, agiConfig, "audioFeedbackEnabled", evt -> soundToggle.setSelected(!agiConfig.isAudioFeedbackEnabled()));
    }

    /** 
     * {@inheritDoc} 
     * <p>
     * Initiates the real-time refresh timer to synchronize UI state with the 
     * background AGI orchestrator.
     * </p>
     */
    @Override
    public void addNotify() {
        super.addNotify();
        refreshTimer.start();
    }

    /** 
     * {@inheritDoc} 
     * <p>
     * Terminates the refresh timer to prevent memory leaks and unnecessary 
     * background processing when the panel is no longer visible.
     * </p>
     */
    @Override
    public void removeNotify() {
        refreshTimer.stop();
        super.removeNotify();
    }

    /**
     * Initializes the UI components and layout.
     */
    private void initComponents() {
        setBorder(BorderFactory.createEmptyBorder(2, 5, 2, 5));

        setLayout(new BoxLayout(this, BoxLayout.Y_AXIS));

        // --- Row 1 (Top) --- 
        JPanel row1Panel = new JPanel(new MigLayout("ins 0, fillx", "[grow, fill]push[pref!]", "[]"));
        row1Panel.setAlignmentX(LEFT_ALIGNMENT);
        row1Panel.setOpaque(false);
        
        JPanel agiStatusPanel = new JPanel(new FlowLayout(FlowLayout.LEFT, 5, 0));
        agiStatusPanel.setOpaque(false);
        statusIndicator = new StatusIndicator();
        statusLabel = new JLabel("Initializing...");
        soundToggle = new JToggleButton(agiConfig.getActionIcon(ActionIconKey.BELL, 20));
        soundToggle.setSelectedIcon(agiConfig.getActionIcon(ActionIconKey.BELL_MUTE, 20));
        getAgiConfig().forceSquare(soundToggle, 20);
        soundToggle.setToolTipText("Toggle Sound Notifications");
        soundToggle.setSelected(!agiConfig.isAudioFeedbackEnabled());
        soundToggle.addActionListener(e -> agiConfig.setAudioFeedbackEnabled(!soundToggle.isSelected()));
        agiStatusPanel.add(soundToggle);
        agiStatusPanel.add(statusIndicator);
        agiStatusPanel.add(statusLabel);
        
        executingToolsLabel = new JLabel();
        executingToolsLabel.setForeground(new Color(128, 0, 128)); // Purple
        executingToolsLabel.setFont(executingToolsLabel.getFont().deriveFont(Font.BOLD));
        agiStatusPanel.add(executingToolsLabel);
        
        row1Panel.add(agiStatusPanel);
 
        contextUsageBar = new ContextUsageBar(agiPanel); 
        row1Panel.add(contextUsageBar, "right");
        
        add(row1Panel);

        // --- Row 1b (Context Provider LED Telemetry Strip) ---
        providerLedStripPanel = new ProviderLedStripPanel(agiPanel);
        providerLedStripPanel.setBorder(BorderFactory.createEmptyBorder(2, 0, 2, 0));
        add(providerLedStripPanel);

        // --- Row 2 (Links & Task Monitor) --- 
        JPanel row2Panel = new JPanel(new MigLayout("ins 0, fillx", "[pref]push[240!, center]push[pref!]", "[]"));
        row2Panel.setAlignmentX(LEFT_ALIGNMENT);
        row2Panel.setOpaque(false);
        row2Panel.setBorder(BorderFactory.createEmptyBorder(2, 0, 2, 0));

        JPanel linksPanel = new JPanel(new FlowLayout(FlowLayout.LEFT, 5, 0));
        linksPanel.setOpaque(false);
        
        rawJsonRequestConfigLink = new CodeHyperlink(agiPanel, "Request", 
                () -> "Raw JSON Request", 
                () -> agi.getLastRawApiJson().map(RawApiJson::requestConfigJson).orElse(""), 
                "json");
        linksPanel.add(rawJsonRequestConfigLink);

        historyJsonLink = new CodeHyperlink(agiPanel, "History",
                () -> "Conversation History JSON",
                () -> agi.getLastRawApiJson().map(RawApiJson::historyJson).orElse(""),
                "json");
        linksPanel.add(historyJsonLink);

        rawJsonResponseLink = new CodeHyperlink(agiPanel, "Response", 
                () -> "Raw JSON Response", 
                () -> agi.getLastRawApiJson().map(RawApiJson::responseJson).orElse(""), 
                "json");
        linksPanel.add(rawJsonResponseLink);

        row2Panel.add(linksPanel, "left");
        
        taskStatusComponent = new TaskStatusComponent(agi);
        row2Panel.add(taskStatusComponent, "center");
        
        row2Panel.add(audioPlaybackPanel, "right");
        
        add(row2Panel);

        // --- Row 3 (Token Details) ---
        JPanel row3Panel = new JPanel(new FlowLayout(FlowLayout.LEFT, 5, 0));
        row3Panel.setAlignmentX(LEFT_ALIGNMENT);
        tokenDetailsLabel = new JLabel();
        row3Panel.add(tokenDetailsLabel);
        add(row3Panel);

        // --- Row 4 (Block Reason) --- 
        JPanel row4Panel = new JPanel();
        row4Panel.setLayout(new BoxLayout(row4Panel, BoxLayout.X_AXIS));
        row4Panel.setAlignmentX(LEFT_ALIGNMENT);
        row4Panel.setBorder(BorderFactory.createEmptyBorder(2, 0, 2, 0));

        blockReasonLabel = new JLabel();
        blockReasonLabel.setForeground(Color.RED.darker());
        row4Panel.add(blockReasonLabel);
        row4Panel.add(Box.createHorizontalGlue());

        add(row4Panel);

        apiErrorsPanel = new JPanel();
        apiErrorsPanel.setAlignmentX(LEFT_ALIGNMENT);
        
        apiErrorsScrollPane = new JScrollPane(apiErrorsPanel);
        apiErrorsScrollPane.setAlignmentX(LEFT_ALIGNMENT);
        apiErrorsScrollPane.setBorder(BorderFactory.createEmptyBorder(5, 0, 0, 0));
        apiErrorsScrollPane.setVisible(false);
        // Capping height to approximately 3 rows (header + errors)
        apiErrorsScrollPane.setMaximumSize(new Dimension(Integer.MAX_VALUE, 85));
        apiErrorsScrollPane.setPreferredSize(new Dimension(200, 85));
        
        add(apiErrorsScrollPane);
    }

    /**
     * Reloads the panel with the state of the current agi session.
     */
    public void reload() {
        this.agi = agiPanel.getAgi();
        this.agiConfig = agiPanel.getAgiConfig();
        this.lastStatus = null;
        
        if (executingCallsListener != null) {
            executingCallsListener.unbind();
        }
        if (rawApiJsonListener != null) {
            rawApiJsonListener.unbind();
        }
        if (usageMetadataListener != null) {
            usageMetadataListener.unbind();
        }
        this.executingCallsListener = new EdtPropertyChangeListener(this, agi.getToolManager(), "executingCalls", evt -> refresh());
        this.rawApiJsonListener = new EdtPropertyChangeListener(this, agi, "lastRawApiJson", evt -> refresh());
        this.usageMetadataListener = new EdtPropertyChangeListener(this, agi, "lastUsageMetadata", evt -> refresh());
        
        contextUsageBar.reload();
        providerLedStripPanel.reload();
        refresh();
    }

    /**
     * Refreshes the UI components with the latest data from the agi session.
     */
        public void refresh() {
        if (agi.isShutdown()) {
            if (refreshTimer.isRunning()) refreshTimer.stop();
            return;
        }

        StatusManager statusManager = agi.getStatusManager();
        AgiStatus currentStatus = statusManager.getCurrentStatus();
        long now = System.currentTimeMillis();
        Color statusColor = agiConfig.getColor(currentStatus);

        if (lastStatus != currentStatus && agiConfig.isAudioFeedbackEnabled()) {
            handleStatusSound(currentStatus);
        }
        this.lastStatus = currentStatus;

        statusIndicator.setColor(statusColor);
        statusLabel.setForeground(statusColor);
        statusLabel.setToolTipText(currentStatus.getDescription());

        String statusText = currentStatus.getDisplayName();

        if (currentStatus == AgiStatus.WAITING_WITH_BACKOFF) {
            long elapsedSinceBackoffStart = now - statusManager.getStatusChangeTime();
            long totalBackoffDuration = statusManager.getCurrentBackoffAmount();
            long remainingBackoff = totalBackoffDuration - elapsedSinceBackoffStart;
            if (remainingBackoff < 0) remainingBackoff = 0;

            statusLabel.setText(String.format("%s... (%s remaining)", statusText, TimeUtils.formatMillisConcise(remainingBackoff)));
        } else if (currentStatus.isActive()) {
            long duration = now - statusManager.getStatusChangeTime();
            statusLabel.setText(String.format("%s... (%s)", statusText, TimeUtils.formatMillisConcise(duration)));
        } else {
            long lastDuration = statusManager.getLastOperationDuration();
            if (lastDuration > 0) {
                statusLabel.setText(String.format("%s (took %s)", currentStatus.getDisplayName(), TimeUtils.formatMillisConcise(lastDuration)));
            } else {
                statusLabel.setText(currentStatus.getDisplayName());
            }
        }

        // Update Executing Tools Label
        ToolManager toolManager = agi.getToolManager();
        List<AbstractToolCall<?, ?>> executingCalls = toolManager.getExecutingCalls();
        if (!executingCalls.isEmpty()) {
            String tools = executingCalls.stream()
                    .map(AbstractToolCall::getToolName)
                    .collect(Collectors.joining(", "));
            executingToolsLabel.setText(" | Executing: " + tools);
            executingToolsLabel.setVisible(true);
        } else {
            executingToolsLabel.setVisible(false);
        }

        contextUsageBar.refresh();

        List<ApiErrorRecord> errors = statusManager.getApiErrors();
        Response<?> lastResponse = agi.getLastResponse().orElse(null);
        RawApiJson lastRawApi = agi.getLastRawApiJson().orElse(null);
        ResponseUsageMetadata usage = agi.getLastUsageMetadata();
        if (usage == null && lastResponse != null) {
            usage = lastResponse.getUsageMetadata();
        }
        boolean isRetrying = !errors.isEmpty() && (currentStatus == AgiStatus.WAITING_WITH_BACKOFF || currentStatus == AgiStatus.API_CALL_IN_PROGRESS);

        rawJsonResponseLink.setVisible(false);
        rawJsonRequestConfigLink.setVisible(false);
        historyJsonLink.setVisible(false);
        blockReasonLabel.setVisible(false);
        tokenDetailsLabel.setVisible(false);

        if (isRetrying) {
            apiErrorsScrollPane.setVisible(true);
            apiErrorsPanel.removeAll();
            apiErrorsPanel.setLayout(new GridLayout(0, 1));

            ApiErrorRecord lastError = errors.get(errors.size() - 1);
            long totalErrorTime = now - lastError.getTimestamp().toEpochMilli();
            String headerText = String.format("Retrying... Total Time: %s | Attempt: %d | Backoff: %s",
                                             TimeUtils.formatMillisConcise(totalErrorTime),
                                             lastError.getRetryAttempt() + 1,
                                              TimeUtils.formatMillisConcise(lastError.getBackoffAmount()));
            apiErrorsPanel.add(new JLabel(headerText));

            for (ApiErrorRecord error : errors) {
                String displayString = StringUtils.abbreviateMiddle(error.getStackTrace(), " ... ", 108) ;
                String apiKeySuffix = StringUtils.right(error.getApiKey(), 4);
                String errorText = String.format("[%s] [..%s] %s",
                                                 TIME_FORMAT.format(error.getTimestamp().toEpochMilli()),
                                                 apiKeySuffix,
                                                 displayString);

                JXHyperlink errorLink = new JXHyperlink();
                errorLink.setText(errorText);
                errorLink.setToolTipText("Click to view full stack trace");
                errorLink.setForeground(Color.RED.darker());
                errorLink.addActionListener(e -> ExceptionDialog.show(this, "API Error", "Exception during API request", error.getStackTrace()));
                apiErrorsPanel.add(errorLink);
            }

        } else if (lastResponse != null || lastRawApi != null || usage != null) {
            apiErrorsScrollPane.setVisible(false);
            apiErrorsPanel.removeAll();
            apiErrorsPanel.setLayout(new FlowLayout(FlowLayout.LEFT, 0, 0));

            if (lastRawApi != null) {
                rawJsonResponseLink.setVisible(lastRawApi.hasResponse());
                rawJsonRequestConfigLink.setVisible(lastRawApi.requestConfigJson() != null && !lastRawApi.requestConfigJson().isEmpty());
                historyJsonLink.setVisible(lastRawApi.historyJson() != null && !lastRawApi.historyJson().isEmpty());
            }

            if (lastResponse != null) {
                lastResponse.getPromptFeedback().ifPresent(blockReason -> {
                    blockReasonLabel.setText("Prompt Blocked: " + blockReason);
                    blockReasonLabel.setVisible(true);
                });
            }

            if (usage != null) {
                tokenDetailsLabel.setVisible(true);
                String total = "Total: " + NUMBER_FORMAT.format(usage.getTotalTokenCount());
                String prompt = formatTokenPart("Prompt", usage.getPromptTokenCount(), usage.getPromptTokensDetails());
                String candidates = formatTokenPart("Candidates", usage.getCandidatesTokenCount(), usage.getCandidatesTokensDetails());
                String cached = formatTokenPart("Cached", usage.getCachedContentTokenCount(), usage.getCacheTokensDetails());
                String thoughts = "Thoughts: " + NUMBER_FORMAT.format(usage.getThoughtsTokenCount());
                String toolPrompt = formatTokenPart("Tools", usage.getToolUsePromptTokenCount(), usage.getToolUsePromptTokensDetails());

                tokenDetailsLabel.setText(String.join(" | ", total, prompt, candidates, cached, thoughts, toolPrompt));
            } else {
                tokenDetailsLabel.setVisible(false);
                tokenDetailsLabel.setText("");
            }

        } else {
            apiErrorsScrollPane.setVisible(false);
        }

        revalidate();
        repaint();
    }
    
    /**
     * Formats a token counter segment with optional per-modality breakdown when non-text or multiple
     * modalities are present.
     *
     * @param label The metric label (e.g. {@code Prompt}, {@code Tools}).
     * @param total The aggregate token count.
     * @param modalityDetails Optional modality breakdown map.
     * @return Formatted display string.
     */
    private static String formatTokenPart(String label, int total, Map<String, Integer> modalityDetails) {
        String base = label + ": " + NUMBER_FORMAT.format(total);
        if (modalityDetails == null || modalityDetails.isEmpty()) {
            return base;
        }
        boolean hasNonText = modalityDetails.entrySet().stream()
                .anyMatch(e -> e.getValue() > 0 && !"TEXT".equals(e.getKey()));
        if (!hasNonText && modalityDetails.size() <= 1) {
            return base;
        }
        String details = modalityDetails.entrySet().stream()
                .filter(e -> e.getValue() > 0)
                .map(e -> e.getKey() + ": " + NUMBER_FORMAT.format(e.getValue()))
                .collect(Collectors.joining(", "));
        return details.isEmpty() ? base : base + " (" + details + ")";
    }

    /**
     * Plays a sound notification based on the new status.
     * 
     * @param newStatus The new status.
     */
    private void handleStatusSound(AgiStatus newStatus) {
        String soundFileName = newStatus.name().toLowerCase() + ".wav";
        audioPlaybackPanel.playSound(soundFileName);
    }
    
    /**
     * A simple component that paints a colored circle to indicate status.
     */
    private static class StatusIndicator extends JComponent {
        /** The color of the indicator. */
        private Color color = Color.GRAY;

        /**
         * Constructs a new StatusIndicator.
         */
        public StatusIndicator() {
            setPreferredSize(new Dimension(16, 16));
        }

        /**
         * Sets the color of the indicator and triggers a repaint.
         * @param color The new color.
         */
        public void setColor(Color color) {
            this.color = color;
            repaint();
        }

        /** 
         * {@inheritDoc} 
         * <p>
         * Renders a circular status pip with anti-aliasing to provide a 
         * smooth, high-salience visual cue of the current session state.
         * </p>
         */
        @Override
        protected void paintComponent(Graphics g) {
            super.paintComponent(g);
            Graphics2D g2d = (Graphics2D) g.create();
            g2d.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
            g2d.setColor(color);
            g2d.fillOval(2, 2, getWidth() - 4, getHeight() - 4);
            g2d.dispose();
        }
    }
}
