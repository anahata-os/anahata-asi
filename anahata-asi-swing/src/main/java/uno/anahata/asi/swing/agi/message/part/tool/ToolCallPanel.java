/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.message.part.tool;

import uno.anahata.asi.swing.agi.message.part.tool.param.ParameterRenderer;
import uno.anahata.asi.swing.agi.message.part.tool.param.ParameterRendererFactory;
import uno.anahata.asi.swing.agi.message.part.AbstractPartPanel;
import uno.anahata.asi.agi.live.LiveResponseScheduling;
import uno.anahata.asi.swing.components.DisplayableListCellRenderer;
import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Component;
import java.awt.Cursor;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.event.ActionListener;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.beans.PropertyChangeEvent;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;

import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JProgressBar;
import javax.swing.JTabbedPane;
import javax.swing.JTextField;
import org.fife.ui.rsyntaxtextarea.RSyntaxTextArea;
import org.fife.ui.rsyntaxtextarea.SyntaxConstants;
import org.fife.ui.rtextarea.RTextScrollPane;
import lombok.NonNull;
import net.miginfocom.swing.MigLayout;
import org.jdesktop.swingx.JXTitledPanel;
import org.jdesktop.swingx.prompt.PromptSupport;
import uno.anahata.asi.internal.JacksonUtils;
import uno.anahata.asi.internal.TextUtils;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.tool.spi.AbstractToolCall;
import uno.anahata.asi.agi.tool.spi.AbstractToolParameter;
import uno.anahata.asi.agi.tool.spi.AbstractToolResponse;
import uno.anahata.asi.agi.tool.ToolExecutionStatus;
import uno.anahata.asi.agi.tool.ToolPermission;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig;
import uno.anahata.asi.swing.agi.SwingAgiConfig.UITheme;
import uno.anahata.asi.swing.components.AdjustingTabPane;
import uno.anahata.asi.swing.components.CodeHyperlink;
import uno.anahata.asi.swing.components.WrapLayout;
import uno.anahata.asi.swing.icons.ActionIconKey;
import uno.anahata.asi.swing.internal.AnyChangeDocumentListener;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;
import uno.anahata.asi.swing.internal.SwingUtils;

/**
 * A specialized panel for rendering an {@link AbstractToolCall} and its associated
 * {@link AbstractToolResponse} within a model message. 
 * <p>
 * It provides a vertical layout where arguments are presented in tabs, followed 
 * by an expandable response area. 
 * </p>
 * <p>
 * <b>Layout Integrity:</b> It automatically adjusts tabbed pane heights to 
 * accommodate host-assembled frames (NetBeans/RSyntax), preventing redundant 
 * scrollbars.
 * </p>
 * 
 * @author anahata
 */
public class ToolCallPanel extends AbstractPartPanel<AbstractToolCall<?, ?>> {

    /** Container for the arguments tabbed pane. */
    private JPanel argsContainer;
    /** Tabbed pane displaying individual parameter renderers. */
    private JTabbedPane argsTabbedPane;
    /** Cache of renderers for arguments to support incremental updates and editing. */
    private final Map<String, ParameterRenderer<?>> argRenderers = new HashMap<>();
    
    /** Titled panel containing the tool execution results. */
    private JXTitledPanel responseTitledPanel;
    /** Tabbed pane for Output, Logs, Errors, and Attachments. */
    private JTabbedPane resultsTabbedPane;
    /** Scroll pane for the raw text output. */
    private RTextScrollPane outputScrollPane;
    /** Scroll pane for the execution error log. */
    private RTextScrollPane errorScrollPane;
    /** Scroll pane for the execution logs. */
    private RTextScrollPane logsScrollPane;
    
    /** Text area for the primary tool output. */
    private RSyntaxTextArea outputArea;
    /** Text area for the tool error stream. */
    private RSyntaxTextArea errorArea;
    /** Text area for the tool's diagnostic logs. */
    private RSyntaxTextArea logsArea;
    /** Panel for displaying binary attachments. */
    private ToolResponseAttachmentsPanel attachmentsPanel;
    
    /** Field for providing feedback back to the model. */
    private JTextField feedbackField;
    /** Hyperlink for inspecting the raw JSON response. */
    private CodeHyperlink jsonLink;
    
    /** Control for tool execution permission. */
    private JComboBox<ToolPermission> permissionCombo;
    /** Control for viewing/overriding tool execution status. */
    private JComboBox<ToolExecutionStatus> statusCombo;
    /** Control for Live response scheduling strategy (When Idle, Interrupt, Silent). */
    private JComboBox<LiveResponseScheduling> schedulingCombo;
    /** Panel hosting Live response scheduling controls, visible only during active Live sessions. */
    private JPanel schedulingPanel;
    /** Button to execute or stop the tool. */
    private JButton runButton;
    /** Button to decline the tool call. */
    private JButton declineButton;
    /** Button to revert the response to a pending/declined state. */
    private JButton revertButton;
    /** Progress bar visible during execution. */
    private JProgressBar toolProgressBar;
    /** Flag to suppress action listener events during programmatic UI updates. */
    private boolean updatingControls = false;

    /**
     * Last output text materialized into {@link #outputArea}, preventing
     * redundant {@code setText} re-tokenization on the EDT.
     */
    private String renderedOutput;
    /**
     * Last log text materialized into {@link #logsArea}, preventing redundant
     * {@code setText} re-tokenization on the EDT.
     */
    private String renderedLogs;
    /**
     * Last error text materialized into {@link #errorArea}, preventing
     * redundant {@code setText} re-tokenization on the EDT.
     */
    private String renderedError;
    /**
     * Indicates whether {@link #attachmentsPanel} needs re-rendering when the
     * Attachments tab becomes visible.
     */
    private boolean attachmentsDirty = false;

    /**
     * Constructs a new ToolCallPanel.
     *
     * @param agiPanel The parent panel.
     * @param part The tool call part.
     */
    public ToolCallPanel(@NonNull AgiPanel agiPanel, @NonNull AbstractToolCall<?, ?> part) {
        super(agiPanel, part);
        // Listen to both the call and its response for state changes
        new EdtPropertyChangeListener(this, part, null, this::handlePropertyChange);
        new EdtPropertyChangeListener(this, part.getResponse(), null, this::handlePropertyChange);
        new EdtPropertyChangeListener(this, part.getTool(), "permission", evt -> {
            if (permissionCombo == null) {
                return;
            }
            ToolPermission tp = (ToolPermission) evt.getNewValue();
            updatingControls = true;
            try {
                permissionCombo.setSelectedItem(tp);
                permissionCombo.setForeground(SwingAgiConfig.getColor(tp));
            } finally {
                updatingControls = false;
            }
        });
    }

    /**
     * Handles property change events from the tool call or response. It avoids
     * full re-renders for purely metadata changes like token counts.
     *
     * @param evt The property change event.
     */
    private void handlePropertyChange(PropertyChangeEvent evt) {
        String prop = evt.getPropertyName();
        if ("tokenCount".equals(prop)) {
            updateHeaderInfoText();
        } else if ("expanded".equals(prop) && evt.getSource() == getPart().getResponse()) {
            if (resultsTabbedPane != null) {
                AbstractToolResponse<?> response = getPart().getResponse();
                boolean expanded = response.isExpanded();
                resultsTabbedPane.setVisible(expanded);
                if (expanded) {
                    materializeSelectedResultTab();
                }
                revalidate();
                repaint();
            }
        } else {
            render();
        }
    }

    /**
     * {@inheritDoc}
     * <p>Implementation details: Orchestrates the update of arguments, results, and bottom controls.</p>
     */
    @Override
    protected void renderContent() {
        if (argsContainer == null) {
            initComponents();
        }
        
        AbstractToolCall<?, ?> call = getPart();
        AbstractToolResponse<?> response = call.getResponse();

        // 1. Update Arguments
        renderArguments(call, response);

        // 2. Update Results/Logs/Errors
        renderResults(response);

        // 3. Update Controls (Bottom Bar)
        updateControls(call, response);
    }

    /**
     * Performs initial UI component assembly and sets up layout constraints.
     */
    private void initComponents() {
        getCentralContainer().setLayout(new MigLayout("fillx, insets 0", "[grow]", "[]0[]0[]"));

        // --- Arguments Panel (Top) ---
        argsContainer = new JPanel(new BorderLayout());
        argsContainer.setOpaque(false);
        getCentralContainer().add(argsContainer, "hidemode 3, push, growx, wmin 0, wrap");

        // --- Tool Call Raw JSON Link (between args and response) ---
        CodeHyperlink toolCallJsonLink = new CodeHyperlink("Tool Call Json",
                () -> "Tool Call Invocation: " + getPart().getToolName(),
                () -> {
                    String raw = getPart().getRawCallJson();
                    return raw != null && !raw.isBlank() ? raw : JacksonUtils.prettyPrint(getPart().getEffectiveArgs());
                },
                "json");
        JPanel toolCallJsonRow = new JPanel(new FlowLayout(FlowLayout.RIGHT, 4, 0));
        toolCallJsonRow.setOpaque(false);
        toolCallJsonRow.add(toolCallJsonLink);
        getCentralContainer().add(toolCallJsonRow, "hidemode 3, growx, wrap");

        // --- Response Panel (Middle) ---
        resultsTabbedPane = new AdjustingTabPane(150);
        resultsTabbedPane.addChangeListener(e -> materializeSelectedResultTab());

        UITheme theme = agiConfig.getTheme();
        MouseAdapter collapseOnDoubleClick = new MouseAdapter() {
            @Override
            public void mouseClicked(MouseEvent e) {
                if (e.getClickCount() == 2) {
                    getPart().getResponse().setExpanded(false);
                }
            }
        };

        outputArea = createTextArea(theme.getToolOutputFg(), theme.getToolOutputBg());
        outputArea.setToolTipText("Double-click to collapse response panel");
        outputArea.addMouseListener(collapseOnDoubleClick);

        errorArea = createTextArea(theme.getToolErrorFg(), theme.getToolErrorBg());
        errorArea.setToolTipText("Double-click to collapse response panel");
        errorArea.addMouseListener(collapseOnDoubleClick);

        logsArea = createTextArea(theme.getToolLogsFg(), theme.getToolLogsBg());
        logsArea.setToolTipText("Double-click to collapse response panel");
        logsArea.addMouseListener(collapseOnDoubleClick);
        attachmentsPanel = new ToolResponseAttachmentsPanel(agiPanel);

        outputScrollPane = new RTextScrollPane(outputArea);
        outputScrollPane.setLineNumbersEnabled(true);
        outputScrollPane.addMouseWheelListener(e -> SwingUtils.redispatchMouseWheelEvent(outputScrollPane, e));

        errorScrollPane = new RTextScrollPane(errorArea);
        errorScrollPane.setLineNumbersEnabled(true);
        errorScrollPane.addMouseWheelListener(e -> SwingUtils.redispatchMouseWheelEvent(errorScrollPane, e));

        logsScrollPane = new RTextScrollPane(logsArea);
        logsScrollPane.setLineNumbersEnabled(true);
        logsScrollPane.addMouseWheelListener(e -> SwingUtils.redispatchMouseWheelEvent(logsScrollPane, e));

        responseTitledPanel = new JXTitledPanel("Response");
        responseTitledPanel.setTitleFont(new Font("SansSerif", Font.BOLD, 11));
        responseTitledPanel.setTitleForeground(theme.getMutedFg());
        responseTitledPanel.setContentContainer(resultsTabbedPane);
        responseTitledPanel.setOpaque(false);
        responseTitledPanel.setBorder(BorderFactory.createMatteBorder(1, 0, 0, 0, theme.getChromeBorder()));

        // Add expand/collapse logic and tooltip to the response titled panel header
        if (responseTitledPanel.getComponentCount() > 0) {
            Component header = responseTitledPanel.getComponent(0);
            header.setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR));
            if (header instanceof JComponent jc) {
                jc.setToolTipText("Click to collapse / expand response");
            }
            header.addMouseListener(new MouseAdapter() {
                @Override
                public void mouseClicked(MouseEvent e) {
                    AbstractToolResponse<?> resp = getPart().getResponse();
                    resp.setExpanded(!resp.isExpanded());
                }
            });
        }

        getCentralContainer().add(responseTitledPanel, "hidemode 3, growx, wrap");

        // --- Bottom Control Bar ---
        JPanel controlBar = new JPanel(new BorderLayout(0, 4));
        controlBar.setOpaque(false);
        controlBar.setBorder(BorderFactory.createCompoundBorder(
                BorderFactory.createMatteBorder(1, 0, 0, 0, theme.getChromeBorder()),
                BorderFactory.createEmptyBorder(6, 4, 4, 4)
        ));

        // 1. Full-width feedback field at the top
        feedbackField = new JTextField();
        PromptSupport.setPrompt("Your comments to the model regarding this tool call", feedbackField);
        PromptSupport.setFocusBehavior(PromptSupport.FocusBehavior.HIDE_PROMPT, feedbackField);
        feedbackField.getDocument().addDocumentListener(new AnyChangeDocumentListener(() -> {
            getPart().getResponse().setUserFeedback(feedbackField.getText());
        }));
        controlBar.add(feedbackField, BorderLayout.NORTH);

        // 2. Center panel with two distinct wrapping rows
        JPanel centerPanel = new JPanel(new MigLayout("fillx, insets 0", "[grow, fill]", "[]2[]"));
        centerPanel.setOpaque(false);

        // Row A: Permission, Status, Json (Left-aligned WrapLayout)
        JPanel controlsRow = new JPanel(new WrapLayout(FlowLayout.LEFT, 8, 4));
        controlsRow.setOpaque(false);

        // Permission combo
        permissionCombo = new JComboBox<>(new ToolPermission[]{
            ToolPermission.PROMPT, ToolPermission.APPROVE_ALWAYS, ToolPermission.DENY
        });
        permissionCombo.setRenderer(new ToolPermissionRenderer());
        permissionCombo.addActionListener(e -> {
            if (updatingControls) {
                return;
            }
            ToolPermission tp = (ToolPermission) permissionCombo.getSelectedItem();
            getPart().getTool().setPermission(tp);
            permissionCombo.setForeground(SwingAgiConfig.getColor(tp));
        });

        JPanel permPanel = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 0));
        permPanel.setOpaque(false);
        permPanel.add(new JLabel("Permission:"));
        permPanel.add(permissionCombo);
        controlsRow.add(permPanel);

        // Status combo and progress bar
        statusCombo = new JComboBox<>(ToolExecutionStatus.values());
        statusCombo.setRenderer(new ToolExecutionStatusRenderer());
        statusCombo.addActionListener(e -> {
            if (updatingControls) {
                return;
            }
            ToolExecutionStatus status = (ToolExecutionStatus) statusCombo.getSelectedItem();
            getPart().getResponse().setStatus(status);
            statusCombo.setForeground(SwingAgiConfig.getColor(status));
        });

        toolProgressBar = new JProgressBar();
        toolProgressBar.setIndeterminate(true);
        toolProgressBar.setPreferredSize(new Dimension(100, 16));
        toolProgressBar.setVisible(false);

        JPanel statusPanel = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 0));
        statusPanel.setOpaque(false);
        statusPanel.add(new JLabel("Status:"));
        statusPanel.add(statusCombo);
        statusPanel.add(toolProgressBar);
        controlsRow.add(statusPanel);

        // Live Response Scheduling combo (When Idle, Interrupt, Silent)
        schedulingCombo = new JComboBox<>(LiveResponseScheduling.values());
        schedulingCombo.setRenderer(new DisplayableListCellRenderer());
        schedulingCombo.setToolTipText("Live model response scheduling strategy (When Idle, Interrupt, Silent)");
        schedulingCombo.addActionListener(e -> {
            if (updatingControls) {
                return;
            }
            LiveResponseScheduling sched = (LiveResponseScheduling) schedulingCombo.getSelectedItem();
            getPart().getResponse().setScheduling(sched);
        });

        schedulingPanel = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 0));
        schedulingPanel.setOpaque(false);
        schedulingPanel.add(new JLabel("Scheduling:"));
        schedulingPanel.add(schedulingCombo);
        schedulingPanel.setVisible(false);
        controlsRow.add(schedulingPanel);

        // Tool Response Json Link
        jsonLink = new CodeHyperlink("Tool Response Json",
                () -> "Tool Response: " + getPart().getToolName(),
                () -> JacksonUtils.prettyPrint(getPart().getResponse()),
                "json");
        controlsRow.add(jsonLink);

        centerPanel.add(controlsRow, "growx, wrap");

        // Row B: Action Buttons (Right-aligned WrapLayout)
        JPanel buttonsRow = new JPanel(new WrapLayout(FlowLayout.RIGHT, 8, 4));
        buttonsRow.setOpaque(false);

        declineButton = new JButton("Decline", agiConfig.getActionIcon(ActionIconKey.CANCEL, 16));
        declineButton.setToolTipText("Set status to DECLINED and collapses the tool call");
        declineButton.addActionListener(e -> {
            getPart().getResponse().decline();
            getPart().setExpanded(false);
        });
        buttonsRow.add(declineButton);

        revertButton = new JButton("Clear response", agiConfig.getActionIcon(ActionIconKey.DELETE, 16));
        revertButton.setToolTipText("Clear execution results, erros and logs and sets the status to DECLINED");
        revertButton.addActionListener(e -> getPart().getResponse().decline());
        buttonsRow.add(revertButton);

        runButton = new JButton("Run", agiConfig.getActionIcon(ActionIconKey.SEND, 16));
        buttonsRow.add(runButton);

        centerPanel.add(buttonsRow, "growx");

        controlBar.add(centerPanel, BorderLayout.CENTER);

        getCentralContainer().add(controlBar, "growx");
    }

    /**
     * Renders the parameter arguments using the appropriate renderers.
     * @param call The tool call execution context.
     * @param response The tool response context.
     */
    private void renderArguments(AbstractToolCall<?, ?> call, AbstractToolResponse<?> response) {
        Map<String, Object> effectiveArgs = call.getEffectiveArgs();
        AbstractTool<?, ?> tool = call.getTool();
        List<AbstractToolParameter<?>> parameters = (List) tool.getParameters();

        if (argsTabbedPane == null) {
            argsTabbedPane = new AdjustingTabPane(150);
            argsContainer.removeAll();
            argsContainer.add(argsTabbedPane, BorderLayout.CENTER);
        }

        // 1. Update/Create Renderers for all parameters
        for (AbstractToolParameter<?> param : parameters) {
            String paramName = param.getName();
            Object value = effectiveArgs.get(paramName);
            
            ParameterRenderer renderer = argRenderers.get(paramName);

            if (renderer == null) {
                String rendererId = param.getRendererId();
                renderer = ParameterRendererFactory.create(agiPanel, call, paramName, value, rendererId);
                argRenderers.put(paramName, renderer);
                renderer.render();
            } else {
                // Update existing
                renderer.updateContent(value);
                renderer.render();
            }

            // 2. Sync Tab
            JComponent comp = renderer.getComponent();
            int tabIndex = argsTabbedPane.indexOfComponent(comp);
            if (tabIndex == -1) {
                argsTabbedPane.addTab(paramName, comp);
                tabIndex = argsTabbedPane.indexOfComponent(comp);
            }
            
            // Visual feedback for modified arguments
            if (call.getModifiedArgs().containsKey(paramName)) {
                argsTabbedPane.setForegroundAt(tabIndex, agiConfig.getTheme().getLinkFg());
                argsTabbedPane.setTitleAt(tabIndex, paramName + "*");
            } else if (value == null) {
                argsTabbedPane.setForegroundAt(tabIndex, agiConfig.getTheme().getMutedFg());
                argsTabbedPane.setTitleAt(tabIndex, paramName);
            } else {
                argsTabbedPane.setForegroundAt(tabIndex, null);
                argsTabbedPane.setTitleAt(tabIndex, paramName);
            }
        }
        
        argsContainer.setVisible(!parameters.isEmpty());
    }

    /**
     * Renders the execution results (output, logs, errors, attachments).
     *
     * @param response The tool response context.
     */
    private void renderResults(AbstractToolResponse<?> response) {
        // 1. Cheap O(1) presence checks without pushing massive strings into RSyntaxTextArea
        Object rawResult = response.getResult();
        boolean hasOutput = rawResult != null && !(rawResult instanceof String s && s.isEmpty());
        boolean hasAttachments = !response.getAttachments().isEmpty();
        boolean hasLogs = !response.getLogs().isEmpty();
        boolean hasError = response.getErrors() != null && !response.getErrors().isEmpty();

        if (!hasOutput && renderedOutput != null && !renderedOutput.isEmpty()) {
            outputArea.setText("");
            renderedOutput = "";
        }
        if (!hasLogs && renderedLogs != null && !renderedLogs.isEmpty()) {
            logsArea.setText("");
            renderedLogs = "";
        }
        if (!hasError && renderedError != null && !renderedError.isEmpty()) {
            errorArea.setText("");
            renderedError = "";
        }
        attachmentsDirty = hasAttachments;

        // 2. Sync Tabs (Order: Output, Attachments, Logs, Error)
        syncTab(outputScrollPane, "Output", hasOutput, 0);
        syncTab(attachmentsPanel, "Attachments", hasAttachments, 1);
        syncTab(logsScrollPane, "Logs", hasLogs, 2);
        syncTab(errorScrollPane, "Error", hasError, 3);

        // 3. Dynamic Visibility
        boolean hasResults = resultsTabbedPane.getTabCount() > 0 || response.getStatus() != ToolExecutionStatus.PENDING;
        responseTitledPanel.setVisible(hasResults);
        resultsTabbedPane.setVisible(response.isExpanded());

        if (hasResults) {
            if (response.getStatus() == ToolExecutionStatus.FAILED && hasError) {
                resultsTabbedPane.setSelectedComponent(errorScrollPane);
            } else if (response.getStatus() == ToolExecutionStatus.EXECUTED) {
                if (hasAttachments) {
                    resultsTabbedPane.setSelectedComponent(attachmentsPanel);
                } else if (hasOutput) {
                    resultsTabbedPane.setSelectedComponent(outputScrollPane);
                } else if (hasLogs) {
                    resultsTabbedPane.setSelectedComponent(logsScrollPane);
                }
            }

            if (resultsTabbedPane.getSelectedIndex() == -1 && resultsTabbedPane.getTabCount() > 0) {
                resultsTabbedPane.setSelectedIndex(0);
            }

            if (response.isExpanded()) {
                materializeSelectedResultTab();
            }
        }
    }

    /**
     * Lazily populates only the currently selected result tab (Output, Logs,
     * Error, or Attachments) when the response panel is expanded, avoiding EDT
     * stalls on huge (e.g. 250K-token) tool outputs while collapsed or
     * unselected.
     */
    private void materializeSelectedResultTab() {
        if (resultsTabbedPane == null) {
            return;
        }
        AbstractToolResponse<?> response = getPart().getResponse();
        if (!response.isExpanded()) {
            return;
        }
        Component selected = resultsTabbedPane.getSelectedComponent();
        if (selected == outputScrollPane) {
            String output = response.getResult() != null ? response.getResult().toString() : "";
            if (!output.equals(renderedOutput)) {
                outputArea.setText(output);
                outputArea.setCaretPosition(0);
                renderedOutput = output;
            }
        } else if (selected == logsScrollPane) {
            StringBuilder logsBuilder = new StringBuilder();
            for (String logEntry : new ArrayList<>(response.getLogs())) {
                logsBuilder.append("• ").append(logEntry).append("\n");
            }
            String logs = logsBuilder.toString();
            if (!logs.equals(renderedLogs)) {
                logsArea.setText(logs);
                logsArea.setCaretPosition(0);
                renderedLogs = logs;
            }
        } else if (selected == errorScrollPane) {
            String error = response.getErrors() != null ? response.getErrors() : "";
            if (!error.equals(renderedError)) {
                errorArea.setText(error);
                errorArea.setCaretPosition(0);
                renderedError = error;
            }
        } else if (selected == attachmentsPanel && attachmentsDirty) {
            attachmentsPanel.render(response);
            attachmentsDirty = false;
        }
    }

    /**
     * Synchronizes a tab's presence and position within the resultsTabbedPane.
     * @param rank The ordering rank of the tab.
     * @param visible True to ensure the tab is visible, false to hide it.
     * @param title The text title of the tab.
     * @param comp The tab component to synchronize.
     */
    private void syncTab(Component comp, String title, boolean visible, int rank) {
        int currentIndex = resultsTabbedPane.indexOfComponent(comp);
        if (visible) {
            if (currentIndex == -1) {
                // Calculate insertion index based on rank of existing tabs
                int insertAt = 0;
                for (int i = 0; i < resultsTabbedPane.getTabCount(); i++) {
                    Component existing = resultsTabbedPane.getComponentAt(i);
                    int existingRank = getRank(existing);
                    if (rank > existingRank) {
                        insertAt = i + 1;
                    } else {
                        break;
                    }
                }
                resultsTabbedPane.insertTab(title, null, comp, null, insertAt);
            }
        } else {
            if (currentIndex != -1) {
                resultsTabbedPane.removeTabAt(currentIndex);
            }
        }
    }

    /**
     * Returns the sort rank for result tabs.
     * @param comp The tab component.
     * @return The sort rank.
     */
    private int getRank(Component comp) {
        if (comp == outputScrollPane) return 0;
        if (comp == attachmentsPanel) return 1;
        if (comp == logsScrollPane) return 2;
        if (comp == errorScrollPane) return 3;
        return 99;
    }

    /**
     * Updates the status and action buttons based on tool execution state.
     * @param response The tool response context.
     * @param call The tool call context.
     */
    private void updateControls(AbstractToolCall<?, ?> call, AbstractToolResponse<?> response) {
        updatingControls = true;
        try {
            ToolPermission tp = call.getTool().getPermission();
            permissionCombo.setSelectedItem(tp);
            permissionCombo.setForeground(SwingAgiConfig.getColor(tp));
            statusCombo.setSelectedItem(response.getStatus());
            statusCombo.setForeground(SwingAgiConfig.getColor(response.getStatus()));
            
            boolean isLive = call.getAgi() != null && call.getAgi().getActiveLiveSession().isPresent();
            if (schedulingPanel != null) {
                schedulingPanel.setVisible(isLive);
                if (isLive && response.getScheduling() != null) {
                    schedulingCombo.setSelectedItem(response.getScheduling());
                }
            }
            
            if (!feedbackField.getText().equals(response.getUserFeedback())) {
                feedbackField.setText(response.getUserFeedback());
            }
        } finally {
            updatingControls = false;
        }
        
        // Remove all action listeners before adding new ones
        for (ActionListener al : runButton.getActionListeners()) {
            runButton.removeActionListener(al);
        }

        toolProgressBar.setVisible(response.getStatus() == ToolExecutionStatus.EXECUTING);
        declineButton.setVisible(response.getStatus() == ToolExecutionStatus.PENDING);

        if (response.getStatus() == ToolExecutionStatus.EXECUTING) {
            runButton.setText("Stop");
            runButton.setIcon(agiConfig.getActionIcon(ActionIconKey.STOP, 16));
            runButton.addActionListener(e -> response.stop());
            runButton.setEnabled(true);
            revertButton.setVisible(false);
        } else if (response.getStatus() == ToolExecutionStatus.EXECUTED) {
            runButton.setText("Run Again");
            runButton.setIcon(agiConfig.getActionIcon(ActionIconKey.SEND, 16));
            runButton.addActionListener(e -> executeTool());
            runButton.setEnabled(true);
            revertButton.setVisible(true);
        } else if (response.getStatus() == ToolExecutionStatus.PENDING || response.getStatus() == ToolExecutionStatus.DECLINED) {
            runButton.setText("Run");
            runButton.setIcon(agiConfig.getActionIcon(ActionIconKey.SEND, 16));
            runButton.addActionListener(e -> executeTool());
            runButton.setEnabled(true);
            revertButton.setVisible(false);
        } else if (response.getStatus() == ToolExecutionStatus.FAILED) {
            runButton.setText("Retry");
            runButton.setIcon(agiConfig.getActionIcon(ActionIconKey.SEND, 16));
            runButton.addActionListener(e -> executeTool());
            runButton.setEnabled(true);
            revertButton.setVisible(true);
        } else {
            runButton.setText("Executed");
            runButton.setIcon(agiConfig.getActionIcon(ActionIconKey.SEND, 16));
            runButton.setEnabled(false);
            revertButton.setVisible(false);
        }
    }

    /**
     * Helper to create a styled RSyntaxTextArea for tool results.
     * 
     * @param fg The foreground color.
     * @param bg The background color (may be null for transparent).
     * @return A styled RSyntaxTextArea.
     */
    private RSyntaxTextArea createTextArea(Color fg, Color bg) {
        RSyntaxTextArea area = new RSyntaxTextArea();
        area.setEditable(false);
        area.setLineWrap(false);
        area.setTabSize(4);
        area.setAntiAliasingEnabled(true);
        area.setCodeFoldingEnabled(false);
        area.setHighlightCurrentLine(false);
        area.setDragEnabled(false);
        area.setUseFocusableTips(false);
        area.setSyntaxEditingStyle(SyntaxConstants.SYNTAX_STYLE_NONE);
        area.setForeground(fg);
        if (bg != null) {
            area.setBackground(bg);
            area.setOpaque(true);
        } else {
            area.setOpaque(false);
        }
        area.setFont(agiConfig.getTheme().getMonoFont());
        return area;
    }

    /**
     * Executes the tool associated with this panel on a background thread using 
     * the Agi's dedicated executor.
     */
    private void executeTool() {
        new SwingTask<Void>(agiPanel, "Executing " + getPart().getToolName(), () -> {
            getPart().getResponse().execute();
            return null;
        }, done -> {
            if (getPart().getResponse().getStatus() == ToolExecutionStatus.EXECUTED) {
                getPart().setExpanded(false);
            }
        }).start();
    }

    /** 
     * {@inheritDoc} 
     * <p>Implementation details: Updates the header with a Java-like tool signature 
     * and execution status metadata.</p>
     */
    @Override
    protected void updateHeaderInfoText() {
        AbstractToolCall<?, ?> call = getPart();
        AbstractToolResponse<?> response = call.getResponse();
        Map<String, Object> effectiveArgs = call.getEffectiveArgs();
        
        StringBuilder sb = new StringBuilder("<html>");
        
        // Java-like signature: toolName(val1, val2, null, val4)
        sb.append("<font color='#444444'><b>").append(call.getToolName()).append("</b></font>(");
        
        String argsStr = call.getTool().getParameters().stream()
                .map(p -> {
                    Object val = effectiveArgs.get(p.getName());
                    String valStr = TextUtils.formatValue(val);
                    if (call.getModifiedArgs().containsKey(p.getName())) {
                        return "<font color='blue'>" + valStr + "</font>";
                    }
                    return valStr;
                })
                .collect(Collectors.joining(", "));
        
        sb.append(TextUtils.formatValue(argsStr)).append(")");
        
        String statusText = response.getStatus() != null ? response.getStatus().name() : "";
        String color = SwingUtils.toHtmlColor(SwingAgiConfig.getColor(response.getStatus()));
        
        sb.append(" <font color='").append(color).append("'>[").append(statusText).append("]</font>");

        Long executionTime = response.getExecutionTimeMillis();
        if (executionTime != null && executionTime > 0) {
            sb.append(" (").append(executionTime).append(" ms)");
        }
        
        sb.append(String.format(" <font color='#888888'><b>[%,d]</b></font>", call.getTokenCount()));
        
        sb.append("</html>");
        
        setTitle(sb.toString());
    }
}
