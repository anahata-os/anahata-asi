/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.context;

import java.awt.BorderLayout;
import java.awt.CardLayout;
import java.awt.Component;
import java.awt.FlowLayout;
import java.awt.Font;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import javax.swing.BorderFactory;
import javax.swing.Box;
import javax.swing.BoxLayout;
import javax.swing.JButton;
import javax.swing.JMenuItem;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JScrollPane;
import javax.swing.JSplitPane;
import javax.swing.JTextField;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.event.TreeSelectionEvent;
import javax.swing.table.TableColumn;
import javax.swing.tree.TreePath;
import lombok.NonNull;
import lombok.extern.slf4j.Slf4j;
import org.jdesktop.swingx.JXTreeTable;
import org.jdesktop.swingx.decorator.AbstractHighlighter;
import org.jdesktop.swingx.decorator.ComponentAdapter;
import org.jdesktop.swingx.table.TableColumnExt;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.status.AgiStatus;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig;
import uno.anahata.asi.swing.agi.message.AbstractMessagePanel;
import uno.anahata.asi.swing.agi.message.MessagePanelFactory;
import uno.anahata.asi.swing.agi.message.part.AbstractPartPanel;
import uno.anahata.asi.swing.agi.message.part.PartPanelFactory;
import uno.anahata.asi.swing.agi.resources.ResourceNode;
import uno.anahata.asi.swing.agi.resources.ResourcePanel;
import uno.anahata.asi.swing.agi.resources.ResourceManagerPanel;
import uno.anahata.asi.swing.agi.resources.ResourceUI;
import uno.anahata.asi.swing.agi.resources.ResourceUiRegistry;
import uno.anahata.asi.swing.agi.resources.ResourcesNode;
import uno.anahata.asi.swing.components.ScrollablePanel;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.icons.ActionIconKey;

/**
 * A panel dedicated to displaying and managing the available AI context
 * (history, tools, providers, and resources) using a hierarchical JXTreeTable.
 * <p>
 * This panel provides a JNDI-style view of the entire AI context. It uses a
 * split-pane layout with a tree table on the left and a detail area on the
 * right that switches panels based on the selected node type.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ContextPanel extends JPanel {

    /**
     * The parent agi panel.
     */
    private final AgiPanel agiPanel;
    /**
     * The active agi session.
     */
    private Agi agi;
    /**
     * The tree table component for the context hierarchy.
     */
    private final JXTreeTable treeTable;
    /**
     * The model for the tree table.
     */
    private ContextTreeTableModel treeTableModel;

    /**
     * Container for the detail panels, using CardLayout for switching.
     */
    private final JPanel detailContainer;
    /**
     * Layout for switching between detail panels.
     */
    private final CardLayout detailLayout;

    /**
     * Panel for displaying tool details.
     */
    private final ToolPanel toolPanel;
    /**
     * Panel for displaying toolkit details.
     */
    private final ToolkitPanel toolkitPanel;
    /**
     * Panel for displaying context provider details.
     */
    private final ContextProviderPanel providerPanel;
    /**
     * Panel for displaying V2 resource details.
     */
    private final ResourcePanel resourcePanel;
    /**
     * Panel for displaying the dedicated resource manager console.
     */
    private final ResourceManagerPanel resourceManagerPanel;
    /**
     * Container for dynamically created message or part panels.
     */
    private final ScrollablePanel messagePartDetailPanel;

    /**
     * The currently selected domain object to prevent redundant rendering.
     */
    private Object currentSelectedDomainObject;

    /**
     * Flag indicating a refresh is in progress, used to mute selection events
     * and flicker.
     */
    private boolean refreshing = false;

    /**
     * Flag indicating token calculation is currently running in the background.
     */
    private boolean calculatingTokens = false;

    /**
     * Listener for history changes to trigger tree refreshes.
     */
    private EdtPropertyChangeListener historyListener;

    /**
     * Listener for resource changes to trigger tree refreshes.
     */
    private EdtPropertyChangeListener resourcesListener;

    /**
     * Listener for directory tree changes to trigger tree refreshes.
     */
    private EdtPropertyChangeListener directoryTreesListener;

    /**
     * Listener for batch resource providing changes to update row styling
     * without structural rebuilds.
     */
    private EdtPropertyChangeListener resourcesProvidingListener;

    /**
     * Listener for session status changes to trigger organic token
     * recalculation upon turn completion.
     */
    private EdtPropertyChangeListener statusListener;


    /**
     * Flag to ensure initComponents is only called once.
     */
    private boolean initialized = false;

    /**
     * Constructs a new ContextPanel.
     *
     * @param agiPanel The parent agi panel.
     */
    public ContextPanel(@NonNull AgiPanel agiPanel) {
        this.agiPanel = agiPanel;
        this.agi = agiPanel.getAgi();
        this.treeTableModel = new ContextTreeTableModel(agiPanel);
        this.treeTable = new JXTreeTable();

        this.detailLayout = new CardLayout();
        this.detailContainer = new JPanel(detailLayout);

        this.toolPanel = new ToolPanel(this);
        this.toolkitPanel = new ToolkitPanel(this);
        this.providerPanel = new ContextProviderPanel(this);
        this.resourcePanel = new ResourcePanel(agiPanel);
        this.resourceManagerPanel = new ResourceManagerPanel(agiPanel, this);
        this.messagePartDetailPanel = new ScrollablePanel();
        this.messagePartDetailPanel.setLayout(new BoxLayout(this.messagePartDetailPanel, BoxLayout.Y_AXIS));

        detailContainer.add(createScrollPane(toolPanel), "tool");
        detailContainer.add(createScrollPane(toolkitPanel), "toolkit");
        detailContainer.add(createScrollPane(providerPanel), "provider");
        // AUTHORITATIVE CONSISTENCY: Wrap the resource dashboard in a scrollpane to handle metadata overflow.
        detailContainer.add(createScrollPane(resourcePanel), "resource");
        detailContainer.add(createScrollPane(resourceManagerPanel), "resourceManager");
        detailContainer.add(createScrollPane(messagePartDetailPanel), "messagePart");
        detailContainer.add(new JPanel(), "empty");

        setLayout(new BorderLayout());

        setupListeners();
    }

    /**
     * Standardizes a component within a borderless scroll pane.
     *
     * @param component The component to wrap.
     * @return The scroll pane.
     */
    private JScrollPane createScrollPane(Component component) {
        JScrollPane sp = new JScrollPane(component);
        sp.setBorder(BorderFactory.createEmptyBorder());
        sp.setViewportBorder(BorderFactory.createEmptyBorder());
        return sp;
    }




    /**
     * Sets up property change listeners for the current agi session.
     */
    private void setupListeners() {
        if (historyListener != null) {
            historyListener.unbind();
        }
        if (resourcesListener != null) {
            resourcesListener.unbind();
        }
        if (directoryTreesListener != null) {
            directoryTreesListener.unbind();
        }
        if (resourcesProvidingListener != null) {
            resourcesProvidingListener.unbind();
        }
        if (statusListener != null) {
            statusListener.unbind();
        }


        this.historyListener = new EdtPropertyChangeListener(this, agi.getContextManager(), "history", evt -> refreshHistoryBranch());
        this.resourcesListener = new EdtPropertyChangeListener(this, agi.getResourceManager(), "resources", evt -> refreshResourcesBranch());
        this.directoryTreesListener = new EdtPropertyChangeListener(this, agi.getResourceManager(), "directoryTrees", evt -> refreshResourcesBranch());
        this.resourcesProvidingListener = new EdtPropertyChangeListener(this, agi.getResourceManager(), "resourcesProviding", evt -> {
            treeTable.repaint();
            refreshTokens(null);
        });
        this.statusListener = new EdtPropertyChangeListener(this, agi.getStatusManager(), "currentStatus", evt -> {
            if (evt.getNewValue() == AgiStatus.IDLE) {
                refreshTokens(null);
            }
        });


    }

    /**
     * Refreshes only the Resources branch when resources are added or removed.
     */
    private void refreshResourcesBranch() {
        ResourcesNode resNode = treeTableModel.getResourcesNode();
        if (resNode != null) {
            TreePath path = resNode.getTreePath();
            boolean wasExpanded = treeTable.isExpanded(path);
            treeTableModel.refreshBranch(resNode);
            if (wasExpanded) {
                treeTable.expandPath(path);
            }
            refreshTokens(null);
        } else {
            refresh(false);
        }
    }

    /**
     * Refreshes only the History branch when messages are added or pruned.
     */
    private void refreshHistoryBranch() {
        HistoryNode histNode = treeTableModel.getHistoryNode();
        if (histNode != null) {
            TreePath path = histNode.getTreePath();
            boolean wasExpanded = treeTable.isExpanded(path);
            treeTableModel.refreshBranch(histNode);
            if (wasExpanded) {
                treeTable.expandPath(path);
            }
            refreshTokens(null);
        } else {
            refresh(false);
        }
    }

    /**
     * Gets the parent agi panel.
     *
     * @return The agi panel.
     */
    public AgiPanel getAgiPanel() {
        return agiPanel;
    }

    /**
     * Gets the active agi session.
     *
     * @return The agi session.
     */
    public Agi getAgi() {
        return agi;
    }

    /**
     * Gets the JXTreeTable displaying the context hierarchy.
     *
     * @return The tree table component.
     */
    public JXTreeTable getTreeTable() {
        return treeTable;
    }

    /**
     * Initializes the components and layout of the panel.
     */
    public void initComponents() {
        // Top action bar
        JPanel topBar = new JPanel(new FlowLayout(FlowLayout.LEFT, 5, 5));
        topBar.setOpaque(false);

        JButton refreshButton = new JButton("Recalculate Tokens", getAgiPanel().getAgiConfig().getActionIcon(ActionIconKey.REFRESH, 16));
        refreshButton.setToolTipText("Recalculate token counts for all context items");
        refreshButton.addActionListener(e -> {
            agi.getResourceManager().resetTokenCounts();
            refreshTokens();
        });
        topBar.add(refreshButton);

        JTextField filterField = new JTextField(20);
        filterField.putClientProperty("JTextField.placeholderText", "Filter context (e.g. 'ContextManager', 'live', 'Maven')...");
        filterField.getDocument().addDocumentListener(new DocumentListener() {
            private void updateFilter() {
                String text = filterField.getText();
                treeTableModel.setFilterText(text);
                if (text != null && !text.isBlank()) {
                    treeTable.expandAll();
                }
            }

            @Override
            public void insertUpdate(DocumentEvent e) {
                updateFilter();
            }

            @Override
            public void removeUpdate(DocumentEvent e) {
                updateFilter();
            }

            @Override
            public void changedUpdate(DocumentEvent e) {
                updateFilter();
            }
        });
        topBar.add(filterField);

        add(topBar, BorderLayout.NORTH);

        // Configure TreeTable
        treeTable.setTreeTableModel(treeTableModel);
        treeTable.setColumnControlVisible(true);
        treeTable.setEditable(false);
        treeTable.setRootVisible(false);
        treeTable.setShowsRootHandles(true);
        treeTable.setTreeCellRenderer(new ContextTreeCellRenderer(agiPanel));

        // Configure Table Cell Renderers for Token Metrics and Status
        ContextTableCellRenderer numberRenderer = new ContextTableCellRenderer(agiPanel, SwingConstants.RIGHT);
        ContextTableCellRenderer textRenderer = new ContextTableCellRenderer(agiPanel, SwingConstants.LEFT);

        treeTable.setDefaultRenderer(Integer.class, numberRenderer);
        treeTable.setDefaultRenderer(Number.class, numberRenderer);
        treeTable.setDefaultRenderer(String.class, textRenderer);
        treeTable.setDefaultRenderer(Object.class, textRenderer);

        // Install SwingX Highlighter for truncated resources (preserves Git colors on Name column)
        treeTable.addHighlighter(new AbstractHighlighter() {
            @Override
            protected Component doHighlight(Component component, ComponentAdapter adapter) {
                TreePath path = treeTable.getPathForRow(adapter.row);
                if (path != null && path.getLastPathComponent() instanceof ResourceNode rn && rn.isTruncated()) {
                    SwingAgiConfig config = agiPanel.getAgiConfig();

                    if (!adapter.isSelected()) {
                        component.setBackground(config.getTruncatedTokenColorBackground());
                        if (adapter.column > 0) {
                            component.setForeground(config.getTruncatedTokenColor());
                        }
                    } else {
                        if (adapter.column > 0) {
                            component.setForeground(config.getTruncatedSelectedColor());
                        }
                    }
                    component.setFont(component.getFont().deriveFont(Font.BOLD));
                }
                return component;
            }
        });

        // Disable auto-resize to respect preferred widths
        treeTable.setAutoResizeMode(JXTreeTable.AUTO_RESIZE_OFF);

        // Ensure manual resizing is preserved by disabling auto-creation of columns on model changes
        treeTable.setAutoCreateColumnsFromModel(false);

        applyColumnWidths();

        // Configure Split Pane
        JSplitPane splitPane = new JSplitPane(JSplitPane.HORIZONTAL_SPLIT, new JScrollPane(treeTable), detailContainer);
        splitPane.setResizeWeight(0.5);
        add(splitPane, BorderLayout.CENTER);

        // Add a TreeSelectionListener to update the detailPanel
        treeTable.getTreeSelectionModel().addTreeSelectionListener((TreeSelectionEvent e) -> {
            if (refreshing) {
                return;
            }
            TreePath path = e.getNewLeadSelectionPath();
            Object node = (path != null) ? path.getLastPathComponent() : null;

            if (node instanceof AbstractContextNode<?> cn) {
                // Anti-Flicker check: Don't rebuild if it's the exact same domain object
                if (cn.getUserObject() == currentSelectedDomainObject) {
                    return;
                }
                currentSelectedDomainObject = cn.getUserObject();

                if (cn instanceof ToolNode tn) {
                    toolPanel.setTool(tn.getUserObject());
                    detailLayout.show(detailContainer, "tool");
                } else if (cn instanceof ToolkitNode tkn) {
                    toolkitPanel.setToolkit(tkn.getUserObject());
                    detailLayout.show(detailContainer, "toolkit");
                } else if (cn instanceof ToolsNode tsn) {
                    toolkitPanel.setToolkit(tsn.getUserObject());
                    detailLayout.show(detailContainer, "toolkit");
                } else if (cn instanceof ToolManagerNode tmn) {
                    providerPanel.setContextProvider(tmn.getUserObject());
                    detailLayout.show(detailContainer, "provider");
                } else if (cn instanceof ContextProviderNode pn) {
                    providerPanel.setContextProvider(pn.getUserObject());
                    detailLayout.show(detailContainer, "provider");
                } else if (cn instanceof MessageNode mn) {
                    AbstractMessagePanel<?> panel = MessagePanelFactory.createMessagePanel(agiPanel, mn.getUserObject());
                    if (panel != null) {
                        panel.setForceExpanded(true);
                    }
                    updateMessagePartDetail(panel);
                    detailLayout.show(detailContainer, "messagePart");
                } else if (cn instanceof PartNode pn) {
                    AbstractPartPanel<?> panel = PartPanelFactory.createPartPanel(agiPanel, pn.getUserObject());
                    if (panel != null) {
                        panel.setForceExpanded(true);
                    }
                    updateMessagePartDetail(panel);
                    detailLayout.show(detailContainer, "messagePart");
                } else if (cn instanceof ResourceNode r2n) {
                    resourcePanel.setResource(r2n.getUserObject());
                    detailLayout.show(detailContainer, "resource");
                } else if (cn instanceof ResourcesNode r2m) {
                    resourceManagerPanel.setResourceManager(r2m.getUserObject());
                    detailLayout.show(detailContainer, "resourceManager");
                } else {
                    currentSelectedDomainObject = null;
                    detailLayout.show(detailContainer, "empty");
                }
            } else {
                currentSelectedDomainObject = null;
                detailLayout.show(detailContainer, "empty");
            }
        });

        // Setup Popup Menu and Double-Click
        setupInteractions();

        SwingUtilities.invokeLater(() -> {
            splitPane.setDividerLocation(0.5);
            refresh(true);
        });
    }

    /**
     * Configures the popup menu and double-click behavior for the tree table.
     */
    private void setupInteractions() {
        JPopupMenu popup = new JPopupMenu();

        JMenuItem openInEditorItem = new JMenuItem("Open in Editor");
        openInEditorItem.addActionListener(e -> {
            for (int row : treeTable.getSelectedRows()) {
                Object node = treeTable.getPathForRow(row).getLastPathComponent();
                if (node instanceof ResourceNode r2n) {
                    openResource(r2n.getUserObject());
                }
            }
        });

        JMenuItem removeItem = new JMenuItem("Remove from Context", getAgiPanel().getAgiConfig().getActionIcon(ActionIconKey.DELETE, 16));
        removeItem.addActionListener(e -> {
            List<String> uuids = new ArrayList<>();
            List<ContextProvider> removableProviders = new ArrayList<>();
            for (int row : treeTable.getSelectedRows()) {
                Object node = treeTable.getPathForRow(row).getLastPathComponent();
                if (node instanceof ResourceNode r2n) {
                    uuids.add(r2n.getUserObject().getId());
                } else if (node instanceof ContextProviderNode pn
                        && ContextProviderUiRegistry.getInstance().isRemovable(pn.getUserObject())) {
                    removableProviders.add(pn.getUserObject());
                }
            }
            if (!uuids.isEmpty()) {
                log.info("Manually removing {} resources from context", uuids.size());
                agi.getResourceManager().unregisterAll(uuids);
            }
            if (!removableProviders.isEmpty()) {
                log.info("Manually removing {} context provider(s) from context", removableProviders.size());
                ContextProviderUiRegistry.getInstance().removeProviders(removableProviders, this);
            }
        });

        JMenuItem toggleItem = new JMenuItem("Toggle Providing");
        toggleItem.addActionListener(e -> {
            List<String> enableResourceIds = new ArrayList<>();
            List<String> disableResourceIds = new ArrayList<>();
            List<ContextProvider> enableProviders = new ArrayList<>();
            List<ContextProvider> disableProviders = new ArrayList<>();
            boolean toggledToolkit = false;

            for (int row : treeTable.getSelectedRows()) {
                Object node = treeTable.getPathForRow(row).getLastPathComponent();
                if (node instanceof ContextProviderNode pn) {
                    ContextProvider cp = pn.getUserObject();
                    if (cp.isProviding()) {
                        disableProviders.add(cp);
                    } else {
                        enableProviders.add(cp);
                    }
                } else if (node instanceof ToolkitNode tkn) {
                    tkn.getUserObject().setEnabled(!tkn.getUserObject().isEnabled());
                    toggledToolkit = true;
                } else if (node instanceof ResourceNode r2n) {
                    Resource res = r2n.getUserObject();
                    if (res.isProviding()) {
                        disableResourceIds.add(res.getId());
                    } else {
                        enableResourceIds.add(res.getId());
                    }
                }
            }

            if (!enableResourceIds.isEmpty()) {
                agi.getResourceManager().setProviding(enableResourceIds, true);
            }
            if (!disableResourceIds.isEmpty()) {
                agi.getResourceManager().setProviding(disableResourceIds, false);
            }
            if (!enableProviders.isEmpty()) {
                ContextProviderUiRegistry.getInstance().setProvidingBatch(enableProviders, true, this);
            }
            if (!disableProviders.isEmpty()) {
                ContextProviderUiRegistry.getInstance().setProvidingBatch(disableProviders, false, this);
            }
            if (toggledToolkit || !enableProviders.isEmpty() || !disableProviders.isEmpty()) {
                refresh(false);
            }
        });

        popup.add(openInEditorItem);
        popup.add(removeItem);
        popup.addSeparator();
        popup.add(toggleItem);

        treeTable.addMouseListener(new MouseAdapter() {
            @Override
            public void mouseClicked(MouseEvent e) {
                if (e.getClickCount() == 2 && SwingUtilities.isLeftMouseButton(e)) {
                    int row = treeTable.rowAtPoint(e.getPoint());
                    if (row != -1) {
                        Object node = treeTable.getPathForRow(row).getLastPathComponent();
                        if (node instanceof ResourceNode r2n) {
                            openResource(r2n.getUserObject());
                        }
                    }
                }
            }

            @Override
            public void mousePressed(MouseEvent e) {
                showPopup(e);
            }

            @Override
            public void mouseReleased(MouseEvent e) {
                showPopup(e);
            }

            private void showPopup(MouseEvent e) {
                if (e.isPopupTrigger()) {
                    int row = treeTable.rowAtPoint(e.getPoint());
                    if (row != -1) {
                        boolean isSelected = false;
                        for (int r : treeTable.getSelectedRows()) {
                            if (r == row) {
                                isSelected = true;
                                break;
                            }
                        }

                        // Only change selection if right-clicked outside current selection
                        if (!isSelected) {
                            treeTable.setRowSelectionInterval(row, row);
                        }

                        // We use the item that was actually clicked under the mouse
                        Object clickedNode = treeTable.getPathForRow(row).getLastPathComponent();

                        boolean isResource = clickedNode instanceof ResourceNode;
                        boolean isToolkit = clickedNode instanceof ToolkitNode;
                        boolean isProvider = clickedNode instanceof ContextProviderNode;
                        boolean isRemovableProvider = isProvider
                                && ContextProviderUiRegistry.getInstance().isRemovable(((ContextProviderNode) clickedNode).getUserObject());

                        openInEditorItem.setVisible(isResource);
                        removeItem.setVisible(isResource || isRemovableProvider);

                        toggleItem.setVisible(isToolkit || isProvider || isResource);

                        // We set the toggle text based on the specific item clicked
                        if (isToolkit) {
                            ToolkitNode tkn = (ToolkitNode) clickedNode;
                            toggleItem.setText(tkn.getUserObject().isEnabled() ? "Disable Toolkit" : "Enable Toolkit");
                        } else if (isProvider || isResource) {
                            ContextProvider cp = (ContextProvider) ((AbstractContextNode<?>) clickedNode).getUserObject();
                            toggleItem.setText(cp.isProviding() ? "Stop Providing" : "Start Providing");
                        }

                        // But if multiple are selected, make it plural
                        if (treeTable.getSelectedRowCount() > 1) {
                            if (isResource) {
                                openInEditorItem.setText("Open Selected in Editor");
                            }
                            if (removeItem.isVisible()) {
                                removeItem.setText("Remove Selected from Context");
                            }
                            if (toggleItem.isVisible()) {
                                toggleItem.setText("Toggle Selected Providing/Enabled");
                            }
                        } else {
                            openInEditorItem.setText("Open in Editor");
                            removeItem.setText("Remove from Context");
                        }

                        popup.show(e.getComponent(), e.getX(), e.getY());
                    }
                }
            }
        });
    }

    /**
     * Delegates resource opening to the active ResourceUI strategy.
     *
     * @param res The resource to open.
     */
    private void openResource(Resource res) {
        ResourceUI ui = ResourceUiRegistry.getInstance().getResourceUI();
        if (ui != null) {
            ui.open(res, agiPanel);
        }
    }

    /**
     * Authoritatively applies the standard column widths to the tree table.
     * This method ensures the 'Name' column maintains its 400px width and token
     * columns are correctly sized.
     * <p>
     * It uses model-to-view conversion to ensure the correct columns are
     * targeted even if the user has reordered or hidden them.
     * </p>
     */
    private void applyColumnWidths() {
        if (treeTable.getColumnCount() == 0) {
            return;
        }

        // 1. Name Column (300px instead of 400px to give width to Total!) - Model Index 0
        applyColumnWidth(0, 330, 150);

        // 2. Total Column (Model Index 1)
        applyColumnWidth(1, 108, 50);

        // 3. Token Columns (Instructions, Declarations, History, RAG) - Model Indices 2-5
        for (int i = 2; i <= 5; i++) {
            applyColumnWidth(i, 80, 50);
        }

        // 4. Status Column - Model Index 6
        applyColumnWidth(6, 150, 80);

        // 5. Zone Column - Model Index 7
        applyColumnWidth(7, 95, 60);

        // 6. Turns Column - Model Index 8
        applyColumnWidth(8, 65, 45);

        // 7. Duration Column - Model Index 9
        applyColumnWidth(9, 75, 50);

        // Hide secondary metric columns by default so table is clean: Name | Total | Status
        hideSecondaryColumnsByDefault();
    }

    /**
     * Hides secondary metric columns by default so the tree table remains lean:
     * Name | Total | Status. Users can re-enable Instructions, Declarations,
     * History, and RAG anytime from the JXTreeTable Column Control button in
     * the corner.
     */
    private void hideSecondaryColumnsByDefault() {
        for (String colName : new String[]{"Instructions", "Declarations", "History", "RAG"}) {
            TableColumnExt col = treeTable.getColumnExt(colName);
            if (col != null) {
                col.setVisible(false);
            }
        }
    }

    /**
     * Helper method to apply width to a specific column identified by its model
     * index.
     *
     * @param modelIndex The index of the column in the model.
     * @param preferredWidth The desired preferred width.
     * @param minWidth The minimum width (optional, use 0 to skip).
     */
    private void applyColumnWidth(int modelIndex, int preferredWidth, int minWidth) {
        int viewIndex = treeTable.convertColumnIndexToView(modelIndex);
        if (viewIndex != -1) {
            TableColumn col = treeTable.getColumnModel().getColumn(viewIndex);
            col.setPreferredWidth(preferredWidth);
            if (minWidth > 0) {
                col.setMinWidth(minWidth);
            }
        }
    }

    /**
     * Updates the message/part detail area with the given panel.
     *
     * @param panel The panel to display.
     */
    private void updateMessagePartDetail(JPanel panel) {
        messagePartDetailPanel.removeAll();
        if (panel != null) {
            messagePartDetailPanel.add(panel);
            messagePartDetailPanel.add(Box.createVerticalGlue());
        }
        messagePartDetailPanel.revalidate();
        messagePartDetailPanel.repaint();
    }

    /**
     * Reloads the panel with the new agi state.
     */
    public void reload() {
        this.agi = agiPanel.getAgi();
        setupListeners();
        refresh(true);
    }

    /**
     * Refreshes the data in the tree table while preserving expansion state and
     * column widths.
     *
     * @param structural If true, the underlying model is rebuilt (e.g. on
     * session switch).
     */
    public final void refresh(boolean structural) {
        SwingUtilities.invokeLater(() -> {
            log.debug("Refreshing ContextPanel tree (structural={}) for agi: {}", structural, agi.getShortId());

            // 1. Capture current expansion and selection state
            Set<TreePath> expandedPaths = getExpandedPaths();
            TreePath selectedPath = treeTable.getTreeSelectionModel().getSelectionPath();
            this.refreshing = true;

            // 2. Update Model
            if (structural) {
                this.treeTableModel = new ContextTreeTableModel(agiPanel);
                treeTable.setTreeTableModel(treeTableModel);

                // CRITICAL: Re-apply column settings after model change
                treeTable.setAutoCreateColumnsFromModel(false);
                applyColumnWidths();
            } else {
                // Non-structural refresh: JXTreeTable preserves columns if autoCreate is false
                treeTableModel.refresh();
            }

            // 3. Restore state (Nested invokeLater to ensure table has processed model event)
            SwingUtilities.invokeLater(() -> {
                restoreExpandedPaths(expandedPaths);
                if (selectedPath != null) {
                    treeTable.getTreeSelectionModel().setSelectionPath(selectedPath);
                }
                this.refreshing = false;

                // Select the first node if nothing is selected
                if (treeTable.getSelectedRow() == -1 && treeTable.getRowCount() > 0) {
                    treeTable.setRowSelectionInterval(0, 0);
                }

                treeTable.revalidate();
                treeTable.repaint();

                // Automatically refresh tokens in the background after structural change
                refreshTokens(null);
            });
        });
    }

    /**
     * Captures the current expansion state of the tree.
     *
     * @return A set of expanded TreePaths.
     */
    private Set<TreePath> getExpandedPaths() {
        Set<TreePath> expandedPaths = new HashSet<>();
        for (int i = 0; i < treeTable.getRowCount(); i++) {
            if (treeTable.isExpanded(i)) {
                expandedPaths.add(treeTable.getPathForRow(i));
            }
        }
        return expandedPaths;
    }

    /**
     * Restores the expansion state of the tree.
     *
     * @param expandedPaths The set of paths to expand.
     */
    private void restoreExpandedPaths(Set<TreePath> expandedPaths) {
        for (TreePath path : expandedPaths) {
            treeTable.expandPath(path);
        }
    }

    /**
     * Triggers a background recalculation of token counts.
     * <p>
     * Implementation details: Emits {@code firePathChanged} in the tree table
     * model, repainting metrics without collapsing folders or interrupting
     * active row selection.
     * </p>
     *
     * @param onDone Optional callback to run after tokens are refreshed.
     */
    public void refreshTokens(Runnable onDone) {
        if (calculatingTokens) {
            if (onDone != null) {
                onDone.run();
            }
            return;
        }
        calculatingTokens = true;

        try {
            treeTableModel.refreshTokens(() -> {
                this.calculatingTokens = false;
                treeTable.repaint();

                if (onDone != null) {
                    onDone.run();
                }
            });
        } catch (Exception e) {
            this.calculatingTokens = false;
            log.error("Error refreshing context tokens", e);
        }
    }

    /**
     * Triggers a background recalculation of token counts (Convenience no-arg
     * version).
     */
    public void refreshTokens() {
        refreshTokens(null);
    }

    /**
     * {@inheritDoc} Triggers an initial refresh when the component is added to
     * the UI.
     */
    @Override
    public void addNotify() {
        super.addNotify();
        if (!initialized) {
            initComponents();
            initialized = true;
        }
        refresh(true);
    }
}
