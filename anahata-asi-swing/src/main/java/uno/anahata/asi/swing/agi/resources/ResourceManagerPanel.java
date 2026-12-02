/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.resources;

import java.awt.BorderLayout;
import java.awt.CardLayout;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.List;
import javax.swing.BorderFactory;
import javax.swing.ButtonGroup;
import javax.swing.JButton;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTextField;
import javax.swing.JToggleButton;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.tree.TreePath;
import lombok.extern.slf4j.Slf4j;
import org.jdesktop.swingx.JXTable;
import uno.anahata.asi.agi.resource.DirectoryTreeContextProvider;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.ResourceManager;
import uno.anahata.asi.agi.resource.view.TextView;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.SwingAgiConfig;
import uno.anahata.asi.swing.agi.context.AbstractContextNode;
import uno.anahata.asi.swing.agi.context.ContextPanel;
import uno.anahata.asi.swing.agi.context.ContextProviderDetailsPanel;
import uno.anahata.asi.swing.agi.context.ContextTreeTableModel;
import uno.anahata.asi.swing.components.ScrollablePanel;
import uno.anahata.asi.swing.icons.ActionIconKey;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;

/**
 * A dedicated management console panel for the {@link ResourceManager}, providing
 * comprehensive, sortable, and filterable table views for all managed file resources
 * and live directory tree context providers.
 * <p>
 * Embeds the reusable {@link ContextProviderDetailsPanel} at the top to present
 * authoritative identity, governance, and caching telemetry, followed by toggled
 * table sections for individual files and directory trees.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ResourceManagerPanel extends ScrollablePanel {

    /**
     * The parent AGI panel.
     */
    private final AgiPanel agiPanel;

    /**
     * The parent context panel hosting the tree table and detail cards.
     */
    private final ContextPanel contextPanel;

    /**
     * The resource manager domain object currently displayed.
     */
    private ResourceManager currentManager;

    /**
     * Reusable context provider details header embedded at the top.
     */
    private final ContextProviderDetailsPanel detailsPanel;

    /**
     * Card layout for switching between the Managed Files and Directory Trees tables.
     */
    private final CardLayout tableCardLayout;

    /**
     * Container panel holding the table cards.
     */
    private final JPanel tableCardContainer;

    /**
     * Table model for managed file resources.
     */
    private final ManagedFilesTableModel filesTableModel;

    /**
     * Sortable JXTable displaying all managed file resources.
     */
    private final JXTable filesTable;

    /**
     * Table model for registered directory tree context providers.
     */
    private final DirectoryTreesTableModel treesTableModel;

    /**
     * Sortable JXTable displaying all registered directory tree context providers.
     */
    private final JXTable treesTable;

    /**
     * Text field for filtering the active table rows in real time.
     */
    private final JTextField searchField;

    /**
     * Toggle button for switching to the Managed Files table view.
     */
    private final JToggleButton filesToggle;

    /**
     * Toggle button for switching to the Directory Trees table view.
     */
    private final JToggleButton treesToggle;

    /**
     * Reactive listener for ResourceManager property changes.
     */
    private EdtPropertyChangeListener managerListener;

    /**
     * Constructs a new ResourceManagerPanel.
     *
     * @param agiPanel The parent AgiPanel.
     * @param contextPanel The parent ContextPanel.
     */
    public ResourceManagerPanel(AgiPanel agiPanel, ContextPanel contextPanel) {
        this.agiPanel = agiPanel;
        this.contextPanel = contextPanel;

        setLayout(new BorderLayout());
        setBorder(BorderFactory.createEmptyBorder(6, 6, 6, 6));

        // 1. Top Section: Details Header
        detailsPanel = new ContextProviderDetailsPanel(agiPanel);

        // 2. Table Toolbar (View Toggle Buttons + Search Box)
        JPanel toolbar = new JPanel(new BorderLayout(8, 0));
        toolbar.setOpaque(false);
        toolbar.setBorder(BorderFactory.createEmptyBorder(8, 0, 6, 0));

        JPanel toggleBox = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 0));
        toggleBox.setOpaque(false);

        filesToggle = new JToggleButton("Resources (0)", true);
        treesToggle = new JToggleButton("Directory Trees (0)", false);

        ButtonGroup toggleGroup = new ButtonGroup();
        toggleGroup.add(filesToggle);
        toggleGroup.add(treesToggle);

        toggleBox.add(filesToggle);
        toggleBox.add(treesToggle);
        toolbar.add(toggleBox, BorderLayout.WEST);

        searchField = new JTextField(18);
        searchField.putClientProperty("JTextField.placeholderText", "Filter table rows...");
        searchField.getDocument().addDocumentListener(new DocumentListener() {
            private void updateFilter() {
                String query = searchField.getText();
                filesTableModel.setFilter(query);
                treesTableModel.setFilter(query);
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
        toolbar.add(searchField, BorderLayout.EAST);

        // 3. Center Section: Card Layout for Tables
        tableCardLayout = new CardLayout();
        tableCardContainer = new JPanel(tableCardLayout);
        tableCardContainer.setOpaque(false);

        // 3A. Files Table Setup
        filesTableModel = new ManagedFilesTableModel(agiPanel);
        filesTable = new JXTable(filesTableModel);
        filesTable.setColumnControlVisible(true);
        filesTable.setAutoResizeMode(JXTable.AUTO_RESIZE_OFF);
        filesTable.setFillsViewportHeight(true);
        configureTableInteractions(filesTable, true);

        JPanel filesCard = new JPanel(new BorderLayout());
        filesCard.setOpaque(false);
        filesCard.add(new JScrollPane(filesTable), BorderLayout.CENTER);

        JPanel filesActions = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 4));
        filesActions.setOpaque(false);

        JButton viewInTreeBtn = new JButton("Select in Context Tree", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.NEXT, 16));
        viewInTreeBtn.addActionListener(e -> selectSelectedFileInContextTree());
        viewInTreeBtn.setEnabled(false);
        filesActions.add(viewInTreeBtn);

        JButton openInEditorBtn = new JButton("Open in Editor", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.EDIT, 16));
        openInEditorBtn.addActionListener(e -> openSelectedFileInEditor());
        openInEditorBtn.setEnabled(false);
        filesActions.add(openInEditorBtn);

        JButton setFullViewBtn = new JButton("Set Full View", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.COMPRESS, 16));
        setFullViewBtn.addActionListener(e -> toggleSelectedFilesFullView());
        setFullViewBtn.setEnabled(false);
        filesActions.add(setFullViewBtn);

        JButton toggleProvidingBtn = new JButton("Toggle Providing", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.AUTO_REPLY, 16));
        toggleProvidingBtn.addActionListener(e -> toggleSelectedFilesProviding());
        toggleProvidingBtn.setEnabled(false);
        filesActions.add(toggleProvidingBtn);

        JButton removeBtn = new JButton("Remove from Context", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.DELETE, 16));
        removeBtn.addActionListener(e -> removeSelectedFiles());
        removeBtn.setEnabled(false);
        filesActions.add(removeBtn);

        filesTable.getSelectionModel().addListSelectionListener(e -> {
            int count = filesTable.getSelectedRowCount();
            viewInTreeBtn.setEnabled(count == 1);
            openInEditorBtn.setEnabled(count == 1);
            setFullViewBtn.setEnabled(count > 0);
            toggleProvidingBtn.setEnabled(count > 0);
            removeBtn.setEnabled(count > 0);
        });

        // Install highlighter for truncated resources
        filesTable.addHighlighter(new org.jdesktop.swingx.decorator.AbstractHighlighter() {
            @Override
            protected Component doHighlight(Component component, org.jdesktop.swingx.decorator.ComponentAdapter adapter) {
                int modelRow = filesTable.convertRowIndexToModel(adapter.row);
                Resource res = filesTableModel.getResourceAt(modelRow);
                if (res != null && res.getView() instanceof TextView tv && tv.isTruncated()) {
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
                    component.setFont(component.getFont().deriveFont(java.awt.Font.BOLD));
                }
                return component;
            }
        });

        filesCard.add(filesActions, BorderLayout.SOUTH);
        tableCardContainer.add(filesCard, "files");

        // 3B. Directory Trees Table Setup
        treesTableModel = new DirectoryTreesTableModel(agiPanel);
        treesTable = new JXTable(treesTableModel);
        treesTable.setColumnControlVisible(true);
        treesTable.setAutoResizeMode(JXTable.AUTO_RESIZE_OFF);
        treesTable.setFillsViewportHeight(true);
        configureTableInteractions(treesTable, false);

        JPanel treesCard = new JPanel(new BorderLayout());
        treesCard.setOpaque(false);
        treesCard.add(new JScrollPane(treesTable), BorderLayout.CENTER);

        JPanel treesActions = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 4));
        treesActions.setOpaque(false);

        JButton viewTreeInContextBtn = new JButton("Select in Context Tree", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.NEXT, 16));
        viewTreeInContextBtn.addActionListener(e -> selectSelectedTreeInContextTree());
        viewTreeInContextBtn.setEnabled(false);
        treesActions.add(viewTreeInContextBtn);

        JButton toggleTreeProvidingBtn = new JButton("Toggle Providing", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.AUTO_REPLY, 16));
        toggleTreeProvidingBtn.addActionListener(e -> toggleSelectedTreeProviding());
        toggleTreeProvidingBtn.setEnabled(false);
        treesActions.add(toggleTreeProvidingBtn);

        JButton unloadTreeBtn = new JButton("Unload Directory Tree", agiPanel.getAgiConfig().getActionIcon(ActionIconKey.DELETE, 16));
        unloadTreeBtn.addActionListener(e -> unloadSelectedTrees());
        unloadTreeBtn.setEnabled(false);
        treesActions.add(unloadTreeBtn);

        treesTable.getSelectionModel().addListSelectionListener(e -> {
            int count = treesTable.getSelectedRowCount();
            viewTreeInContextBtn.setEnabled(count == 1);
            toggleTreeProvidingBtn.setEnabled(count > 0);
            unloadTreeBtn.setEnabled(count > 0);
        });

        treesCard.add(treesActions, BorderLayout.SOUTH);
        tableCardContainer.add(treesCard, "trees");

        // Action Listeners for Toggle Buttons
        filesToggle.addActionListener(e -> tableCardLayout.show(tableCardContainer, "files"));
        treesToggle.addActionListener(e -> tableCardLayout.show(tableCardContainer, "trees"));

        // Assembly
        JPanel topWrapper = new JPanel(new BorderLayout());
        topWrapper.setOpaque(false);
        topWrapper.add(detailsPanel, BorderLayout.NORTH);
        topWrapper.add(toolbar, BorderLayout.SOUTH);

        add(topWrapper, BorderLayout.NORTH);
        add(tableCardContainer, BorderLayout.CENTER);
    }

    /**
     * Binds a ResourceManager instance to this console panel, refreshing all models and views.
     *
     * @param manager The resource manager instance.
     */
    public void setResourceManager(ResourceManager manager) {
        if (this.managerListener != null) {
            this.managerListener.unbind();
            this.managerListener = null;
        }

        this.currentManager = manager;
        detailsPanel.setContextProvider(manager);

        if (manager != null) {
            this.managerListener = new EdtPropertyChangeListener(this, manager, null, evt -> refreshData());
        }

        refreshData();
    }

    /**
     * Synchronously refreshes data across the files and directory trees table models.
     */
    public void refreshData() {
        if (currentManager == null) {
            filesTableModel.setData(new ArrayList<>());
            treesTableModel.setData(new ArrayList<>());
            filesToggle.setText("Managed Files (0)");
            treesToggle.setText("Directory Trees (0)");
            return;
        }

        List<Resource> files = currentManager.getResourcesList();
        List<DirectoryTreeContextProvider> trees = currentManager.getDirectoryTrees();

        filesTableModel.setData(files);
        treesTableModel.setData(trees);

        filesToggle.setText("Resources (" + files.size() + ")");
        treesToggle.setText("Directory Trees (" + trees.size() + ")");

        detailsPanel.updateTelemetry();
    }

    /**
     * Configures cell selection and double-click actions for the specified table.
     *
     * @param table The target JXTable.
     * @param isFilesTable True if configuring the files table; false for directory trees.
     */
    private void configureTableInteractions(JXTable table, boolean isFilesTable) {
        table.addMouseListener(new MouseAdapter() {
            @Override
            public void mouseClicked(MouseEvent e) {
                if (e.getClickCount() == 2 && e.getButton() == MouseEvent.BUTTON1) {
                    if (isFilesTable) {
                        openSelectedFileInEditor();
                    } else {
                        selectSelectedTreeInContextTree();
                    }
                }
            }
        });
    }

    /**
     * Selects the currently highlighted file resource in the main context tree table.
     */
    private void selectSelectedFileInContextTree() {
        int selectedRow = filesTable.getSelectedRow();
        if (selectedRow != -1) {
            int modelRow = filesTable.convertRowIndexToModel(selectedRow);
            Resource res = filesTableModel.getResourceAt(modelRow);
            if (res != null) {
                selectNodeInContextTree(res);
            }
        }
    }

    /**
     * Selects the currently highlighted directory tree in the main context tree table.
     */
    private void selectSelectedTreeInContextTree() {
        int selectedRow = treesTable.getSelectedRow();
        if (selectedRow != -1) {
            int modelRow = treesTable.convertRowIndexToModel(selectedRow);
            DirectoryTreeContextProvider dt = treesTableModel.getTreeAt(modelRow);
            if (dt != null) {
                selectNodeInContextTree(dt);
            }
        }
    }

    /**
     * Navigates the context tree table selection to the node wrapping the specified domain object.
     *
     * @param domainObject The domain object to locate.
     */
    private void selectNodeInContextTree(Object domainObject) {
        AbstractContextNode<?> node = contextPanel.getTreeTable().getTreeTableModel() instanceof ContextTreeTableModel ctm
                ? ctm.findNode(domainObject)
                : null;

        if (node != null) {
            TreePath path = node.getTreePath();
            contextPanel.getTreeTable().getTreeSelectionModel().setSelectionPath(path);
            int row = contextPanel.getTreeTable().getRowForPath(path);
            if (row != -1) {
                contextPanel.getTreeTable().scrollRowToVisible(row);
            }
        }
    }

    /**
     * Opens the currently selected file resource in the host NetBeans/IntelliJ editor.
     */
    private void openSelectedFileInEditor() {
        int selectedRow = filesTable.getSelectedRow();
        if (selectedRow != -1) {
            int modelRow = filesTable.convertRowIndexToModel(selectedRow);
            Resource res = filesTableModel.getResourceAt(modelRow);
            if (res != null) {
                ResourceUI ui = ResourceUiRegistry.getInstance().getResourceUI();
                if (ui != null) {
                    ui.open(res, agiPanel);
                }
            }
        }
    }

    /**
     * Toggles Full View mode on all selected file resources.
     */
    private void toggleSelectedFilesFullView() {
        int[] selectedRows = filesTable.getSelectedRows();
        for (int row : selectedRows) {
            int modelRow = filesTable.convertRowIndexToModel(row);
            Resource res = filesTableModel.getResourceAt(modelRow);
            if (res != null && res.getView() instanceof uno.anahata.asi.agi.resource.view.TextView tv) {
                boolean current = tv.getViewport().getSettings().isFullView();
                tv.getViewport().getSettings().setFullView(!current);
                try {
                    res.reloadIfNeeded();
                } catch (Exception ex) {
                    log.error("Failed to reload resource during full view toggle: {}", res.getName(), ex);
                }
            }
        }
        refreshData();
    }

    /**
     * Toggles the providing state on all selected file resources.
     */
    private void toggleSelectedFilesProviding() {
        int[] selectedRows = filesTable.getSelectedRows();
        for (int row : selectedRows) {
            int modelRow = filesTable.convertRowIndexToModel(row);
            Resource res = filesTableModel.getResourceAt(modelRow);
            if (res != null) {
                res.setProviding(!res.isProviding());
            }
        }
        refreshData();
    }

    /**
     * Removes all selected file resources from the session context.
     */
    private void removeSelectedFiles() {
        int[] selectedRows = filesTable.getSelectedRows();
        List<String> ids = new ArrayList<>();
        for (int row : selectedRows) {
            int modelRow = filesTable.convertRowIndexToModel(row);
            Resource res = filesTableModel.getResourceAt(modelRow);
            if (res != null) {
                ids.add(res.getId());
            }
        }
        if (currentManager != null && !ids.isEmpty()) {
            currentManager.unregisterAll(ids);
        }
    }

    /**
     * Toggles providing state on the selected directory tree.
     */
    private void toggleSelectedTreeProviding() {
        int selectedRow = treesTable.getSelectedRow();
        if (selectedRow != -1) {
            int modelRow = treesTable.convertRowIndexToModel(selectedRow);
            DirectoryTreeContextProvider dt = treesTableModel.getTreeAt(modelRow);
            if (dt != null) {
                dt.setProviding(!dt.isProviding());
                refreshData();
            }
        }
    }

    /**
     * Unregisters the selected directory trees from the resource manager.
     */
    private void unloadSelectedTrees() {
        int[] selectedRows = treesTable.getSelectedRows();
        if (currentManager != null) {
            for (int row : selectedRows) {
                int modelRow = treesTable.convertRowIndexToModel(row);
                DirectoryTreeContextProvider dt = treesTableModel.getTreeAt(modelRow);
                if (dt != null) {
                    currentManager.unregisterDirectoryTree(dt.getRootPath());
                }
            }
            refreshData();
        }
    }
}
