/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.resources;

import com.jgoodies.forms.layout.CellConstraints;
import com.jgoodies.forms.layout.FormLayout;
import java.awt.BorderLayout;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.FlowLayout;
import java.awt.Font;
import javax.swing.BorderFactory;
import javax.swing.Box;
import javax.swing.BoxLayout;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JTextField;
import javax.swing.JScrollPane;
import javax.swing.SwingConstants;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.exception.ExceptionUtils;
import uno.anahata.asi.agi.context.PromptZonePreference;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.resource.RefreshPolicy;
import uno.anahata.asi.agi.resource.Resource;
import uno.anahata.asi.agi.resource.ResourceRole;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.context.ContextProviderDetailsPanel;
import uno.anahata.asi.swing.agi.message.RagMessagePanel;
import uno.anahata.asi.swing.agi.render.MediaViewerComponent;
import uno.anahata.asi.swing.agi.resources.handle.AbstractHandlePanel;
import uno.anahata.asi.swing.agi.resources.view.AbstractTextResourceViewer;
import uno.anahata.asi.swing.agi.resources.view.AbstractViewPanel;
import uno.anahata.asi.swing.components.AdjustingTabPane;
import uno.anahata.asi.swing.components.ScrollablePanel;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;

/**
 * A specialized panel for managing and viewing a V2 {@link Resource}.
 * <p>
 * This panel acts as a high-level orchestrator and command-and-control center.
 * It dynamically swaps specialized sub-panels for Handle and View metadata
 * based on the resource type.
 * </p>
 * <p>
 * <b>Fidelity Stack:</b> This panel uses a dual AdjustingTabPane architecture
 * within a vertical BoxLayout to ensure a perfectly compact UI.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ResourcePanel extends ScrollablePanel {

    /**
     * The parent agi panel.
     */
    private final AgiPanel agiPanel;
    /**
     * The resource currently being managed.
     */
    private Resource currentResource;

    /**
     * Reusable context provider details panel embedded in resource identity tab.
     */
    private final ContextProviderDetailsPanel detailsPanel;

    /**
     * Label displaying the resource name in the global header.
     */
    private final JLabel nameLabel;
    /**
     * Panel hosting resource-specific actions (e.g., Open, Edit) provided by
     * the strategy.
     */
    private final JPanel actionPanel;

    /**
     * Text field displaying the unique resource identifier.
     */
    private final JTextField idField;
    /**
     * Checkbox to toggle the active context-providing state of the resource.
     */
    private final JCheckBox providingBox;
    /**
     * Combo box for selecting the target resource role (SYSTEM_INSTRUCTION vs WORKSPACE_CONTEXT).
     */
    private final JComboBox<ResourceRole> roleCombo;
    /**
     * Combo box for selecting the prompt zone preference for workspace context.
     */
    private final JComboBox<PromptZonePreference> zoneCombo;
    /**
     * Combo box for selecting the refresh policy for synchronization.
     */
    private final JComboBox<RefreshPolicy> policyCombo;

    /**
     * Container for handle-specific metadata panel.
     */
    private final JPanel handleSectorContainer;
    /**
     * Container for view-specific metadata panel.
     */
    private final JPanel viewSectorContainer;

    /**
     * Container for the content component provided by the strategy.
     */
    private final JPanel viewerContainer;

    /**
     * The primary content component returned by the strategy.
     */
    private JComponent activeViewer;
    /**
     * The active strategy being used for the current resource.
     */
    private ResourceUI activeStrategy;

    /**
     * Tab pane for metadata.
     */
    private final AdjustingTabPane metadataTabs;

    /**
     * Tab pane for content.
     */
    private final AdjustingTabPane contentTabs;

    /**
     * Guard flag to prevent feedback loops during UI synchronization.
     */
    private boolean syncing = false;

    /**
     * Reactive listener for resource state changes.
     */
    private EdtPropertyChangeListener resourceListener;

    /**
     * Constructs a new ResourcePanel.
     *
     * @param agiPanel The parent AgiPanel.
     */
    public ResourcePanel(AgiPanel agiPanel) {
        this.agiPanel = agiPanel;

        setLayout(new BorderLayout());
        setBorder(BorderFactory.createEmptyBorder(10, 10, 10, 10));

        // 1. GLOBAL HEADER
        JPanel globalHeader = new JPanel(new BorderLayout());
        globalHeader.setOpaque(false);
        globalHeader.setMaximumSize(new Dimension(Integer.MAX_VALUE, 40));

        nameLabel = new JLabel("Resource");
        nameLabel.setFont(nameLabel.getFont().deriveFont(Font.BOLD, 18f));
        globalHeader.add(nameLabel, BorderLayout.WEST);

        actionPanel = new JPanel(new FlowLayout(FlowLayout.RIGHT, 10, 0));
        actionPanel.setOpaque(false);
        globalHeader.add(actionPanel, BorderLayout.EAST);

        // 2. METADATA TABS (Identity, Handle, View)
        metadataTabs = new AdjustingTabPane(50);

        // Identity Tab - Embedded ContextProviderDetailsPanel + Resource Specifics
        JPanel identityTab = new JPanel(new BorderLayout());
        identityTab.setBorder(BorderFactory.createEmptyBorder(6, 6, 6, 6));

        detailsPanel = new ContextProviderDetailsPanel(agiPanel);
        identityTab.add(detailsPanel, BorderLayout.NORTH);

        JPanel resSpecificPanel = new JPanel();
        resSpecificPanel.setBorder(BorderFactory.createEmptyBorder(6, 4, 6, 4));

        FormLayout idLayout = new FormLayout(
                "pref, 6dlu, pref, 0:grow", // Cols: Label, Gap, Component, Pusher
                "p, 3dlu, p, 3dlu, p" // Rows: Role, Policy, UUID
        );
        resSpecificPanel.setLayout(idLayout);
        CellConstraints cc = new CellConstraints();

        // ROW 1: Role
        resSpecificPanel.add(new JLabel("Role:"), cc.xy(1, 1));
        roleCombo = new JComboBox<>(ResourceRole.values());
        roleCombo.addActionListener(e -> {
            if (!syncing && currentResource != null) {
                currentResource.setRole((ResourceRole) roleCombo.getSelectedItem());
                updateZoneComboState();
            }
        });
        resSpecificPanel.add(roleCombo, cc.xy(3, 1));

        // ROW 2: Refresh Policy
        resSpecificPanel.add(new JLabel("Refresh Policy:"), cc.xy(1, 3));
        policyCombo = new JComboBox<>(RefreshPolicy.values());
        policyCombo.addActionListener(e -> {
            if (!syncing && currentResource != null) {
                currentResource.setRefreshPolicy((RefreshPolicy) policyCombo.getSelectedItem());
            }
        });
        resSpecificPanel.add(policyCombo, cc.xy(3, 3));

        // ROW 3: UUID
        resSpecificPanel.add(new JLabel("UUID:"), cc.xy(1, 5));
        idField = createReadOnlyField();
        resSpecificPanel.add(idField, cc.xy(3, 5));

        zoneCombo = new JComboBox<>(PromptZonePreference.values());
        providingBox = new JCheckBox("Providing Context");

        identityTab.add(resSpecificPanel, BorderLayout.CENTER);

        metadataTabs.addTab("Identity", createHScrollPane(identityTab));

        handleSectorContainer = new JPanel(new BorderLayout());
        metadataTabs.addTab("Handle", createHScrollPane(handleSectorContainer));

        viewSectorContainer = new JPanel(new BorderLayout());
        metadataTabs.addTab("View", createHScrollPane(viewSectorContainer));

        // 3. CONTENT TABS (Capabilities, Model perspective (RAG))
        contentTabs = new AdjustingTabPane(350);

        viewerContainer = new JPanel(new BorderLayout());
        viewerContainer.setOpaque(false);

        // 4. VERTICAL STACK ASSEMBLY
        JPanel topStack = new JPanel();
        topStack.setLayout(new BoxLayout(topStack, BoxLayout.Y_AXIS));
        topStack.setOpaque(false);

        globalHeader.setAlignmentX(Component.LEFT_ALIGNMENT);
        metadataTabs.setAlignmentX(Component.LEFT_ALIGNMENT);

        topStack.add(globalHeader);
        topStack.add(Box.createVerticalStrut(10));
        topStack.add(metadataTabs);
        topStack.add(Box.createVerticalStrut(15));

        JPanel contentStack = new JPanel(new BorderLayout());
        contentStack.setOpaque(false);
        contentStack.add(topStack, BorderLayout.NORTH);
        contentStack.add(contentTabs, BorderLayout.CENTER);

        add(contentStack, BorderLayout.CENTER);
    }

    /**
     * Creates a standardized read-only text field for immutable metadata like
     * UUIDs.
     *
     * @return A configured {@link JTextField}.
     */
    private JTextField createReadOnlyField() {
        JTextField f = new JTextField(35); // Long enough for UUID
        f.setEditable(false);
        f.setMinimumSize(new Dimension(50, 22));
        f.setPreferredSize(new Dimension(150, 22));
        return f;
    }

    /**
     * Creates a horizontal scroll pane for metadata tabs to prevent layout
     * overflow.
     *
     * @param comp The component to wrap.
     * @return The configured JScrollPane.
     */
    private JScrollPane createHScrollPane(JComponent comp) {
        JScrollPane sp = new JScrollPane(comp);
        sp.setBorder(BorderFactory.createEmptyBorder());
        sp.setVerticalScrollBarPolicy(JScrollPane.VERTICAL_SCROLLBAR_NEVER);
        sp.setHorizontalScrollBarPolicy(JScrollPane.HORIZONTAL_SCROLLBAR_AS_NEEDED);
        return sp;
    }

    /**
     * Atomically saves the content back to the resource.
     *
     * @param content The new text content to save.
     */
    private void saveContent(String content) {
        new SwingTask<Void>(agiPanel, "Saving Resource", () -> {
            log.info("Saving content to {}", currentResource);
            currentResource.write(content, "Manual save from UI");
            return null;
        }).start();
    }

    /**
     * Sets the resource to manage and initializes the dynamic viewer.
     *
     * @param res The one and only Anahata Resource
     */
    public void setResource(Resource res) {
        if (resourceListener != null) {
            resourceListener.unbind();
        }

        this.currentResource = res;

        // 1. Initial Cleanup
        if (activeViewer instanceof MediaViewerComponent mvc) {
            mvc.dispose();
        }
        viewerContainer.removeAll();
        actionPanel.removeAll();
        handleSectorContainer.removeAll();
        viewSectorContainer.removeAll();
        contentTabs.removeAll();

        if (res == null) {
            nameLabel.setText("No Resource Selected");
            revalidate();
            repaint();
            return;
        }

        // 2. Background Reload & UI Assembly
        new SwingTask<Void>(agiPanel, "Loading Resource", () -> {
            res.reloadIfNeeded();
            return null;
        }, done -> {
            //resource has changed
            if (this.currentResource != res) {
                log.info("Resource {} changed to {}, ejecting!", currentResource, res);
                return;
            }
            this.resourceListener = new EdtPropertyChangeListener(this, res, null, evt -> {
                String prop = evt.getPropertyName();
                if ("dirty".equals(prop) && Boolean.TRUE.equals(evt.getNewValue())) {
                    new SwingTask<Void>(agiPanel, "Reloading Resource: " + res.getName(), () -> {
                        res.reloadIfNeeded();
                        return null;
                    }, doneReload -> {
                        syncUiWithResource();
                    }, null, false).start();
                } else if ("lastLoadTimestamp".equals(prop)
                        || "providing".equals(prop)
                        || "role".equals(prop)
                        || "promptZonePreference".equals(prop)
                        || "refreshPolicy".equals(prop)) {
                    syncUiWithResource();
                }
            });
            assembleResourceUI();
        }, error -> {
            viewerContainer.add(new JLabel("<html><font color='red'><b>Failed to load resource:</b><br>" + error.getMessage() + "</font></html>"), BorderLayout.CENTER);
            updatePerspectives();
        }).start();

        // 3. Show Placeholder
        JLabel loadingLabel = new JLabel("Sensing Resource...", SwingConstants.CENTER);
        loadingLabel.setFont(loadingLabel.getFont().deriveFont(Font.ITALIC, 16f));
        viewerContainer.add(loadingLabel, BorderLayout.CENTER);
        contentTabs.addTab("Capabilities", viewerContainer);
    }

    /**
     * Orchestrates the high-fidelity UI assembly by selecting the appropriate
     * {@link ResourceUI} strategy and populating handles, views, and viewers.
     */
    private void assembleResourceUI() {
        if (currentResource == null) {
            return;
        }

        viewerContainer.removeAll();
        this.activeStrategy = ResourceUiRegistry.getInstance().getResourceUI();

        if (activeStrategy != null) {
            handleSectorContainer.removeAll();
            handleSectorContainer.add(activeStrategy.createHandlePanel(currentResource, agiPanel), BorderLayout.CENTER);

            viewSectorContainer.removeAll();
            viewSectorContainer.add(activeStrategy.createViewPanel(currentResource, agiPanel), BorderLayout.CENTER);

            this.activeViewer = activeStrategy.createContent(currentResource, agiPanel);

            if (activeViewer instanceof AbstractTextResourceViewer atv) {
                atv.setToolbarVisible(activeStrategy.canEdit(currentResource) && currentResource.isWritable());
                atv.setVerticalScrollEnabled(false);
                atv.setSaveAction(this::saveContent);
            }

            viewerContainer.add(activeViewer, BorderLayout.CENTER);
            actionPanel.removeAll();
            log.info("Populating actions for {}", currentResource);
            activeStrategy.populateActions(actionPanel, currentResource, agiPanel);
        }

        syncUiWithResource();
    }

    /**
     * Synchronizes the common metadata controls with the resource state.
     */
    private void syncUiWithResource() {
        if (currentResource == null || syncing) {
            return;
        }

        this.syncing = true;
        try {
            detailsPanel.setContextProvider(currentResource);
            nameLabel.setText(currentResource.getName());
            idField.setText(currentResource.getId());
            providingBox.setSelected(currentResource.isProviding());
            roleCombo.setSelectedItem(currentResource.getRole());
            zoneCombo.setSelectedItem(currentResource.getPromptZonePreference());
            updateZoneComboState();
            policyCombo.setSelectedItem(currentResource.getRefreshPolicy());

            if (handleSectorContainer.getComponentCount() > 0 && handleSectorContainer.getComponent(0) instanceof AbstractHandlePanel php) {
                php.refresh();
            }
            if (viewSectorContainer.getComponentCount() > 0 && viewSectorContainer.getComponent(0) instanceof AbstractViewPanel avp) {
                avp.refresh();
            }

            updatePerspectives();
        } finally {
            this.syncing = false;
        }

        revalidate();
        repaint();
    }

    /**
     * Updates the enabled state and tooltip of the prompt zone combo box based on the active role.
     */
    private void updateZoneComboState() {
        boolean isSystem = roleCombo.getSelectedItem() == ResourceRole.SYSTEM_INSTRUCTION;
        zoneCombo.setEnabled(!isSystem);
        if (isSystem) {
            zoneCombo.setToolTipText("Prompt Zone is not applicable when Resource Role is SYSTEM_INSTRUCTION (Zone 0)");
        } else {
            zoneCombo.setToolTipText(null);
        }
    }

    /**
     * Rebuilds the content tabs based on the resource capabilities.
     */
    private void updatePerspectives() {
        int selected = contentTabs.getSelectedIndex();
        boolean hasCapabilities = currentResource.getHandle().isTextual() || currentResource.getView() != null;

        // ARCHITECTURAL STABILITY: We only rebuild if the tab count or composition changed 
        // to prevent losing reference to actively rendering components.
        int expectedCount = hasCapabilities ? 2 : 1;
        if (contentTabs.getTabCount() != expectedCount) {
            contentTabs.removeAll();
            if (hasCapabilities) {
                contentTabs.addTab("Capabilities", viewerContainer);
            }
            contentTabs.addTab("Model perspective (RAG)", createModelPerspectiveComponent());
        } else {
            // Just refresh RAG content if it's the only one that changed dynamically
            int ragIndex = hasCapabilities ? 1 : 0;
            contentTabs.setComponentAt(ragIndex, createModelPerspectiveComponent());
        }

        if (selected >= 0 && selected < contentTabs.getTabCount()) {
            contentTabs.setSelectedIndex(selected);
        }

        contentTabs.refresh();
    }

    /**
     * Generates a "Model Perspective" using a {@link RagMessagePanel} to show
     * exactly how this resource is presented to the ASI during generation.
     *
     * @return The rendered model perspective component.
     */
    private JComponent createModelPerspectiveComponent() {
        JPanel container = new JPanel(new BorderLayout());
        JLabel loadingLabel = new JLabel("Generating Model Perspective...", SwingConstants.CENTER);
        loadingLabel.setFont(loadingLabel.getFont().deriveFont(Font.ITALIC, 16f));
        container.add(loadingLabel, BorderLayout.CENTER);

        // Snapshot current resource for thread safety
        final Resource resourceSnapshot = currentResource;

        new SwingTask<>(agiPanel, "Model Perspective: " + resourceSnapshot.getName(), () -> {
            RagMessage rawMsg = new RagMessage(agiPanel.getAgi());
            try {
                rawMsg.addTextPart(resourceSnapshot.getHeader());
                if (resourceSnapshot.getRole() == ResourceRole.SYSTEM_INSTRUCTION) {
                    resourceSnapshot.getSystemInstructions().forEach(rawMsg::addTextPart);
                } else {
                    resourceSnapshot.populateMessage(rawMsg);
                }
            } catch (Exception e) {
                rawMsg.addTextPart("**Error generating perspective:**\n" + ExceptionUtils.getStackTrace(e));
            }
            return rawMsg;
        }, rawMsg -> {
            if (currentResource != resourceSnapshot) {
                return; // Abort if resource changed
            }
            RagMessagePanel panel = new RagMessagePanel(agiPanel, rawMsg, false, false);
            panel.render();
            container.removeAll();
            container.add(panel, BorderLayout.CENTER);
            container.revalidate();
            container.repaint();
        }).start();

        return container;
    }
}
