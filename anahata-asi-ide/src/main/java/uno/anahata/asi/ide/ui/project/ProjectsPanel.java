/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.ui.project;

import java.awt.BorderLayout;
import java.awt.FlowLayout;
import java.beans.PropertyChangeEvent;
import java.io.File;
import java.util.ArrayList;
import java.util.List;
import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JFileChooser;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import lombok.extern.slf4j.Slf4j;
import net.miginfocom.swing.MigLayout;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.swing.toolkit.render.AbstractToolkitRenderer;
import uno.anahata.asi.ide.tools.project.AbstractProjects;
import uno.anahata.asi.ide.tools.project.context.AbstractProjectContextProvider;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.internal.SwingTask;

/**
 * Custom toolkit UI renderer for {@link AbstractProjects}.
 * <p>
 * Displays the workspace-wide default project structure granularity scope,
 * allowing the user to configure default structure detail settings inherited by
 * all open project context providers.
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ProjectsPanel extends AbstractToolkitRenderer<AbstractProjects> {

    /**
     * Checkbox toggling automatic synchronization between this AGI session and
     * all currently open IDE projects.
     */
    private JCheckBox autoSyncCheckbox;
    private ProjectStructureScopePanel scopePanel;

    /**
     * Reentrancy guard preventing feedback loops during programmatic UI
     * updates.
     */
    private boolean adjusting = false;

    /**
     * Constructs a new ProjectsPanel.
     */
    public ProjectsPanel() {
        super();
    }

    @Override
    protected void onBind() {
        removeAll();
        setLayout(new BorderLayout(0, 8));
        AbstractProjects toolkit = getAnahataToolkit();

        // 1. Project Context Management Section
        JPanel syncSection = new JPanel(new MigLayout("fillx, insets 6", "[grow,fill]", "[]6[]"));
        syncSection.setOpaque(false);
        syncSection.setBorder(BorderFactory.createTitledBorder("Project Context Management"));

        autoSyncCheckbox = new JCheckBox("Auto-sync with open IDE projects");
        autoSyncCheckbox.setOpaque(false);
        autoSyncCheckbox.setToolTipText("When enabled, automatically mirrors all currently open IDE projects (adding newly opened ones and removing closed ones). When disabled, projects are managed explicitly and can include closed projects on disk.");
        autoSyncCheckbox.setSelected(toolkit.isAutoSyncOpenProjects());
        autoSyncCheckbox.addActionListener(e -> {
            if (!adjusting) {
                boolean enabled = autoSyncCheckbox.isSelected();
                new SwingTask<Void>(getAgiPanel(), enabled ? "Syncing Open Projects" : "Disabling Project Auto-Sync", () -> {
                    toolkit.setAutoSyncOpenProjects(enabled);
                    return null;
                }, done -> {
                }).start();
            }
        });
        syncSection.add(autoSyncCheckbox, "wrap");

        JPanel buttonRow = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 0));
        buttonRow.setOpaque(false);

        JButton addOpenBtn = new JButton("Add Open Projects");
        addOpenBtn.setToolTipText("Attach all currently open IDE projects to this AGI session in a single batch");
        addOpenBtn.addActionListener(e -> {
            new SwingTask<Void>(getAgiPanel(), "Adding Open Projects to Context", () -> {
                List<String> openPaths = toolkit.getOpenProjects();
                if (!openPaths.isEmpty()) {
                    toolkit.addProjectsToContext(openPaths);
                }
                return null;
            }, done -> {
            }).start();
        });
        buttonRow.add(addOpenBtn);

        JButton addFolderBtn = new JButton("Add Project Folder...");
        addFolderBtn.setToolTipText("Attach any project directory on disk (including closed NetBeans projects) without opening it in the IDE");
        addFolderBtn.addActionListener(e -> {
            JFileChooser chooser = new JFileChooser();
            chooser.setDialogTitle("Select Project Directory to Attach");
            chooser.setFileSelectionMode(JFileChooser.DIRECTORIES_ONLY);
            chooser.setMultiSelectionEnabled(true);
            if (chooser.showOpenDialog(this) == JFileChooser.APPROVE_OPTION) {
                File[] selected = chooser.getSelectedFiles();
                if (selected == null || selected.length == 0) {
                    File single = chooser.getSelectedFile();
                    selected = single != null ? new File[]{single} : new File[0];
                }
                List<String> paths = new ArrayList<>();
                for (File f : selected) {
                    paths.add(f.getAbsolutePath());
                }
                if (!paths.isEmpty()) {
                    new SwingTask<Void>(getAgiPanel(), "Adding Project(s) to Context", () -> {
                        toolkit.addProjectsToContext(paths);
                        return null;
                    }, done -> {
                    }, ex -> ExceptionDialog.show(this, "Add Project Folder", "Could not attach selected project folder(s).", ex), false).start();
                }
            }
        });
        buttonRow.add(addFolderBtn);

        JButton clearAllBtn = new JButton("Remove All");
        clearAllBtn.setToolTipText("Permanently remove all attached projects (and their anahata.md files) from this AGI session");
        clearAllBtn.addActionListener(e -> {
            List<String> attached = new ArrayList<>();
            for (ContextProvider cp : toolkit.getChildrenProviders()) {
                if (cp instanceof AbstractProjectContextProvider pcp) {
                    attached.add(pcp.getProjectPath());
                }
            }
            if (attached.isEmpty()) {
                JOptionPane.showMessageDialog(this, "No projects are currently attached to this session.", "Projects", JOptionPane.INFORMATION_MESSAGE);
                return;
            }
            new SwingTask<Void>(getAgiPanel(), "Removing All Projects from Context", () -> {
                toolkit.removeProjectsFromContext(attached);
                return null;
            }, done -> {
            }, ex -> ExceptionDialog.show(this, "Remove All Projects", "Failed to remove attached projects.", ex), false).start();
        });
        buttonRow.add(clearAllBtn);

        syncSection.add(buttonRow);
        add(syncSection, BorderLayout.NORTH);

        // 2. Default Project Structure Scope Section
        JPanel scopeWrapper = new JPanel(new BorderLayout());
        scopeWrapper.setOpaque(false);
        scopeWrapper.setBorder(BorderFactory.createTitledBorder("Default Project Structure Scope"));
        scopePanel = new ProjectStructureScopePanel(toolkit.getDefaultScope());
        scopePanel.setOnScopeChanged(newScope -> {
            log.info("Updating workspace-wide default ProjectStructureScope: {}", newScope);
            toolkit.setDefaultScope(newScope);
        });
        scopeWrapper.add(scopePanel, BorderLayout.CENTER);
        add(scopeWrapper, BorderLayout.CENTER);

        revalidate();
        repaint();
    }

    @Override
    public void propertyChange(PropertyChangeEvent evt) {
        AbstractProjects toolkit = getAnahataToolkit();
        if ("defaultScope".equals(evt.getPropertyName()) && scopePanel != null) {
            scopePanel.setScope(toolkit.getDefaultScope());
        } else if ("autoSyncOpenProjects".equals(evt.getPropertyName()) && autoSyncCheckbox != null) {
            adjusting = true;
            try {
                autoSyncCheckbox.setSelected(toolkit.isAutoSyncOpenProjects());
            } finally {
                adjusting = false;
            }
        }
    }
}
