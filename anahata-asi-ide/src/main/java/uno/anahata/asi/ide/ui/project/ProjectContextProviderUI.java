/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.ui.project;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.swing.JPanel;
import uno.anahata.asi.ide.tools.project.AbstractProjects;
import uno.anahata.asi.ide.tools.project.context.AbstractProjectContextProvider;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.context.AbstractContextNode;
import uno.anahata.asi.swing.agi.context.ContextPanel;
import uno.anahata.asi.swing.agi.context.ContextProviderUI;
import uno.anahata.asi.swing.components.ExceptionDialog;
import uno.anahata.asi.swing.internal.SwingTask;

/**
 * Universal UI strategy for {@link AbstractProjectContextProvider} instances.
 * <p>
 * Manages the creation of the {@link ProjectContextProviderNode} for the context tree
 * and the {@link ProjectContextProviderPanel} for scope override configuration.
 * </p>
 *
 * @author anahata
 */
public class ProjectContextProviderUI implements ContextProviderUI<AbstractProjectContextProvider> {

    @Override
    public AbstractContextNode<?> createNode(AgiPanel agiPanel, AbstractProjectContextProvider provider) {
        return new ProjectContextProviderNode(agiPanel, provider);
    }

    @Override
    public JPanel createPanel(AbstractProjectContextProvider provider, ContextPanel contextPanel) {
        ProjectContextProviderPanel panel = new ProjectContextProviderPanel();
        return panel.createProviderPanel(provider, contextPanel);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Top-level project context providers attached directly to
     * {@link AbstractProjects} can be explicitly removed from the AGI session
     * context.</p>
     *
     * @param provider The project context provider to check.
     * @return {@code true} for root project context providers.
     */
    @Override
    public boolean isRemovable(AbstractProjectContextProvider provider) {
        return provider != null && provider.getParentProvider() instanceof AbstractProjects;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Delegates multi-project removal off-EDT to
     * {@link AbstractProjects#removeProjectsFromContext(List)} in one single
     * atomic batch.</p>
     *
     * @param contextPanel The parent ContextPanel.
     * @param providers The project context providers to remove.
     */
    @Override
    public void removeProviders(List<AbstractProjectContextProvider> providers, ContextPanel contextPanel) {
        Map<AbstractProjects, List<String>> byToolkit = new LinkedHashMap<>();
        for (AbstractProjectContextProvider pcp : providers) {
            if (pcp.getProjectsToolkit() != null) {
                byToolkit.computeIfAbsent(pcp.getProjectsToolkit(), k -> new ArrayList<>()).add(pcp.getProjectPath());
            }
        }
        if (byToolkit.isEmpty()) {
            return;
        }
        new SwingTask<Void>(contextPanel.getAgiPanel(), "Removing Project(s) from Context", () -> {
            for (var entry : byToolkit.entrySet()) {
                entry.getKey().removeProjectsFromContext(entry.getValue());
            }
            return null;
        }, done -> {
        }, ex -> ExceptionDialog.show(contextPanel, "Remove Project from Context", "Failed to remove selected project(s) from context.", ex), false).start();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Delegates multi-project providing toggles off-EDT to
     * {@link AbstractProjects#setProjectsProviding(List, boolean)} so all
     * {@code anahata.md} changes consolidate into one single
     * {@code ResourceManager} event.</p>
     *
     * @param providing The desired providing state.
     * @param contextPanel The parent ContextPanel.
     * @param providers The project context providers to toggle.
     * @return {@code true} when handled atomically via
     * {@link AbstractProjects}.
     */
    @Override
    public boolean setProvidingBatch(List<AbstractProjectContextProvider> providers, boolean providing, ContextPanel contextPanel) {
        Map<AbstractProjects, List<String>> byToolkit = new LinkedHashMap<>();
        for (AbstractProjectContextProvider pcp : providers) {
            if (pcp.getProjectsToolkit() != null) {
                byToolkit.computeIfAbsent(pcp.getProjectsToolkit(), k -> new ArrayList<>()).add(pcp.getProjectPath());
            }
        }
        if (byToolkit.isEmpty()) {
            return false;
        }
        new SwingTask<Void>(contextPanel.getAgiPanel(), providing ? "Enabling Project Context(s)" : "Pausing Project Context(s)", () -> {
            for (var entry : byToolkit.entrySet()) {
                entry.getKey().setProjectsProviding(entry.getValue(), providing);
            }
            return null;
        }, done -> contextPanel.refresh(false)).start();
        return true;
    }
}
