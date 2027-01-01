/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.ide.ui.project;

import java.beans.PropertyChangeEvent;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.agi.context.AbstractContextNode;
import uno.anahata.asi.swing.agi.context.ContextProviderNode;
import uno.anahata.asi.swing.agi.context.ContextTreeTableModel;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;
import uno.anahata.asi.ide.tools.project.context.AbstractProjectContextProvider;

/**
 * A specialized context tree node for {@link AbstractProjectContextProvider} instances.
 * <p>
 * Manages reactive updates when a project or module's granularity scope changes.
 * Dispatches heavy token recalculations (which may invoke VCS/Git operations)
 * to a background {@link SwingTask} to prevent blocking the Swing Event Dispatch Thread (EDT).
 * </p>
 *
 * @author anahata
 */
@Slf4j
public class ProjectContextProviderNode extends ContextProviderNode {


    /**
     * Constructs a new ProjectContextProviderNode.
     *
     * @param agiPanel The parent AgiPanel component governing listener
     * lifecycle.
     * @param userObject The project context provider to wrap.
     */
    public ProjectContextProviderNode(AgiPanel agiPanel, AbstractProjectContextProvider userObject) {
        super(agiPanel, userObject);
        new EdtPropertyChangeListener(agiPanel, userObject.getProjectsToolkit(), "defaultScope", evt -> {
            if (userObject.getScope() == null) {
                onProjectScopeChanged();
            }
        });
    }

    /**
     * {@inheritDoc}
     * <p>
     * Routes local {@code "projectStructureScope"} changes directly to
     * {@link #onProjectScopeChanged()} so cascading subtree recalculation runs
     * once on a background thread.</p>
     *
     * @param evt The property change event from the project context provider.
     */
    @Override
    protected void onUserObjectPropertyChange(PropertyChangeEvent evt) {
        if ("projectStructureScope".equals(evt.getPropertyName())) {
            onProjectScopeChanged();
            return;
        }
        super.onUserObjectPropertyChange(evt);
    }

    /**
     * Reacts to project structure scope changes on this project or module:
     * dispatches token recalculation to a background SwingTask (preventing
     * Git/VCS EDT lockups), cascades to child modules that inherit scope,
     * bubbles totals up to ancestors, and refreshes the tree table model.
     */
    private void onProjectScopeChanged() {
        new SwingTask<Void>(agiPanel, "Recalculating Project Tokens", () -> {
            refreshInheritedSubtree();
            bubbleUpTotals();
            return null;
        }, v -> {
            ContextTreeTableModel model = (ContextTreeTableModel) agiPanel.getContextPanel().getTreeTable().getTreeTableModel();
            model.notifyPathChanged(this);
            agiPanel.getContextPanel().getTreeTable().repaint();
        }, null, false).start();
    }

    /**
     * Recalculates local tokens for this project and cascades down to all child
     * module nodes that inherit their scope from this project.
     */
    public void refreshInheritedSubtree() {
        this.instructionsTokens = 0;
        this.declarationsTokens = 0;
        this.historyTokens = 0;
        this.ragTokens = 0;
        calculateLocalTokens();

        if (children != null) {
            for (AbstractContextNode<?> child : children) {
                if (child instanceof ProjectContextProviderNode pcpn) {
                    if (((AbstractProjectContextProvider) pcpn.getUserObject()).getScope() == null) {
                        pcpn.refreshInheritedSubtree();
                    }
                }
            }
        }
        updateStatus();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Ensures child project or module providers are instantiated as ProjectContextProviderNode.
     * </p>
     */
    @Override
    protected AbstractContextNode<?> createChildNode(Object obj) {
        if (obj instanceof AbstractProjectContextProvider apcp) {
            return new ProjectContextProviderNode(agiPanel, apcp);
        }
        return super.createChildNode(obj);
    }
}
