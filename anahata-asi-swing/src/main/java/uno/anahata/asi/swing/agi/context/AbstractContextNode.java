/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.context;

import java.beans.PropertyChangeEvent;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Function;
import java.util.stream.Collectors;
import javax.swing.Icon;
import javax.swing.tree.TreePath;
import lombok.Getter;
import lombok.Setter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.event.PropertyChangeSource;
import uno.anahata.asi.agi.tool.spi.AbstractTool;
import uno.anahata.asi.agi.tool.spi.AbstractToolkit;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.icons.IconProvider;
import uno.anahata.asi.swing.internal.EdtPropertyChangeListener;
import uno.anahata.asi.swing.internal.SwingTask;

/**
 * The base class for all nodes in the hierarchical context tree.
 * <p>
 * This class provides a unified interface for the {@link ContextTreeTableModel}
 * to interact with different types of domain objects (Providers, Toolkits,
 * Tools) while maintaining a consistent JNDI-style view.
 * </p>
 * <p>
 * It implements a hierarchical token aggregation system and an
 * identity-preserving child synchronization mechanism to ensure UI stability
 * during refreshes.
 * </p>
 *
 * @author anahata
 * @param <T> The type of the underlying domain object wrapped by this node.
 */
@Getter
public abstract class AbstractContextNode<T> {

    /**
     * The parent agi panel.
     */
    protected final AgiPanel agiPanel;

    /**
     * The underlying domain object.
     */
    protected final T userObject;

    /**
     * Constructs a new AbstractContextNode and automatically binds to domain object events if applicable.
     *
     * @param agiPanel The parent agi panel.
     * @param userObject The underlying domain object.
     */
    public AbstractContextNode(AgiPanel agiPanel, T userObject) {
        this.agiPanel = agiPanel;
        this.userObject = userObject;
        bindToUserObjectEvents();
    }

    /**
     * Automatically binds an EDT-safe property change listener to the wrapped domain object
     * if it implements {@link PropertyChangeSource}.
     */
    public void bindToUserObjectEvents() {
        if (userObject instanceof PropertyChangeSource pcs) {
            new EdtPropertyChangeListener(agiPanel, pcs, null, this::onUserObjectPropertyChange);
        }
    }

    /**
     * Reacts to property changes fired on the wrapped domain object without
     * blocking the Swing Event Dispatch Thread (EDT).
     * <p>
     * When {@code "childrenProviders"} changes, refreshes the child branch
     * structure on the EDT and triggers a background token pass. For all other
     * property updates, immediately updates status and dispatches
     * {@link #bubbleUpTotals()} asynchronously.</p>
     *
     * @param evt The property change event from the domain object.
     */
    protected void onUserObjectPropertyChange(PropertyChangeEvent evt) {
        if ("childrenProviders".equals(evt.getPropertyName())) {
            ContextTreeTableModel model = (ContextTreeTableModel) agiPanel.getContextPanel().getTreeTable().getTreeTableModel();
            model.refreshBranch(this);
            agiPanel.getContextPanel().refreshTokens(null);
            return;
        }
        updateStatus();
        agiPanel.getContextPanel().getTreeTable().repaint();
        scheduleBubbleUpTotals();
    }

    /**
     * Schedules a coalesced background {@link SwingTask} to execute
     * {@link #bubbleUpTotals()} off the EDT and notify the tree table model
     * upon completion.
     */
    protected void scheduleBubbleUpTotals() {
        if (!recalculatingTokens.compareAndSet(false, true)) {
            return;
        }
        new SwingTask<Void>(agiPanel, "Updating Context Tokens", () -> {
            try {
                bubbleUpTotals();
            } finally {
                recalculatingTokens.set(false);
            }
            return null;
        }, v -> {
            ContextTreeTableModel model = (ContextTreeTableModel) agiPanel.getContextPanel().getTreeTable().getTreeTableModel();
            model.notifyPathChanged(this);
            agiPanel.getContextPanel().getTreeTable().repaint();
        }, null, false).start();
    }
    /**
     * The parent node in the context tree hierarchy.
     */
    @Setter
    protected AbstractContextNode<?> parent;

    /**
     * The cached list of child nodes.
     */
    protected List<AbstractContextNode<?>> children;

    /**
     * Cached instruction token count (including children).
     */
    protected int instructionsTokens;
    /**
     * Cached declaration token count (including children).
     */
    protected int declarationsTokens;
    /**
     * Cached history token count (including children).
     */
    protected int historyTokens;
    /**
     * Cached RAG token count (including children).
     */
    protected int ragTokens;
    /**
     * Cached status string.
     */
    protected String status;

    /**
     * Coalescing guard preventing overlapping background token recalculations on rapid domain property events.
     */
    private final AtomicBoolean recalculatingTokens = new AtomicBoolean(false);
    /**
     * Gets the parent agi session.
     *
     * @return The agi session.
     */
    public Agi getAgi() {
        return agiPanel.getAgi();
    }

    /**
     * Gets the human-readable display name for this node.
     *
     * @return The name to be displayed in the tree.
     */
    public abstract String getName();

    /**
     * Gets a detailed description of the node's purpose or content.
     *
     * @return The description string.
     */
    public abstract String getDescription();

    /**
     * Gets the list of child nodes for this node. Implementation details:
     * Returns the cached child list, initializing it via {@link #refresh()} if
     * necessary.
     *
     * @return A list of child AbstractContextNodes.
     */
    public final List<AbstractContextNode<?>> getChildren() {
        if (children == null) {
            refresh();
        }
        return children;
    }

    /**
     * Constructs the Swing TreePath from the root down to this node.
     *
     * @return The complete TreePath representing this node's location.
     */
    public TreePath getTreePath() {
        List<Object> path = new ArrayList<>();
        AbstractContextNode<?> curr = this;
        while (curr != null) {
            path.add(0, curr);
            curr = curr.getParent();
        }
        return new TreePath(path.toArray());
    }

    /**
     * Refreshes the node's state, including its child list and token counts.
     * <p>
     * This method implements an identity-preserving synchronization logic: it
     * updates the child list by reusing existing node instances for domain
     * objects that are still present.
     * </p>
     */
    public final void refresh() {
        // 1. Sync Children (Identity-preserving structure sync)
        List<?> newChildObjects = fetchChildObjects();
        if (newChildObjects == null || newChildObjects.isEmpty()) {
            this.children = Collections.emptyList();
        } else {
            Map<Object, AbstractContextNode<?>> currentNodes = (children == null) ? Collections.emptyMap()
                    : children.stream().collect(Collectors.toMap(AbstractContextNode::getUserObject, Function.identity(), (a, b) -> a));

            List<AbstractContextNode<?>> syncedChildren = new ArrayList<>();
            for (Object obj : newChildObjects) {
                AbstractContextNode<?> node = currentNodes.get(obj);
                if (node == null) {
                    node = createChildNode(obj);
                }
                if (node != null) {
                    node.setParent(this);
                    node.refresh(); // Recursive structure refresh
                    syncedChildren.add(node);
                }
            }
            this.children = syncedChildren;
        }

        updateStatus();
    }

    /**
     * Recursively recalculates token counts and status for this node and its
     * descendants. This method is designed to be called from a background
     * thread via SwingTask.
     */
    public final void refreshData() {
        // 1. Refresh children first (Post-order traversal for correct aggregation)
        for (AbstractContextNode<?> child : getChildren()) {
            child.refreshData();
        }

        // 2. Reset and Calculate Local State
        this.instructionsTokens = 0;
        this.declarationsTokens = 0;
        this.historyTokens = 0;
        this.ragTokens = 0;

        calculateLocalTokens();

        // 3. Aggregate Child Tokens
        for (AbstractContextNode<?> child : getChildren()) {
            this.instructionsTokens += child.getInstructionsTokens();
            this.declarationsTokens += child.getDeclarationsTokens();
            this.historyTokens += child.getHistoryTokens();
            this.ragTokens += child.getRagTokens();
        }

        updateStatus();
    }

    /**
     * Recalculates local tokens for this node, re-aggregates child totals,
     * and bubbles the updated counts up through its ancestor chain without
     * triggering a full-tree recalculation pass.
     */
    public final void bubbleUpTotals() {
        this.instructionsTokens = 0;
        this.declarationsTokens = 0;
        this.historyTokens = 0;
        this.ragTokens = 0;

        calculateLocalTokens();

        for (AbstractContextNode<?> child : getChildren()) {
            this.instructionsTokens += child.getInstructionsTokens();
            this.declarationsTokens += child.getDeclarationsTokens();
            this.historyTokens += child.getHistoryTokens();
            this.ragTokens += child.getRagTokens();
        }

        updateStatus();

        if (parent != null) {
            parent.bubbleUpTotals();
        }
    }

    /**
     * Fetches the current list of domain objects that should be represented as
     * children of this node.
     *
     * @return A list of domain objects.
     */
    protected abstract List<?> fetchChildObjects();

    /**
     * Creates a new child node for the given domain object.
     *
     * @param userObject The domain object to wrap.
     * @return A new AbstractContextNode, or null if the object type is not
     * supported.
     */
    protected abstract AbstractContextNode<?> createChildNode(Object userObject);

    /**
     * Recalculates and caches the token counts and status for this node and all
     * its descendants.
     *
     * @deprecated Use {@link #refresh()} instead for a unified update.
     */
    @Deprecated
    public final void refreshTokens() {
        refresh();
    }

    /**
     * Calculates the token counts for this node's own content (excluding
     * children).
     */
    protected abstract void calculateLocalTokens();

    /**
     * Updates the status string for this node.
     */
    protected abstract void updateStatus();

    /**
     * Gets an optional icon for this node, delegating {@link ContextProvider}
     * instances to
     * {@link ContextProviderUiRegistry#resolveIcon(ContextProvider, AgiPanel, int)}
     * and tools/toolkits to the host {@link IconProvider}.
     *
     * @return The icon, or null if no specialized icon is available.
     */
    public Icon getIcon() {
        if (userObject instanceof AbstractTool<?, ?> tool) {
            IconProvider provider = agiPanel.getAgiConfig().getIconProvider();
            return provider != null ? provider.getIconFor(tool) : null;
        } else if (userObject instanceof AbstractToolkit<?> tk) {
            IconProvider provider = agiPanel.getAgiConfig().getIconProvider();
            return provider != null ? provider.getIconFor(tk) : null;
        } else if (userObject instanceof ContextProvider cp) {
            return ContextProviderUiRegistry.getInstance().resolveIcon(cp, agiPanel, 16);
        }
        return null;
    }

    /**
     * Checks if the underlying domain object is currently active in the
     * context.
     * <p>
     * Subclasses override this method to define their specific active-state
     * policy, allowing for clean, polymorphic evaluation without dirty
     * instanceof chains.
     * </p>
     *
     * @return {@code true} if active, {@code false} otherwise.
     */
    public abstract boolean isActive();

    /**
     * {@inheritDoc} Equality is based on the underlying userObject and the node
     * class.
     */
    @Override
    public boolean equals(Object o) {
        if (this == o) {
            return true;
        }
        if (o == null || getClass() != o.getClass()) {
            return false;
        }
        AbstractContextNode<?> that = (AbstractContextNode<?>) o;
        return userObject.equals(that.userObject);
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public int hashCode() {
        return userObject.hashCode();
    }

    /**
     * {@inheritDoc} Returns the display name of the node.
     */
    @Override
    public String toString() {
        return getName();
    }
}
