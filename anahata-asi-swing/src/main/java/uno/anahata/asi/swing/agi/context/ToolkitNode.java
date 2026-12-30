/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.swing.agi.context;

import java.util.ArrayList;
import java.util.List;
import javax.swing.Icon;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.tool.spi.AbstractToolkit;
import uno.anahata.asi.swing.agi.AgiPanel;
import uno.anahata.asi.swing.toolkit.render.ToolkitUiRegistry;

/**
 * A context tree node representing an {@link AbstractToolkit}.
 * <p>
 * This node provides a simplified hierarchy with two primary children: 1.
 * "Context": The toolkit's internal context provider (if applicable). 2.
 * "Tools": A container node for all individual tools.
 * </p>
 *
 * @author anahata
 */
public class ToolkitNode extends AbstractContextNode<AbstractToolkit<?>> {

    /**
     * Constructs a new ToolkitNode.
     *
     * @param agiPanel The parent agi panel.
     * @param userObject The toolkit to wrap.
     */
    public ToolkitNode(AgiPanel agiPanel, AbstractToolkit<?> userObject) {
        super(agiPanel, userObject);
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String getName() {
        return userObject.getName();
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String getDescription() {
        return userObject.getDescription();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Delegates to {@link ToolkitUiRegistry} so toolkits with registered UI strategies
     * display their state-aware icons directly in the Context tree.
     * </p>
     */
    @Override
    public Icon getIcon() {
        return ToolkitUiRegistry.getInstance().getIcon(userObject, 16);
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected List<?> fetchChildObjects() {
        List<Object> objects = new ArrayList<>();

        // 1. The toolkit's context provider implementation (if any)
        ContextProvider cp = userObject.getContextProvider();
        if (cp != null) {
            objects.add(cp);
        }

        // 2. The tools container (The toolkit itself acts as the domain object for tools)
        objects.add(userObject);

        return objects;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected AbstractContextNode<?> createChildNode(Object obj) {
        if (obj instanceof ContextProvider cp) {
            return new ContextProviderNode(agiPanel, cp) {
                @Override
                public String getName() {
                    return "Context";
                }
            };
        } else if (obj instanceof AbstractToolkit<?> tk) {
            return new ToolsNode(agiPanel, tk);
        }
        return null;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void calculateLocalTokens() {
        // Toolkit tokens are aggregated from ToolsNode and ProviderNode
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean isActive() {
        return userObject.isEnabled() && userObject.getToolManager().isEffectivelyProviding();
    }

    /**
     * {@inheritDoc}
     */
    @Override
    protected void updateStatus() {
        if (!userObject.isEnabled()) {
            this.status = "Disabled";
        } else if (!userObject.getToolManager().isEffectivelyProviding()) {
            this.status = "Disabled (Inherited)";
        } else {
            this.status = "Enabled";
        }
    }
}
