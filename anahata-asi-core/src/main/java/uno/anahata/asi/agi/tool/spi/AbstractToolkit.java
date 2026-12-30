/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.tool.spi;

import uno.anahata.asi.agi.tool.ToolPermission;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.tool.ToolManager;

/**
 * Represents a collection of related tools, parsed from a single Java class.
 * This is the core domain model for a "toolkit".
 *
 * @author anahata-gemini-pro-2.5
 * @param <T> The specific type of AbstractTool contained in this toolkit.
 */
@Getter
public abstract class AbstractToolkit<T extends AbstractTool<?,?>> {
    /** The parent ToolManager that manages this toolkit. */
    @NonNull
    protected final ToolManager toolManager;
    
    /** The name of the toolkit. */
    protected String name;
    
    /** A description of the toolkit's purpose. */
    protected String description;
    
    /** The default maximum depth policy for tools in this toolkit. */
    @Setter
    protected int defaultMaxDepth = -1;

    /** Whether the toolkit is currently enabled. */
    @Setter
    protected boolean enabled = true;
    
    /**
     * Constructs a new AbstractToolkit.
     * 
     * @param toolManager The parent ToolManager.
     */
    protected AbstractToolkit(@NonNull ToolManager toolManager) {
        this.toolManager = toolManager;
    }
    
    /**
     * Gets all tools declared within this toolkit, regardless of their permission status.
     * @return The complete list of tools.
     */
    public abstract List<T> getAllTools();
    
    /**
     * Gets a list of tools that are allowed to be presented to the model.
     * This filters out tools that have a permanent {@link ToolPermission#DENY} permission
     * and also returns an empty list if the entire toolkit is disabled.
     * 
     * @return A filtered list of allowed tools.
     */
    public List<T> getAllowedTools() {
        if (!enabled) {
            return Collections.emptyList();
        }
        return getAllTools().stream()
                .filter(tool -> tool.getPermission() != ToolPermission.DENY)
                .collect(Collectors.toList());
    }
    
    /**
     * Gets a list of tools that are allowed to be presented to the model.
     * This filters out tools that have a permanent {@link ToolPermission#DENY} permission
     * and also returns an empty list if the entire toolkit is disabled.
     * 
     * @return A filtered list of allowed tools.
     */
    public List<T> getDisabledTools() {
        if (!enabled) {
            return getAllTools();
        }
        return getAllTools().stream()
                .filter(tool -> tool.getPermission() == ToolPermission.DENY)
                .collect(Collectors.toList());
    }

    /**
     * Calculates the total token count of this toolkit on-the-fly by aggregating
     * the cached token counts of all its contained tools.
     * @return The total token count for the entire toolkit.
     */
    public int getTokenCount() {
        int totalTokens = 0;
        for (AbstractTool<?, ?> tool : getAllTools()) {
            totalTokens += tool.getTokenCount();
        }
        return totalTokens;
    }
    
    /**
     * If this toolkit provides additional context.
     * 
     * @return the context provider if any.
     */
    public abstract ContextProvider getContextProvider();

    /**
     * Performs one-time setup after the toolkit is registered.
     */
    public void initialize() {
        // Subclasses can override
    }

    /**
     * Performs logic after the session has been activated and bound to the environment.
     * Subclasses should override this to perform one-time setup that requires the 
     * entire session graph to be available.
     */
    public void postActivate() {
        // Subclasses can override
    }

    /**
     * Releases any runtime resources held by this toolkit when the owning Agi
     * session shuts down or is disposed.
     */
    public void shutdown() {
        // Subclasses can override
    }
}
