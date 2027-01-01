/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.swing.agi.context;

import java.util.List;
import javax.swing.Icon;
import javax.swing.JPanel;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.swing.agi.AgiPanel;

/**
 * Universal UI strategy interface for a specific context provider type.
 * <p>
 * Encapsulates the visual presentation of a context provider across both the Context explorer
 * tree node (left pane) and its specialized detail panel (right pane), providing a clean,
 * decoupled, and non-invasive extension point for provider authors.
 * </p>
 *
 * @param <T> The strongly-typed context provider class.
 * @author anahata
 */
public interface ContextProviderUI<T extends ContextProvider> {

    /**
     * Creates a specialized context tree node for this provider,
     * or returns {@code null} to use the default {@link ContextProviderNode}.
     *
     * @param agiPanel The active parent AGI panel.
     * @param provider The strongly-typed context provider instance.
     * @return A specialized context node, or null for default.
     */
    default AbstractContextNode<?> createNode(AgiPanel agiPanel, T provider) {
        return null;
    }

    /**
     * Creates the specialized detail panel for this provider,
     * or returns {@code null} if this provider has no custom panel.
     *
     * @param provider The strongly-typed context provider instance.
     * @param contextPanel The active parent ContextPanel.
     * @return A custom JPanel, or null if no custom panel.
     */
    default JPanel createPanel(T provider, ContextPanel contextPanel) {
        return null;
    }

    /**
     * Returns an optional icon representing this context provider at the
     * requested square dimension (for use in the Context Explorer tree and
     * standalone inspection frames), or {@code null} to fall back to default
     * resolution.
     *
     * @param provider The strongly-typed context provider instance.
     * @param iconSize The nominal square icon dimension in pixels.
     * @param agiPanel The active parent AGI panel.
     * @return A provider-specific icon, or {@code null} if none is provided.
     */
    default Icon getIcon(T provider, AgiPanel agiPanel, int iconSize) {
        return null;
    }

    /**
     * Indicates whether the given context provider can be explicitly removed
     * from the active AGI session context (distinct from merely toggling
     * {@code providing = false}).
     *
     * @param provider The strongly-typed context provider instance.
     * @return {@code true} if the provider supports explicit removal from
     * context.
     */
    default boolean isRemovable(T provider) {
        return false;
    }

    /**
     * Removes one or more providers of this type from the active AGI session
     * context in a single batched pass.
     *
     * @param contextPanel The parent ContextPanel initiating the removal.
     * @param providers The strongly-typed context providers to remove.
     */
    default void removeProviders(List<T> providers, ContextPanel contextPanel) {
        // Default: not removable
    }

    /**
     * Optionally applies a batched {@code providing} update across multiple
     * providers of this type (e.g. consolidating {@code anahata.md}
     * synchronization across 15 projects into a single event).
     *
     * @param providing The desired {@code providing} state.
     * @param contextPanel The parent ContextPanel initiating the toggle.
     * @param providers The strongly-typed context providers to update.
     * @return {@code true} if handled atomically; {@code false} to fall back to
     * individual {@link ContextProvider#setProviding(boolean)} calls.
     */
    default boolean setProvidingBatch(List<T> providers, boolean providing, ContextPanel contextPanel) {
        return false;
    }
}
