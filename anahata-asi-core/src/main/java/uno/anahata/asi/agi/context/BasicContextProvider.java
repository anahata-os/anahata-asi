/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.context;

import java.util.ArrayList;
import java.util.List;
import lombok.Getter;
import lombok.RequiredArgsConstructor;
import lombok.Setter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;

/**
 * A basic, reusable implementation of the {@link ContextProvider} interface
 * that provides the foundational logic for hierarchical context management.
 * <p>
 * It extends {@link BasicPropertyChangeSource} to support reactive UI bindings,
 * ensuring that changes to the provider's state are immediately reflected in
 * the context tree and details panels.
 * </p>
 *
 * @author anahata
 */
@Getter
@RequiredArgsConstructor
public class BasicContextProvider extends BasicPropertyChangeSource implements ContextProvider {

    /**
     * The unique identifier for this provider.
     */
    private final String id;

    /**
     * The human-readable name of this provider.
     */
    private final String name;

    /**
     * A detailed description of this provider's purpose.
     */
    private final String description;

    /**
     * Whether this provider is currently active. Defaults to true.
     */
    @Setter
    private boolean providing = true;

    /**
     * The parent provider in the hierarchy.
     */
    @Setter
    protected ContextProvider parent;

    /**
     * The list of immediate child providers.
     */
    protected final List<ContextProvider> children = new ArrayList<>();

    /**
     * The designated prompt zone preference for this provider's RAG content.
     * Defaults to AUTO.
     */
    private PromptZonePreference promptZonePreference = PromptZonePreference.AUTO;

    /**
     * {@inheritDoc}
     */
    @Override
    public PromptZonePreference getPromptZonePreference() {
        return promptZonePreference;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void setPromptZonePreference(PromptZonePreference preference) {
        PromptZonePreference old = this.promptZonePreference;
        if (old != preference) {
            this.promptZonePreference = preference;
            propertyChangeSupport.firePropertyChange("promptZonePreference", old, preference);
        }
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public List<ContextProvider> getChildrenProviders() {
        return children;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public ContextProvider getParentProvider() {
        return parent;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public void setParentProvider(ContextProvider parent) {
        this.parent = parent;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Resolves the parent AGI session by delegating up the context provider
     * hierarchy.
     * </p>
     */
    @Override
    public Agi getAgi() {
        return parent != null ? parent.getAgi() : null;
    }
}
