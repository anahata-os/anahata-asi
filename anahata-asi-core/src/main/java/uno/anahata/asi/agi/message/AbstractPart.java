/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.message;

import java.util.Objects;
import lombok.AccessLevel;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.AgiConfig;
import uno.anahata.asi.internal.TextUtils;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;
import uno.anahata.asi.agi.provider.AbstractModel;

/**
 * The foundational component of an {@link AbstractMessage}, representing a 
 * discrete block of multimodal content.
 * <p>
 * This class is central to the V2 context management system, implementing 
 * self-contained logic for intelligent, depth-based pruning and explicit 
 * pinning. It maintains its own token count and environmental awareness 
 * through its parent message.
 * </p>
 *
 * @author anahata
 */
@Getter
@Setter
public abstract class AbstractPart extends BasicPropertyChangeSource {
    
    /**
     * A unique, sequential identifier assigned to this part when it is added to
     * a agi.
     */
    @Setter(AccessLevel.NONE)
    private long sequentialId;

    /**
     * If an AI provider produced this part and assigned an Id to it (e.g. an openai item id).
     * 
     */
    private String providerId;

    /**
     * A backward reference to the Message that contains this part.
     */
    private AbstractMessage message;

    /**
     * The pruning and pinning state of this part.
     */
    private PruningState pruningState = PruningState.AUTO;
    
    /**
     * An optional reason for why this part was pruned.
     */
    private String prunedReason;

    /**
     * An explicit, instance-level override for the maximum depth this
     * part should remain in the active context. If {@code null}, the effective
     * value is determined by the part type's default, resolved via the
     * {@link #getDefaultMaxDepth()} template method.
     */
    private Integer maxDepth = null;

    /**
     * The cached token count of this part under the currently selected model.
     * A value of null indicates that the token cost needs to be lazily recalculated.
     */
    private Integer tokenCount = null;

    /**
     * Persistent UI state indicating if this part's panel is expanded in the conversation view.
     */
    private boolean expanded = true;

    /**
     * Constructs a new AbstractPart.
     * 
     * @param message The parent message.
     */
    public AbstractPart(@NonNull AbstractMessage message) {
        // We only assign the message reference here. Concrete leaf classes are 
        // responsible for calling message.addPart(this) as the very last step 
        // of their constructors to ensure they are fully initialized before 
        // being published to UI listeners.
        this.message = message;
    }
    
    /**
     * Assigns the unique sequential ID for this part and immediately flushes
     * any constructor-buffered off-heap thought signature to disk.
     *
     * @param sequentialId The monotonically increasing part ID.
     */
    public void setSequentialId(long sequentialId) {
        this.sequentialId = sequentialId;
        if (sequentialId > 0 && this instanceof ThoughtSignature ts) {
            ts.flushPendingThoughtSignature();
        }
    }

    /**
     * Sets the pruning state of this part and fires a property change event.
     * 
     * @param pruningState The new pruning state.
     */
    public void setPruningState(PruningState pruningState) {
        setPruningState(pruningState, null);
    }

    /**
     * Sets the pruning state of this part with an optional reason.
     * 
     * @param pruningState The new pruning state.
     * @param reason The reason for pruning.
     */
    public void setPruningState(PruningState pruningState, String reason) {
        PruningState oldState = this.pruningState;
        if (oldState == pruningState && Objects.equals(this.prunedReason, reason)) {
            return;
        }
        this.pruningState = pruningState;
        this.prunedReason = reason;
        propertyChangeSupport.firePropertyChange("pruningState", oldState, pruningState);
        if (message != null) {
            message.onPartPruningStateChanged(this, oldState, pruningState);
        }
    }

    /**
     * Sets the token count and fires a property change event.
     * 
     * @param tokenCount The new token count.
     */
    public void setTokenCount(int tokenCount) {
        Integer oldTokenCount = this.tokenCount;
        if (oldTokenCount != null && oldTokenCount == tokenCount) {
            return;
        }
        this.tokenCount = tokenCount;
        propertyChangeSupport.firePropertyChange("tokenCount", oldTokenCount != null ? oldTokenCount : 0, tokenCount);
    }

    /**
     * Retrieves the cached token count for this part.
     * If the value has not yet been calculated (is null), it triggers an on-the-fly
     * calculation using the active model's tokenizer.
     * @return The calculated token count, or 0 if no model is active.
     */
    public int getTokenCount() {
        if (tokenCount == null) {
            calculateTokenCount();
        }
        return tokenCount != null ? tokenCount : 0;
    }

    /**
     * Performs the lazy, model-specific token calculation for this part.
     * This is implemented by subclasses to perform the actual calculation.
     */
    protected abstract void calculateTokenCount();

    /**
     * Resets the cached token count, forcing a lazy, background recalculation
     * on the next call to getTokenCount().
     */
    public void resetTokenCount() {
        this.tokenCount = null;
    }
    /**
     * Sets the expanded state and fires a property change event.
     * 
     * @param expanded The new expanded state.
     */
    public void setExpanded(boolean expanded) {
        boolean oldExpanded = this.expanded;
        if (oldExpanded == expanded) {
            return;
        }
        this.expanded = expanded;
        propertyChangeSupport.firePropertyChange("expanded", oldExpanded, expanded);
    }

    /**
     * Removes this part from its parent message and severs the bidirectional link.
     * 
     * @throws IllegalStateException if the part is not attached to a message.
     */
    public void remove() {
        if (message == null) {
            throw new IllegalStateException("Cannot remove a part that is not attached to a message.");
        }
        message.removePart(this);
    }
    
    /**
     * Checks if this part is explicitly pinned.
     * 
     * @return {@code true} if the part is pinned.
     */
    public boolean isPinned() {
        return pruningState == PruningState.PINNED;
    }

    /**
     * Checks if this part is managed automatically.
     * 
     * @return {@code true} if the part is in AUTO state.
     */
    public boolean isAuto() {
        return pruningState == PruningState.AUTO;
    }

    /**
     * Checks if this part is explicitly pruned.
     * 
     * @return {@code true} if the part is PRUNED.
     */
    public boolean isPruned() {
        return pruningState == PruningState.PRUNED;
    }

    /**
     * Calculates the EFFECTIVE pruned state of this part. 
     * A part is effectively pruned if it was explicitly pruned or if its 
     * time-to-live has expired (while in AUTO state).
     *
     * @return {@code true} if the part is effectively pruned, {@code false} otherwise.
     */
    public boolean isEffectivelyPruned() {
        if (isPinned()) {
            return false;
        }
        if (isPruned()) {
            return true;
        }
        return isAuto() && getRemainingDepth() <= 0;
    }

    /**
     * Calculates the remaining depth before this part is auto-pruned.
     * 
     * @return The remaining depth, or a large positive number for indefinite retention.
     */
    public int getRemainingDepth() {
        int effectiveMaxDepth = getEffectiveMaxDepth();
        if (effectiveMaxDepth < 0) {
            return Integer.MAX_VALUE; // Indefinite
        }
        return message != null ? effectiveMaxDepth - message.getDepth() : effectiveMaxDepth;
    }

    /**
     * The definitive method for resolving the max depth policy for this part.
     * It follows the Template Method pattern, first checking for an explicit
     * instance-level override before falling back to the subclass-specific
     * default.
     * 
     * @return The effective maximum depth for this part.
     */
    public final int getEffectiveMaxDepth() {
        if (maxDepth != null) {
            return maxDepth;
        }
        return getDefaultMaxDepth();
    }

    /**
     * Template method hook for subclasses to provide their specific default
     * max depth policy. This is the fallback value used when no explicit
     * {@code maxDepth} is set on the instance.
     * 
     * @return The default maximum depth for this part type.
     */
    protected abstract int getDefaultMaxDepth();

    /**
     * Gets the parent agi session.
     * 
     * @return The agi session, or null if not attached to a message.
     */
    public Agi getAgi() {
        return message != null ? message.getAgi() : null;
    }

    /**
     * Gets the agi configuration.
     * 
     * @return The agi configuration, or null if not attached to a agi.
     */
    public AgiConfig getAgiConfig() {
        Agi agi = getAgi();
        return agi != null ? agi.getConfig() : null;
    }

    /**
     * Returns the content of the part as a simple string.
     * This is implemented by subclasses.
     * 
     * @return The text representation of the part.
     */
    public abstract String asText();

    /**
     * Returns a summarized string representation of the part's content to be 
     * used as a "Hint" when the part is effectively pruned. 
     * Defaults to a formatted version of {@link #asText()}.
     * 
     * @return The pruned hint string.
     */
    public String getPrunedHint() {
        return TextUtils.formatValue(asText());
    }

    /**
     * Creates a standardized text header containing metadata for this part.
     * This is used for in-band metadata injection to improve model self-awareness.
     * If the part is effectively pruned, it includes a descriptive hint to maintain
     * semantic context.
     * 
     * @return A formatted metadata header string.
     */
    public String createMetadataHeader() {
        StringBuilder sb = new StringBuilder();
        sb.append("[");
        String identity = getIdentityLabel();
        if (identity != null && !identity.isEmpty()) {
            sb.append(identity).append(" | ");
        }
        sb.append(String.format("Type: %s | Tokens: %d",
            getClass().getSimpleName(),
            getTokenCount()
        ));
        
        int rd = getRemainingDepth();
        if (rd != Integer.MAX_VALUE) {
            sb.append(" | Remaining Depth: ").append(rd);
        }
        
        appendMetadata(sb);

        sb.append(" | pruningState: ").append(pruningState);
        if (isAuto()) {
            sb.append(" | effectivelyPruned: ").append(isEffectivelyPruned());
        }
        
        sb.append(" | expanded: ").append(expanded);
        
        if (isEffectivelyPruned()) {
            sb.append(" | Hint: ").append(getPrunedHint());
        }
        
        sb.append("]");
        return sb.toString();
    }

    /**
     * Calculates the token count of the metadata header for this part.
     * 
     * @return The token count of the metadata header.
     */
    public int getMetadataTokenCount() {
        AbstractModel model = getAgi() != null ? getAgi().getSelectedModel() : null;
        return model != null ? model.countTokens(createMetadataHeader()) : 0;
    }

    /**
     * Calculates the total "effective" tokens contributed by this part.
     * <p>
     * If the part is effectively pruned, this returns only the metadata 
     * overhead; otherwise, it returns the full token count plus metadata.
     * </p>
     * 
     * @return The effective token count.
     */
    public int getEffectiveTokenCount() {
        int mc = getMetadataTokenCount();
        return isEffectivelyPruned() ? mc : (getTokenCount() + mc);
    }
    /**
     * Returns the identity label for the metadata header (e.g., "Part ID: 45").
     * 
     * @return The identity label.
     */
    protected String getIdentityLabel() {
        return "x-anahata-part-id: " + getSequentialId();
    }

    /**
     * Hook for subclasses to inject specialized metadata into the part header.
     * 
     * @param sb The StringBuilder building the header.
     */
    protected void appendMetadata(StringBuilder sb) {
        // Default implementation does nothing.
    }
}
