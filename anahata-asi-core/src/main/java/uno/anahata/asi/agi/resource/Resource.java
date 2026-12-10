/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.resource;

import uno.anahata.asi.agi.resource.view.ResourceView;
import uno.anahata.asi.agi.resource.view.MediaView;
import uno.anahata.asi.agi.resource.view.TextView;
import uno.anahata.asi.agi.resource.handle.ResourceHandle;
import java.io.IOException;
import java.time.Instant;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.UUID;
import lombok.Getter;
import lombok.Setter;
import lombok.extern.slf4j.Slf4j;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.context.ContextProvider;
import uno.anahata.asi.agi.context.PromptZonePreference;
import uno.anahata.asi.agi.event.BasicPropertyChangeSource;
import uno.anahata.asi.agi.message.RagMessage;
import uno.anahata.asi.agi.provider.AbstractModel;
import java.util.ArrayList;
import uno.anahata.asi.persistence.Rebindable;
import uno.anahata.asi.internal.TimeUtils;

/**
 * The Universal Resource Orchestrator.
 * <p>
 * Coordinates between a {@link ResourceHandle} (Source) and a
 * {@link ResourceView} (Interpreter). Implements {@link ContextProvider} for
 * seamless integration into the RAG pipeline.
 * </p>
 * <p>
 * <b>Reactivity:</b> This class extends {@link BasicPropertyChangeSource} to
 * provide live state synchronization to UI components and host-aware managers.
 * </p>
 *
 * @author anahata
 */
@Slf4j
@Getter
@Setter
public class Resource extends BasicPropertyChangeSource implements Rebindable, ContextProvider {

    /**
     * The parent AGI session this resource belongs to.
     * <p>
     * Bidirectional references are managed natively by the Kryo serialization
     * engine.
     * </p>
     */
    private Agi agi = null;
    /**
     * The immutable unique identifier for this resource instance.
     */
    private final String uuid = UUID.randomUUID().toString();

    /**
     * The source handle providing access to raw data and metadata.
     */
    private final ResourceHandle handle;

    /**
     * The interpreter view responsible for processing and presenting content.
     */
    private ResourceView view;

    /**
     * Policy for when to reload the content from the handle. Defaults to LIVE.
     */
    private RefreshPolicy refreshPolicy = RefreshPolicy.LIVE;

    /**
     * The functional role of this resource within the session. Defaults to WORKSPACE_CONTEXT.
     */
    private ResourceRole role = ResourceRole.WORKSPACE_CONTEXT;

    /**
     * The designated prompt zone preference for this resource when in WORKSPACE_CONTEXT role.
     * Defaults to AUTO.
     */
    private PromptZonePreference promptZonePreference = PromptZonePreference.AUTO;

    /**
     * Whether this resource is currently providing context to the model.
     */
    private boolean providing = true;

    /**
     * A descriptive summary of how and when the resource was registered.
     */
    private String description;

    /**
     * The epoch timestamp in milliseconds when this resource was registered.
     * Set authoritatively by the {@link ResourceManager}.
     */
    private long registrationTime;

    /**
     * The timestamp of the last successful content reload from the handle.
     */
    private long lastLoadTimestamp = -1;

    /**
     * Internal flag indicating the resource or its view configuration is dirty
     * and needs re-interpretation.
     */
    private boolean dirty = true;

    /**
     * Constructs a new Resource orchestrator.
     *
     * @param handle The source handle providing physical/virtual connectivity.
     */
    public Resource(ResourceHandle handle) {
        this.handle = handle;
        this.handle.setOwner(this);
        autoBindView();
    }
    
    /**
     * {@inheritDoc}
     * <p>
     * Rebinds property change support and authoritatively marks the resource
     * dirty upon session deserialization so that background lifecycle reload
     * automatically populates transient caches without firing premature events.
     * </p>
     */
    @Override
    public void rebind() {
        super.rebind();
        this.dirty = true;
    }

    /**
     * The uuid of the resource is the context provider id.
     *
     * @return {@link uuid}
     */
    @Override
    public String getId() {
        return uuid;
    }

    /**
     * Returns the full content of the resource as a String.
     * <p>
     * <b>Handy API:</b> Delegates to the handle's {@code asText()} which
     * manages streams and charsets.
     * </p>
     *
     * @return The full text content.
     * @throws IOException if reading fails.
     */
    public String asText() throws IOException {
        return handle.asText();
    }

    /**
     * Returns the full content of the resource as a byte array.
     *
     * @return The full binary content.
     * @throws IOException if reading fails.
     */
    public byte[] asBytes() throws IOException {
        return handle.asBytes();
    }

    /**
     * Authoritatively writes text content back to the source handle with a descriptive reason,
     * and marks the resource as dirty to ensure a subsequent reload.
     * <p>
     * <b>Technical Purity:</b> This is the singular entry point for mutations,
     * managing both connectivity and state management in one weld.
     * </p>
     *
     * @param content The text to write.
     * @param reason The reason or explanation for this modification.
     * @throws IOException if the write fails.
     */
    public void write(String content, String reason) throws IOException {
        handle.write(content, reason);
        markDirty();
    }

    /**
     * Checks if the resource is writable in the current environment.
     *
     * @return true if the underlying handle supports writing.
     */
    public boolean isWritable() {
        return handle.isWritable();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Delegates name resolution to the underlying
     * handle.</p>
     */
    @Override
    public String getName() {
        return handle.getName();
    }

    /**
     * Returns an HTML-formatted display name.
     * <p>
     * <b>Purity Note:</b> This allows the Swing layer to display IDE status
     * (Git status, errors) while maintaining context-level identity.
     * </p>
     *
     * @return The HTML display name from the handle, or null.
     */
    public String getHtmlDisplayName() {
        return handle.getHtmlDisplayName();
    }

    /**
     * Marks the resource as dirty, triggering a re-interpretation during the
     * next Turn or manual UI refresh.
     */
    public void markDirty() {
        if (!dirty) {
            this.dirty = true;
            if (propertyChangeSupport != null) {
                propertyChangeSupport.firePropertyChange("dirty", false, true);
            }
        }
    }

    /**
     * Sets the refresh policy and fires a property change event if different.
     *
     * @param policy The new policy (LIVE or SNAPSHOT).
     */
    public void setRefreshPolicy(RefreshPolicy policy) {
        RefreshPolicy old = this.refreshPolicy;
        if (old != policy) {
            this.refreshPolicy = policy;
            propertyChangeSupport.firePropertyChange("refreshPolicy", old, policy);
        }
    }

    /**
     * Sets the functional resource role and fires a property change event if different.
     *
     * @param role The new role (SYSTEM_INSTRUCTION or WORKSPACE_CONTEXT).
     */
    public void setRole(ResourceRole role) {
        ResourceRole old = this.role;
        if (old != role) {
            this.role = role;
            propertyChangeSupport.firePropertyChange("role", old, role);
        }
    }

    /**
     * Sets the prompt zone preference and fires a property change event if different.
     *
     * @param preference The new preference (AUTO, BEFORE_HISTORY, or AFTER_HISTORY).
     */
    public void setPromptZonePreference(PromptZonePreference preference) {
        PromptZonePreference old = this.promptZonePreference;
        if (old != preference) {
            this.promptZonePreference = preference;
            propertyChangeSupport.firePropertyChange("promptZonePreference", old, preference);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns the configured prompt zone preference for this resource.
     * </p>
     */
    @Override
    public PromptZonePreference getPromptZonePreference() {
        return promptZonePreference;
    }

    /**
     * Sets the providing status and optionally fires an individual property change event.
     *
     * @param providing True to enable context contribution.
     * @param fireEvent Whether to fire the "providing" property change event.
     */
    public void setProviding(boolean providing, boolean fireEvent) {
        boolean old = this.providing;
        if (old != providing) {
            this.providing = providing;
            if (fireEvent) {
                propertyChangeSupport.firePropertyChange("providing", old, providing);
            }
        }
    }

    /**
     * Sets the providing status and fires a property change event if different.
     *
     * @param providing True to enable context contribution.
     */
    @Override
    public void setProviding(boolean providing) {
        setProviding(providing, true);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Resources are effectively providing if they are
     * explicitly enabled.</p>
     */
    @Override
    public boolean isEffectivelyProviding() {
        return providing;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Performs a 'Pure Sense' of the resource view.
     * Freshness must be guaranteed by turn-level orchestration calling
     * {@link #reloadIfNeeded()} prior to RAG generation.
     * </p>
     */
    @Override
    public void populateMessage(RagMessage ragMessage) throws Exception {
        if (role == ResourceRole.WORKSPACE_CONTEXT) {
            if (!handle.exists() && !view.hasContent()) {
                return;
            }
            reloadIfNeeded();
            view.populateRag(ragMessage);

            if (handle.exists()) {
                for (String part : handle.getAnnex()) {
                    if (part != null && !part.isBlank()) {
                        ragMessage.addTextPart(part);
                    }
                }
            }
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Performs self-contained reload if needed and
     * returns the resource instructions prefixed with its header.
     * </p>
     */
    @Override
    public List<String> getSystemInstructions() throws Exception {
        if (role == ResourceRole.SYSTEM_INSTRUCTION) {
            reloadIfNeeded();
            List<String> instructions = new ArrayList<>(view.getInstructions());
            if (instructions.isEmpty()) {
                return Collections.singletonList(getHeader() + "\n**WARNING**: Managed resource '" + getName() + "' (" + getMimeType() + ") cannot be used as SYSTEM_INSTRUCTION because it is a binary resource. Please move it to WORKSPACE_CONTEXT.");
            }
            return instructions;
        }
        return Collections.emptyList();
    }

    /**
     * Synchronously reloads the resource content if it is dirty or stale.
     * <p>
     * <b>Loop Protection:</b> This method clears the dirty flag and updates the
     * load timestamp <i>before</i> firing events, authoritatively breaking
     * recursive synchronization cycles.
     * </p>
     *
     * @throws Exception if the reload or MIME detection fails.
     */
    public synchronized void reloadIfNeeded() throws Exception {
        if (!handle.exists()) {
            return;
        }

        boolean stale = (refreshPolicy == RefreshPolicy.LIVE && handle.isStale(lastLoadTimestamp));
        boolean cold = !view.hasContent();

        if (dirty || stale || cold) {
            log.debug("Reloading resource: {} ({}) [Dirty: {}, Stale: {}, Cold: {}]",
                    getName(), uuid, dirty, stale, cold);

            long oldTimestamp = this.lastLoadTimestamp;

            // ATOMIC STATE TRANSITION: Break recursive loop by clearing flag before events
            this.dirty = false;
            this.lastLoadTimestamp = handle.getLastModified();

            view.reload();

            // Standard JavaBeans Property Events
            propertyChangeSupport.firePropertyChange("dirty", true, false);
            propertyChangeSupport.firePropertyChange("lastLoadTimestamp", oldTimestamp, this.lastLoadTimestamp);
        }
    }

    /**
     * Detects the resource capability via MIME type and binds the correct
     * interpreter.
     */
    private void autoBindView() {
        log.debug("Auto-binding view for resource '{}' (MIME: {})", getName(), handle.getMimeType());

        // Decoupled decision: let the handle decide if it can be viewed as text
        if (handle.isTextual()) {
            TextView tv = new TextView();
            tv.setOwner(this);
            this.view = tv;
        } else {
            MediaView mv = new MediaView();
            mv.setOwner(this);
            this.view = mv;
        }
    }

    /**
     * Performs a clean shutdown of the resource, disposing of its handle.
     */
    public void dispose() {
        handle.dispose();
    }

    /**
     * Returns the detected MIME type of the underlying source.
     *
     * @return The MIME type string.
     */
    public String getMimeType() {
        return handle.getMimeType();
    }

    /**
     * Returns the last modified timestamp of the underlying source handle.
     *
     * @return The timestamp in epoch milliseconds.
     */
    public long getLastModified() {
        return handle.getLastModified();
    }

    /**
     * Determines if this resource is interpreted as plain text by a {@link TextView}.
     *
     * @return true if the active view is a TextView.
     */
    public boolean isText() {
        return view instanceof TextView;
    }

    /**
     * Determines if this resource is interpreted as binary media by a {@link MediaView}.
     *
     * @return true if the active view is a MediaView.
     */
    public boolean isMedia() {
        return view instanceof MediaView;
    }

    /**
     * Determines if this resource represents an image based on its view and MIME classification.
     *
     * @return true if this is a binary media resource with an image MIME type.
     */
    public boolean isImage() {
        return isMedia() && getMimeType() != null && getMimeType().toLowerCase().startsWith("image/");
    }

    /**
     * Determines if this resource represents an audio stream based on its view and MIME classification.
     *
     * @return true if this is a binary media resource with an audio MIME type.
     */
    public boolean isAudio() {
        return isMedia() && getMimeType() != null && getMimeType().toLowerCase().startsWith("audio/");
    }

    /**
     * Determines if this resource represents a video stream based on its view and MIME classification.
     *
     * @return true if this is a binary media resource with a video MIME type.
     */
    public boolean isVideo() {
        return isMedia() && getMimeType() != null && getMimeType().toLowerCase().startsWith("video/");
    }

    /**
     * Determines if this resource represents a PDF document based on its view and MIME classification.
     *
     * @return true if this is a binary media resource with PDF MIME type.
     */
    public boolean isPdf() {
        return isMedia() && "application/pdf".equalsIgnoreCase(getMimeType());
    }

    /**
     * {@inheritDoc}
     * <p>
     * Implementation details: Delegates to handle and view polymorphic
     * headers.</p>
     */
    @Override
    public String getHeader() {
        StringBuilder sb = new StringBuilder("Resource: uuid=").append(uuid).append("\n");
        sb.append(handle.getHeader()).append("\n");
        sb.append("Name: ").append(getName()).append("\n");
        sb.append("Description: ").append(description).append("\n");
        sb.append("Registration Time: ").append(TimeUtils.formatSmartTimestamp(Instant.ofEpochMilli(registrationTime))).append("\n");
        sb.append("Refresh Policy: ").append(getRefreshPolicy()).append("\n");
        sb.append("Resource Role: ").append(getRole()).append("\n");
        sb.append("Prompt Zone: ").append(getPromptZonePreference()).append("\n");

        if (!handle.exists()) {
            sb.append("Status: **OFFLINE / NOT FOUND ON DISK** (Underlying resource does not exist at URI: ").append(handle.getUri()).append(")\n");
        } else if (!providing) {
            sb.append("Status: **DISABLED / NOT PROVIDING** (Content is hidden from context to save tokens. Use Resources.setProviding([\"").append(uuid).append("\"], true) to view content)\n");
        } else {
            sb.append(view.getHeader()).append("\n");
            if (view.isTruncated()) {
                double pct = view.getVisiblePercentage();
                sb.append("ViewPort Status: **WARNING: PARTIAL VIEW** (")
                        .append(String.format(Locale.US, "%.1f%%", pct))
                        .append(" of resource visible). Use Resources.setFullView([\"")
                        .append(uuid)
                        .append("\"], true) to view the complete resource.\n");
            }
        }

        if (role == ResourceRole.SYSTEM_INSTRUCTION && view instanceof MediaView) {
            sb.append("Status: **WARNING** (Role set to SYSTEM_INSTRUCTION but resource is binary/media)\n");
        }

        return sb.toString();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Gets the parent AGI session.
     * </p>
     *
     * @return The active Agi session, or null.
     */
    @Override
    public Agi getAgi() {
        return agi;
    }

    /**
     * Sets the parent AGI session.
     *
     * @param agi The active Agi session.
     */
    public void setAgi(Agi agi) {
        this.agi = agi;
    }

    /**
     * Convenience method to retrieve the currently selected model from the
     * parent session.
     *
     * @return The active AbstractModel instance, or null if no model is
     * selected.
     */
    public AbstractModel getSelectedModel() {
        return agi != null ? agi.getSelectedModel() : null;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Resolves the active model from the parent AGI session and calculates
     * token count for system instructions. Returns 0 if this resource is not in
     * SYSTEM_INSTRUCTIONS position.
     * </p>
     */
    @Override
    public int getInstructionsTokenCount() {
        if (!isEffectivelyProviding() || role != ResourceRole.SYSTEM_INSTRUCTION) {
            return 0;
        }
        try {
            reloadIfNeeded();
        } catch (Exception ex) {
            log.warn("Failed to reload resource {} during getInstructionsTokenCount: {}", getName(), ex.getMessage());
        }
        AbstractModel model = getSelectedModel();
        if (model == null) {
            return 0;
        }
        int headerTokens = model.countTokens(getHeader());
        int viewTokens = view.getTokenCount();
        return headerTokens + viewTokens;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Resolves the active model from the parent AGI session and sums the token
     * counts of this resource's header and active viewport. Returns 0 if no
     * model is selected.
     * </p>
     */
    @Override
    public int getRagTokenCount() {
        try {
            reloadIfNeeded();
        } catch (Exception ex) {
            log.warn("Failed to reload resource {} during getRagTokenCount: {}", getName(), ex.getMessage());
        }
        AbstractModel model = getSelectedModel();
        if (model == null) {
            return 0;
        }
        int headerTokens = model.countTokens(getHeader());
        int viewTokens = (isEffectivelyProviding() && role == ResourceRole.WORKSPACE_CONTEXT && view.hasContent()) ? view.getTokenCount() : 0;
        return headerTokens + viewTokens;
    }

    /**
     * Resets the cached token counts on the active view, forcing a lazy
     * recalculation.
     */
    public void resetTokenCount() {
        view.resetTokenCount();
    }
}
