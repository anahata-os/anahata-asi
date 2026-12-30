/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.message.tool;

import java.util.Map;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import uno.anahata.asi.agi.Agi;
import uno.anahata.asi.agi.message.AbstractModelMessage;
import uno.anahata.asi.agi.message.AbstractPart;
import uno.anahata.asi.agi.message.ThoughtSignature;
import uno.anahata.asi.agi.provider.AbstractModel;
import uno.anahata.asi.internal.JacksonUtils;

/**
 * Base class for server-side (hosted) tool call and result parts executed directly
 * by an AI provider (such as Gemini's {@code MEDIA_PROCESSING},
 * {@code GOOGLE_SEARCH_WEB}, {@code GOOGLE_SEARCH_IMAGE}, {@code URL_CONTEXT}, or
 * {@code GOOGLE_MAPS}).
 * <p>
 * Centralizes shared provider metadata ({@link #toolType}, {@link #thoughtSignature}),
 * concise text formatting that never dumps raw base64 signatures, token calculation,
 * metadata headers, and byte-size formatting so concrete call and result subclasses
 * stay minimal and single-purpose.
 * </p>
 *
 * @author anahata
 */
@Getter
@Setter
public abstract class AbstractHostedToolPart extends AbstractPart implements ThoughtSignature {

    /**
     * The provider-reported hosted tool type identifier (e.g., {@code "MEDIA_PROCESSING"},
     * {@code "URL_CONTEXT"}, {@code "GOOGLE_MAPS"}).
     */
    private String toolType;

    /**
     * Opaque provider thought signature bytes associated with this hosted tool part.
     * Never serialized into {@link #asText()} to avoid dumping megabytes of base64 text.
     */
    private byte[] thoughtSignature;

    /**
     * Initializes shared hosted tool metadata without yet registering the part on the
     * parent message; concrete subclasses must invoke {@code message.addPart(this)} as
     * their final constructor step so UI listeners observe a fully initialized instance.
     *
     * @param message The owning model message.
     * @param toolType The hosted tool type identifier.
     * @param providerId Optional provider-assigned identifier linking call and result.
     * @param thoughtSignature Optional opaque thought signature bytes, or {@code null}.
     */
    protected AbstractHostedToolPart(
            @NonNull AbstractModelMessage message,
            @NonNull String toolType,
            String providerId,
            byte[] thoughtSignature
    ) {
        super(message);
        this.toolType = toolType;
        this.thoughtSignature = thoughtSignature;
        setProviderId(providerId);
    }

    /**
     * Returns the display label identifying this part kind in {@link #asText()}
     * (for example, {@code "Hosted Tool Call"} or {@code "Hosted Tool Result"}).
     *
     * @return The human-readable part label.
     */
    protected abstract String getPartLabel();

    /**
     * Returns the key label used when summarizing the structured payload in
     * {@link #asText()} (for example, {@code "args"} or {@code "response"}).
     *
     * @return The payload label.
     */
    protected abstract String getPayloadLabel();

    /**
     * Returns the optional structured map payload carried by this hosted tool part
     * (call arguments or tool response data), or {@code null} when omitted by the provider.
     *
     * @return The payload map, or {@code null}.
     */
    public abstract Map<String, Object> getPayload();

    /**
     * {@inheritDoc}
     * <p>
     * Produces a concise single-line summary containing the part label, tool type,
     * optional provider ID, optional serialized payload, and byte size of any attached
     * thought signature (never raw base64 bytes).
     * </p>
     */
    @Override
    public String asText() {
        StringBuilder sb = new StringBuilder();
        sb.append("[").append(getPartLabel()).append(": ").append(toolType);
        if (getProviderId() != null && !getProviderId().isEmpty()) {
            sb.append(" | id: ").append(getProviderId());
        }
        Map<String, Object> payload = getPayload();
        if (payload != null && !payload.isEmpty()) {
            sb.append(" | ").append(getPayloadLabel()).append(": ").append(JacksonUtils.serialize(payload));
        }
        if (thoughtSignature != null && thoughtSignature.length > 0) {
            sb.append(" | sig: ").append(formatByteSize(thoughtSignature.length));
        }
        sb.append("]");
        return sb.toString();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Counts tokens of the concise textual representation only, intentionally excluding
     * opaque {@code thoughtSignature} bytes to prevent inflated local estimates.
     * </p>
     */
    @Override
    protected void calculateTokenCount() {
        Agi agi = getAgi();
        AbstractModel model = agi != null ? agi.getSelectedModel() : null;
        if (model != null) {
            setTokenCount(model.countTokens(asText()));
        } else {
            setTokenCount(0);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Currently delegates to the session's local tool max depth policy so associated
     * server-side state signatures remain available for multi-turn replay.
     * </p>
     */
    @Override
    protected int getDefaultMaxDepth() {
        return getAgiConfig().getDefaultToolMaxDepth();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Appends hosted tool type and signature byte size metadata to the part header.
     * </p>
     */
    @Override
    protected void appendMetadata(StringBuilder sb) {
        sb.append(" | ToolType: ").append(toolType);
        if (thoughtSignature != null && thoughtSignature.length > 0) {
            sb.append(" | Sig: ").append(formatByteSize(thoughtSignature.length));
        }
    }

    /**
     * Formats a raw byte length into a concise human-readable unit string (B, KB, or MB)
     * suitable for UI pills and compact metadata headers.
     *
     * @param bytes The byte count to format.
     * @return A formatted byte-size label such as {@code "728 B"}, {@code "48.2 KB"}, or {@code "1.12 MB"}.
     */
    public static String formatByteSize(int bytes) {
        if (bytes < 1024) {
            return bytes + " B";
        }
        if (bytes < 1024 * 1024) {
            return String.format("%.1f KB", bytes / 1024.0);
        }
        return String.format("%.2f MB", bytes / (1024.0 * 1024.0));
    }
}
