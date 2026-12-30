/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.message.tool;

import java.util.Map;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import uno.anahata.asi.agi.message.AbstractModelMessage;

/**
 * A specialized message part representing a server-side (hosted) tool invocation
 * executed directly by the AI provider (for example, Gemini's
 * {@code MEDIA_PROCESSING}, {@code GOOGLE_SEARCH_WEB}, {@code GOOGLE_SEARCH_IMAGE},
 * {@code URL_CONTEXT}, or {@code GOOGLE_MAPS}).
 * <p>
 * Unlike {@link uno.anahata.asi.agi.tool.spi.AbstractToolCall}, hosted tool calls
 * are never executed locally. They are preserved in the conversation history so
 * they can be inspected in the UI and replayed faithfully back to the originating
 * provider—including any opaque {@link uno.anahata.asi.agi.message.ThoughtSignature}
 * state blob—without forcing the model to re-run expensive server-side processing.
 * </p>
 *
 * @author anahata
 */
@Getter
@Setter
public class HostedToolCallPart extends AbstractHostedToolPart {

    /**
     * Optional structured arguments passed to the hosted tool, if reported by the provider.
     */
    private Map<String, Object> args;

    /**
     * Constructs a new {@code HostedToolCallPart} and registers it with the parent message
     * as the final initialization step so UI listeners observe a fully initialized part.
     *
     * @param message The owning model message.
     * @param toolType The hosted tool type identifier.
     * @param args Optional structured arguments map, or {@code null} if omitted by the provider.
     * @param providerId Optional provider-assigned call identifier used to correlate with a result.
     * @param thoughtSignature Optional opaque thought signature bytes, or {@code null}.
     */
    public HostedToolCallPart(
            @NonNull AbstractModelMessage message,
            @NonNull String toolType,
            Map<String, Object> args,
            String providerId,
            byte[] thoughtSignature
    ) {
        super(message, toolType, providerId, thoughtSignature);
        this.args = args;
        message.addPart(this);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Identifies this part as a hosted tool invocation in concise text summaries.
     * </p>
     */
    @Override
    protected String getPartLabel() {
        return "Hosted Tool Call";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Labels the structured payload as {@code args}.
     * </p>
     */
    @Override
    protected String getPayloadLabel() {
        return "args";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Exposes the semantic {@link #args} map to shared formatting and rendering logic.
     * </p>
     */
    @Override
    public Map<String, Object> getPayload() {
        return args;
    }
}
