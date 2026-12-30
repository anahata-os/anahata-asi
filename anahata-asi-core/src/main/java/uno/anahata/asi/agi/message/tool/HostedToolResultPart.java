/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.agi.message.tool;

import java.util.Map;
import lombok.Getter;
import lombok.NonNull;
import lombok.Setter;
import uno.anahata.asi.agi.message.AbstractModelMessage;

/**
 * A specialized message part representing the result of a server-side (hosted)
 * tool invocation executed directly by the AI provider.
 * <p>
 * Pairs with {@link HostedToolCallPart} via {@link #getProviderId()} and
 * {@link #parentCall}, preserving optional structured response payloads and
 * opaque {@link uno.anahata.asi.agi.message.ThoughtSignature} state blobs for
 * faithful multi-turn replay.
 * </p>
 *
 * @author anahata
 */
@Getter
@Setter
public class HostedToolResultPart extends AbstractHostedToolPart {

    /**
     * Optional structured response payload returned by the hosted tool, if reported by the provider.
     */
    private Map<String, Object> response;

    /**
     * The matching {@link HostedToolCallPart} in the same message that initiated this result,
     * resolved by matching {@link #getProviderId()} when available.
     */
    private HostedToolCallPart parentCall;

    /**
     * Constructs a new {@code HostedToolResultPart} and registers it with the parent message
     * as the final initialization step so UI listeners observe a fully initialized part.
     *
     * @param message The owning model message.
     * @param toolType The hosted tool type identifier.
     * @param response Optional structured response map, or {@code null} if omitted by the provider.
     * @param providerId Optional provider-assigned call identifier matching the initiating call.
     * @param thoughtSignature Optional opaque thought signature bytes, or {@code null}.
     */
    public HostedToolResultPart(
            @NonNull AbstractModelMessage message,
            @NonNull String toolType,
            Map<String, Object> response,
            String providerId,
            byte[] thoughtSignature
    ) {
        super(message, toolType, providerId, thoughtSignature);
        this.response = response;
        message.addPart(this);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Identifies this part as a hosted tool result in concise text summaries.
     * </p>
     */
    @Override
    protected String getPartLabel() {
        return "Hosted Tool Result";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Labels the structured payload as {@code response}.
     * </p>
     */
    @Override
    protected String getPayloadLabel() {
        return "response";
    }

    /**
     * {@inheritDoc}
     * <p>
     * Exposes the semantic {@link #response} map to shared formatting and rendering logic.
     * </p>
     */
    @Override
    public Map<String, Object> getPayload() {
        return response;
    }
}
