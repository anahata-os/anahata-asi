/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.status;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Ephemeral wire-level debug snapshot of an AI API exchange.
 * <p>
 * Captures the exact JSON payloads exchanged over the wire (request configuration,
 * serialized conversation history, and raw provider response). Held exclusively
 * as a transient field on {@link uno.anahata.asi.agi.Agi} for live UI telemetry
 * in the StatusPanel, completely decoupled from historical messages and session persistence.
 * </p>
 *
 * @param requestConfigJson The raw JSON of the request configuration (system instructions, tools, etc.).
 * @param historyJson The raw JSON of the conversation history sent in the HTTP payload.
 * @param responseChunks The raw JSON response chunks returned by the AI provider (one entry for non-streaming calls).
 *
 * @author anahata
 */
public record RawApiJson(
        String requestConfigJson,
        String historyJson,
        List<String> responseChunks
) implements Serializable {

    /**
     * An empty fallback instance when no API exchange has occurred.
     */
    public static final RawApiJson EMPTY = new RawApiJson("", "", List.of());

    /**
     * Normalizes {@code responseChunks} to a non-null unmodifiable list.
     *
     * @param requestConfigJson The raw JSON of the request configuration.
     * @param historyJson The raw JSON of the conversation history.
     * @param responseChunks The list of response chunks (null becomes empty).
     */
    public RawApiJson {
        responseChunks = responseChunks == null ? List.of() : Collections.unmodifiableList(responseChunks);
    }

    /**
     * Convenience constructor accepting a single raw response JSON string.
     * <p>
     * Preserves source compatibility for non-streaming providers and streaming
     * initialization with an empty string.
     * </p>
     *
     * @param requestConfigJson The raw JSON of the request configuration.
     * @param historyJson The raw JSON of the conversation history.
     * @param responseJson The single raw JSON response string, or blank/null if not yet received.
     */
    public RawApiJson(String requestConfigJson, String historyJson, String responseJson) {
        this(
                requestConfigJson,
                historyJson,
                (responseJson == null || responseJson.isBlank()) ? List.of() : List.of(responseJson.trim())
        );
    }

    /**
     * Returns whether at least one response payload or streaming chunk has been recorded.
     * <p>
     * Runs in {@code O(1)} without assembling the combined JSON string, making it safe
     * for frequent UI timer polls (such as {@code StatusPanel}).
     * </p>
     *
     * @return {@code true} if any response content is present, {@code false} otherwise.
     */
    public boolean hasResponse() {
        return !responseChunks.isEmpty();
    }

    /**
     * Lazily assembles and returns the full response JSON text.
     * <p>
     * Returns an empty string if no chunks exist, the single raw payload directly when
     * only one entry is present, or a formatted JSON array when multiple streaming chunks
     * have been accumulated.
     * </p>
     *
     * @return The assembled raw JSON response string.
     */
    public String responseJson() {
        if (responseChunks.isEmpty()) {
            return "";
        }
        if (responseChunks.size() == 1) {
            return responseChunks.get(0);
        }
        return "[\n" + String.join(",\n", responseChunks) + "\n]";
    }

    /**
     * Returns a new {@code RawApiJson} with the specified chunk appended to the chunk list.
     * <p>
     * Avoids quadratic string copying during streaming by storing references to individual
     * chunks in a list and deferring JSON array concatenation until {@link #responseJson()}
     * is requested.
     * </p>
     *
     * @param chunk The raw JSON chunk to append.
     * @return A new {@code RawApiJson} instance containing the appended chunk.
     */
    public RawApiJson appendResponseChunk(String chunk) {
        if (chunk == null || chunk.isBlank()) {
            return this;
        }
        List<String> updated = new ArrayList<>(this.responseChunks.size() + 1);
        updated.addAll(this.responseChunks);
        updated.add(chunk.trim());
        return new RawApiJson(this.requestConfigJson, this.historyJson, updated);
    }
}
