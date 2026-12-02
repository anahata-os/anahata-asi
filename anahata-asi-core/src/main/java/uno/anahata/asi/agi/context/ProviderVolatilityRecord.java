/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.context;

import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * Tracks content stability, rolling hash identity, and execution metrics for a specific ContextProvider.
 *
 * @author anahata
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
@Builder
public class ProviderVolatilityRecord {

    /**
     * 64-bit hash of the provider's generated parts (text and blobs).
     */
    private long lastContentHash;

    /**
     * Number of consecutive turns this provider's content has remained byte-identical.
     */
    private int turnsUnchanged;

    /**
     * Timestamp in milliseconds of the last content mutation.
     */
    private long lastModified;

    /**
     * Execution duration in milliseconds during the last RAG generation pass.
     */
    private long lastDurationMillis;

    /**
     * Token count of the content generated in the last pass.
     */
    private int lastTokenCount;
}
