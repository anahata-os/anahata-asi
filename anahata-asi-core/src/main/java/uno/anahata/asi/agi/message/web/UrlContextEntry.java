/*
 * Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça!
 */
package uno.anahata.asi.agi.message.web;

import lombok.Builder;
import lombok.Value;

/**
 * Represents the retrieval outcome for a single URL fetched by a server-side
 * URL context tool (such as Gemini's {@code urlContext}).
 *
 * @author anahata
 */
@Value
@Builder
public class UrlContextEntry {

    /**
     * The final URL retrieved (after any server-side redirects).
     */
    String retrievedUrl;

    /**
     * The retrieval status reported by the provider (e.g., {@code URL_RETRIEVAL_STATUS_SUCCESS}).
     */
    String status;
}
