/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * HTTP ingestion audit entry mirroring {@code anahata-universe} catalog diagnostics.
 *
 * @author anahata
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class CacheAuditRecord {

    /** Feed or source identifier. */
    private String sourceId;

    /** Requested upstream URL. */
    private String url;

    /** Observed HTTP status code ({@code 0} when connection failed before response). */
    private int httpStatus;

    /** Response body length in bytes. */
    private int bytes;

    /** Request duration in milliseconds. */
    private long latencyMs;

    /** Number of items parsed or retained from this response. */
    private int itemCount;

    /** Timestamp of completion in epoch milliseconds. */
    private long fetchedAtEpochMs;

    /** True when the upstream returned fresh data or a valid HTTP 304 cache hit. */
    private boolean fresh;

    /** Failure detail when {@link #fresh} is false. */
    private String error;
}
