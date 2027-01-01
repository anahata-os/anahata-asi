/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * Configuration and HTTP telemetry state for a single news, syndication, or weather feed.
 *
 * @author anahata
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class NewsFeed {

    /**
     * Supported upstream feed wire formats.
     */
    public enum FeedType {
        /** RSS 2.0, Atom 1.0, or YouTube Channel Atom XML feed. */
        RSS_ATOM,
        /** JSON Feed 1.0 or 1.1 document. */
        JSON_FEED,
        /** Google News RSS search query feed. */
        GOOGLE_NEWS,
        /** GDELT v2 DOC or GEO JSON endpoint. */
        GDELT,
        /** Open-Meteo current forecast and optional air-quality endpoint. */
        OPEN_METEO
    }

    /** Stable slug identifier for this feed. */
    private String id;

    /** Human-readable display name. */
    private String name;

    /** Absolute HTTP or HTTPS upstream URL. */
    private String url;

    /**
     * Logical category tag (e.g., {@code WORLD}, {@code JAVA_AI},
     * {@code SECURITY}, {@code SCIENCE}, {@code WEATHER}).
     */
    private String category;

    /** Wire protocol parser assigned to this feed. */
    private FeedType feedType;

    /** Whether this feed participates in scheduled and batch refreshes. */
    private boolean enabled;

    /** Preferred refresh interval in seconds. */
    private int pollIntervalSeconds;

    /** Last HTTP {@code ETag} header returned by the origin server. */
    private String etag;

    /** Last HTTP {@code Last-Modified} header returned by the origin server. */
    private String lastModifiedHeader;

    /** Epoch milliseconds of the most recent fetch attempt. */
    private long lastFetchedAtEpochMs;

    /** Last HTTP status code observed ({@code 0} on network error). */
    private int lastHttpStatus;

    /** Last response payload size in bytes. */
    private int lastBytes;

    /** Last request round-trip latency in milliseconds. */
    private long lastLatencyMs;

    /** Number of items parsed from the most recent successful fetch. */
    private int lastItemCount;

    /** Most recent error message, or {@code null} when healthy. */
    private String lastError;

    /** Optional WGS-84 latitude for geo-anchored feeds such as Open-Meteo stations. */
    private Double latitude;

    /** Optional WGS-84 longitude for geo-anchored feeds such as Open-Meteo stations. */
    private Double longitude;

    /** Optional location label associated with the feed coordinates. */
    private String locationName;

    /**
     * Convenience constructor for standard syndication feeds without spatial coordinates.
     *
     * @param id Stable slug identifier.
     * @param name Human-readable name.
     * @param url Feed URL.
     * @param category Category tag.
     * @param feedType Wire format type.
     * @param enabled True if enabled.
     * @param pollIntervalSeconds Polling cadence in seconds.
     */
    public NewsFeed(String id, String name, String url, String category, FeedType feedType,
            boolean enabled, int pollIntervalSeconds) {
        this.id = id;
        this.name = name;
        this.url = url;
        this.category = category;
        this.feedType = feedType;
        this.enabled = enabled;
        this.pollIntervalSeconds = pollIntervalSeconds;
    }

    /**
     * Computes a compact freshness status badge matching {@code anahata-universe} catalog semantics.
     *
     * @param nowEpochMs Current epoch time in milliseconds.
     * @return Freshness indicator emoji ({@code 🟢}, {@code 🟡}, {@code 🔴}, or {@code ⚪}).
     */
    public String getHealthBadge(long nowEpochMs) {
        if (!enabled) {
            return "⚪";
        }
        if (lastError != null && !lastError.isBlank()) {
            return "🔴";
        }
        if (lastFetchedAtEpochMs <= 0L) {
            return "⚪";
        }
        long maxFreshMs = Math.max(pollIntervalSeconds, 300) * 3000L;
        return (nowEpochMs - lastFetchedAtEpochMs) <= maxFreshMs ? "🟢" : "🟡";
    }
}
