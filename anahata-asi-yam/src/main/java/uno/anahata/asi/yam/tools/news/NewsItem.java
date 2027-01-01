/* Licensed under the Anahata Software License (ASL) v 108. See the LICENSE file for details. Força Barça! */
package uno.anahata.asi.yam.tools.news;

import java.util.List;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * Normalized, Kryo-friendly news, alert, or weather entry shared across AGI context,
 * {@code anahata-universe} spatial layers, and {@code anahata-asi-tv}.
 *
 * @author anahata
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class NewsItem {

    /** Deterministic SHA-256 hex digest of the canonical link or synthetic station key. */
    private String id;

    /** Clean headline or alert title. */
    private String title;

    /** Concise plain-text summary stripped of HTML markup. */
    private String summary;

    /** Canonical article or endpoint URL. */
    private String url;

    /** Human-readable origin publication or station name. */
    private String sourceName;

    /** Owning {@link NewsFeed#getId()}. */
    private String feedId;

    /** Logical category tag. */
    private String category;

    /** Publication or observation timestamp in epoch milliseconds. */
    private long publishedAtEpochMs;

    /** ISO language code when known (e.g., {@code es}, {@code en}, {@code ca}). */
    private String language;

    /** Optional thumbnail or enclosure image URL. */
    private String imageUrl;

    /** Optional WGS-84 latitude for globe pinning in {@code anahata-universe}. */
    private Double latitude;

    /** Optional WGS-84 longitude for globe pinning in {@code anahata-universe}. */
    private Double longitude;

    /** Optional human-readable place label. */
    private String locationName;

    /** Optional GDELT sentiment tone score. */
    private Double tone;

    /** Optional editorial or classification tags. */
    private List<String> tags;
}
